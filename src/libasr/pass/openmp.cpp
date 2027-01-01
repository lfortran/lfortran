#include <limits.h>
#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/asr_builder.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/symbol_expr_substitution.h>
#include <libasr/pass/replace_openmp.h>
#include <libasr/pass/function_result_scope.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/nested_vars.h>
#include <libasr/pass/intrinsic_function_registry.h>

#include <algorithm>
#include <unordered_map>
#include <unordered_set>

namespace LCompilers {

static bool is_block_scope(const SymbolTable* scope) {
    if (scope == nullptr || scope->asr_owner == nullptr ||
            !ASR::is_a<ASR::symbol_t>(*scope->asr_owner)) {
        return false;
    }
    ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(scope->asr_owner);
    return ASR::is_a<ASR::Block_t>(*owner) ||
           ASR::is_a<ASR::AssociateBlock_t>(*owner);
}

static SymbolTable* enclosing_non_block_scope(SymbolTable* scope) {
    while (is_block_scope(scope) && scope->parent != nullptr) {
        scope = scope->parent;
    }
    return scope;
}


class ReplaceArrayPhysicalCast: public ASR::BaseExprReplacer<ReplaceArrayPhysicalCast> {
    private:
        Allocator& al;
    public:
        std::vector<std::string> array_variables;

        ReplaceArrayPhysicalCast(Allocator& al_) :
            al(al_) {}

        void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x) {
            if (!ASR::is_a<ASR::Var_t>(*x->m_arg)) {
                // An array expression, such as `a > 1.0`: keep the cast and
                // replace the casts nested in its operand.
                ASR::BaseExprReplacer<ReplaceArrayPhysicalCast>::replace_ArrayPhysicalCast(x);
                return;
            }
            ASRUtils::ASRBuilder b(al, x->base.base.loc);
            ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x->m_arg)->m_v;
            std::string sym_name = ASRUtils::symbol_name(sym);
            if (std::find(array_variables.begin(), array_variables.end(), sym_name) != array_variables.end()) {
                *current_expr = b.Var(sym);
            }
        }
};

class ArrayPhysicalCastVisitor : public ASR::CallReplacerOnExpressionsVisitor<ArrayPhysicalCastVisitor> {
    private:
        std::string function_name;
        ReplaceArrayPhysicalCast replacer;
        std::vector<std::string> &array_variables;
    public:
        ArrayPhysicalCastVisitor(Allocator &al_, std::vector<std::string> &array_variables_, std::string function_name_) :
            function_name(function_name_), replacer(al_), array_variables(array_variables_) {}

        void call_replacer() {
            replacer.array_variables = array_variables;
            replacer.current_expr = current_expr;
            replacer.replace_expr(*current_expr);
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
            if (ASRUtils::symbol_name(x.m_name) == function_name) {
                CallReplacerOnExpressionsVisitor::visit_SubroutineCall(x);
            }
        }

        void visit_FunctionCall(const ASR::FunctionCall_t &x) {
            if (ASRUtils::symbol_name(x.m_name) == function_name) {
                CallReplacerOnExpressionsVisitor::visit_FunctionCall(x);
            }
        }
};

class ReplaceArrayVariable: public ASR::BaseExprReplacer<ReplaceArrayVariable> {
    private:
        Allocator& al;
    public:
        SymbolTable* current_scope;
        std::vector<std::string> array_variables;
        bool replaced = false;

        ReplaceArrayVariable(Allocator& al_) :
            al(al_) {}

        void replace_Var(ASR::Var_t* x) {
            ASRUtils::ASRBuilder b(al, x->base.base.loc);
            if (std::find(array_variables.begin(), array_variables.end(), ASRUtils::symbol_name(x->m_v)) != array_variables.end() &&
                ASRUtils::symbol_parent_symtab(x->m_v)->counter == current_scope->counter) {
                // TODO: Ideally we shall not need any check for the symbol parent symtab
                // This is a bug where somehow it changes symbol present in lcompilers_function or say not of the current_scope
                ASR::symbol_t* sym = current_scope->get_symbol(std::string(ASRUtils::symbol_name(x->m_v)));
                LCOMPILERS_ASSERT(sym != nullptr);
                *current_expr = b.Var(sym);
                replaced = true;
            }
        }

        void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x) {
            ASRUtils::ASRBuilder b(al, x->base.base.loc);
            if (ASR::is_a<ASR::Var_t>(*x->m_arg)) {
                ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(x->m_arg);
                if (std::find(array_variables.begin(), array_variables.end(), ASRUtils::symbol_name(var->m_v)) != array_variables.end() &&
                    ASRUtils::symbol_parent_symtab(var->m_v)->counter == current_scope->counter) {
                    ASR::symbol_t* sym = current_scope->get_symbol(std::string(ASRUtils::symbol_name(var->m_v)));
                    LCOMPILERS_ASSERT(sym != nullptr);
                    *current_expr = b.Var(sym);
                    replaced = true;
                }
            }
        }
};

class ArrayVisitor: public ASR::CallReplacerOnExpressionsVisitor<ArrayVisitor> {
    private:
        Allocator &al;
        SymbolTable* current_scope;
        ReplaceArrayVariable replacer;
        std::vector<std::string> array_variables;

    public:
        ArrayVisitor(Allocator &al_, SymbolTable* current_scope_, std::vector<std::string> array_variables_) :
            al(al_), current_scope(current_scope_), replacer(al_) , array_variables(array_variables_) {}

        void call_replacer() {
            replacer.current_expr = current_expr;
            replacer.current_scope = current_scope;
            replacer.array_variables = array_variables;
            replacer.replace_expr(*current_expr);
        }

        // A BLOCK or ASSOCIATE's statements live in the block symbol, not in the body.
        void visit_BlockCall(const ASR::BlockCall_t &x) {
            visit_symbol(*x.m_m);
        }

        void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
            visit_symbol(*x.m_m);
        }

        // An array replaced by its pointer descriptor has another physical
        // type than the actual it replaces, such as a fixed-size array passed
        // to an explicit-shape dummy: the arguments are matched with the
        // dummy arguments again.
        template <typename T>
        void rematch_call_args(const T &x, bool replaced_before) {
            if (replacer.replaced) {
                ASRUtils::rematch_call_args(al, const_cast<T&>(x));
            }
            replacer.replaced = replaced_before || replacer.replaced;
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
            bool replaced_before = replacer.replaced;
            replacer.replaced = false;
            ASR::CallReplacerOnExpressionsVisitor<ArrayVisitor>::visit_SubroutineCall(x);
            rematch_call_args(x, replaced_before);
        }

        void visit_FunctionCall(const ASR::FunctionCall_t &x) {
            bool replaced_before = replacer.replaced;
            replacer.replaced = false;
            ASR::CallReplacerOnExpressionsVisitor<ArrayVisitor>::visit_FunctionCall(x);
            rematch_call_args(x, replaced_before);
        }
};

class FunctionSubroutineCallVisitor: public ASR::BaseWalkVisitor<FunctionSubroutineCallVisitor> {
    private:
        std::string function_name;
        SymbolTable* current_scope;
        std::vector<SymbolTable*> &scopes;
        std::vector<int> &array_variable_indices;
        std::vector<std::string> &array_variables;
        std::map<int, std::map<std::string, std::vector<ASR::symbol_t*>>> &scoped_array_variable_map;

    public:
        FunctionSubroutineCallVisitor(std::string function_name_, std::vector<SymbolTable*> &scopes_,
            std::vector<int> &array_variable_indices_,
            std::vector<std::string> &array_variables_,
            std::map<int, std::map<std::string, std::vector<ASR::symbol_t*>>> &scoped_array_variable_map_) :
            function_name(function_name_), scopes(scopes_), array_variable_indices(array_variable_indices_),
            array_variables(array_variables_),
            scoped_array_variable_map(scoped_array_variable_map_) {}

        void visit_Program(const ASR::Program_t &x) {
            ASR::Program_t& xx = const_cast<ASR::Program_t&>(x);
            SymbolTable* current_scope_copy = current_scope;
            current_scope = xx.m_symtab;

            BaseWalkVisitor::visit_Program(x);

            current_scope = current_scope_copy;
        }

        void visit_Function(const ASR::Function_t &x) {
            ASR::Function_t& xx = const_cast<ASR::Function_t&>(x);
            SymbolTable* current_scope_copy = current_scope;
            current_scope = xx.m_symtab;

            // handle interface
            if (x.m_name == function_name) {
                ASR::FunctionType_t* func_type = ASR::down_cast<ASR::FunctionType_t>(x.m_function_signature);
                if (func_type->m_deftype == ASR::deftypeType::Interface) {
                    scopes.push_back(current_scope);

                    for (size_t i = 0; i < array_variable_indices.size(); i++) {
                        ASR::symbol_t* sym = current_scope->get_symbol(array_variables[i]);
                        if (sym == nullptr &&
                                static_cast<size_t>(array_variable_indices[i]) < x.n_args &&
                                ASR::is_a<ASR::Var_t>(*x.m_args[array_variable_indices[i]])) {
                            sym = ASR::down_cast<ASR::Var_t>(x.m_args[array_variable_indices[i]])->m_v;
                        }
                        if (sym != nullptr) {
                            scoped_array_variable_map[current_scope->counter][array_variables[i]].push_back(sym);
                        }
                    }
                }
            }

            BaseWalkVisitor::visit_Function(x);

            current_scope = current_scope_copy;
        }

        void visit_FunctionCall(const ASR::FunctionCall_t& x) {
            if (ASRUtils::symbol_name(x.m_name) == function_name) {
                scopes.push_back(current_scope);
                for (size_t i = 0; i < array_variable_indices.size(); i++) {
                    if (static_cast<size_t>(array_variable_indices[i]) >= x.n_args) {
                        continue;
                    }
                    ASR::expr_t* arg = x.m_args[array_variable_indices[i]].m_value;
                    if (arg == nullptr) {
                        continue;
                    }
                    if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*arg)) {
                        arg = ASR::down_cast<ASR::ArrayPhysicalCast_t>(arg)->m_arg;
                    }
                    if (ASR::is_a<ASR::Var_t>(*arg)) {
                        ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(arg);
                        ASR::symbol_t* sym = current_scope->resolve_symbol(ASRUtils::symbol_name(var->m_v));
                        if (sym != nullptr) {
                            scoped_array_variable_map[current_scope->counter][array_variables[i]].push_back(sym);
                        }
                    }
                }
            }

            BaseWalkVisitor::visit_FunctionCall(x);
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
            if (ASRUtils::symbol_name(x.m_name) == function_name) {
                scopes.push_back(current_scope);
                for (size_t i = 0; i < array_variable_indices.size(); i++) {
                    if (static_cast<size_t>(array_variable_indices[i]) >= x.n_args) {
                        continue;
                    }
                    ASR::expr_t* arg = x.m_args[array_variable_indices[i]].m_value;
                    if (arg == nullptr) {
                        continue;
                    }
                    if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*arg)) {
                        arg = ASR::down_cast<ASR::ArrayPhysicalCast_t>(arg)->m_arg;
                    }
                    if (ASR::is_a<ASR::Var_t>(*arg)) {
                        ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(arg);
                        ASR::symbol_t* sym = current_scope->resolve_symbol(ASRUtils::symbol_name(var->m_v));
                        if (sym != nullptr) {
                            scoped_array_variable_map[current_scope->counter][array_variables[i]].push_back(sym);
                        }
                    }
                }
            }

            BaseWalkVisitor::visit_SubroutineCall(x);
        }
};

// Collects the names of the procedures that a symbol calls or declares as an
// interface.
class ProcedureNameCollector: public ASR::BaseWalkVisitor<ProcedureNameCollector> {
    public:
        std::unordered_set<std::string> names;

        void visit_Function(const ASR::Function_t &x) {
            if (ASRUtils::get_FunctionType(x)->m_deftype == ASR::deftypeType::Interface) {
                names.insert(x.m_name);
            }
            BaseWalkVisitor::visit_Function(x);
        }

        void visit_FunctionCall(const ASR::FunctionCall_t &x) {
            names.insert(ASRUtils::symbol_name(x.m_name));
            BaseWalkVisitor::visit_FunctionCall(x);
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
            names.insert(ASRUtils::symbol_name(x.m_name));
            BaseWalkVisitor::visit_SubroutineCall(x);
        }
};

// Finds the global and module symbols that can contain calls to a procedure,
// so that looking up the callers of one procedure does not walk the whole
// program. The names are collected once. This pass moves calls only into
// symbols that it creates, and those are never skipped.
class ProcedureCallIndex {
    private:
        bool built = false;
        std::unordered_set<const ASR::symbol_t*> indexed_symbols;
        std::unordered_map<std::string, std::unordered_set<const ASR::symbol_t*>> symbols_by_name;

        template <typename F>
        static void for_each_symbol(const ASR::TranslationUnit_t &unit, F visit) {
            for (auto &item : unit.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Module_t>(*item.second)) {
                    for (auto &member : ASR::down_cast<ASR::Module_t>(item.second)->m_symtab->get_scope()) {
                        visit(member.second);
                    }
                } else {
                    visit(item.second);
                }
            }
        }

        void build(const ASR::TranslationUnit_t &unit) {
            for_each_symbol(unit, [&](const ASR::symbol_t *sym) {
                ProcedureNameCollector collector;
                collector.visit_symbol(*sym);
                for (const std::string &name : collector.names) {
                    symbols_by_name[name].insert(sym);
                }
                indexed_symbols.insert(sym);
            });
            built = true;
        }

    public:
        template <typename Visitor>
        void visit_possible_callers(const ASR::TranslationUnit_t &unit,
                const std::string &name, Visitor &visitor) {
            if (!built) build(unit);
            const std::unordered_set<const ASR::symbol_t*> &callers = symbols_by_name[name];
            for_each_symbol(unit, [&](const ASR::symbol_t *sym) {
                if (callers.count(sym) || !indexed_symbols.count(sym)) {
                    visitor.visit_symbol(*sym);
                }
            });
        }
};

class ReplaceReductionVariable: public ASR::BaseExprReplacer<ReplaceReductionVariable> {
    private:
        Allocator& al;
    public:
        ASR::expr_t* data_expr;
        SymbolTable* current_scope;
        std::string thread_data_name;
        std::vector<std::string> reduction_variables;

        ReplaceReductionVariable(Allocator& al_) :
            al(al_) {}

        void replace_Var(ASR::Var_t* x) {
            if (std::find(reduction_variables.begin(), reduction_variables.end(), ASRUtils::symbol_name(x->m_v)) != reduction_variables.end()) {
                ASR::symbol_t* sym = current_scope->get_symbol(thread_data_name + "_" + std::string(ASRUtils::symbol_name(x->m_v)));
                LCOMPILERS_ASSERT(sym != nullptr);
                *current_expr = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, x->base.base.loc, data_expr, sym, ASRUtils::symbol_type(sym), nullptr));
            }
        }
};

class ReductionVariableVisitor: public ASR::CallReplacerOnExpressionsVisitor<ReductionVariableVisitor> {
    private:
        ASR::expr_t* data_expr;
        SymbolTable* current_scope;
        std::string thread_data_name;
        ReplaceReductionVariable replacer;
        std::vector<std::string> reduction_variables;

    public:
        ReductionVariableVisitor(Allocator &al_, SymbolTable* current_scope_, std::string thread_data_name_, ASR::expr_t* data_expr_,
            std::vector<std::string> reduction_variables_) :
            data_expr(data_expr_), current_scope(current_scope_), thread_data_name(thread_data_name_), replacer(al_) {
                reduction_variables = reduction_variables_;
            }

        void call_replacer() {
            replacer.data_expr = data_expr;
            replacer.current_expr = current_expr;
            replacer.current_scope = current_scope;
            replacer.thread_data_name = thread_data_name;
            replacer.reduction_variables = reduction_variables;
            replacer.replace_expr(*current_expr);
        }
};

class ReplaceSharedDescriptorArray: public ASR::BaseExprReplacer<ReplaceSharedDescriptorArray> {
    private:
        Allocator& al;
    public:
        ASR::expr_t* data_expr;
        SymbolTable* current_scope;
        std::string thread_data_name;
        const std::set<std::string> &shared_descriptor_arrays;

        ReplaceSharedDescriptorArray(Allocator& al_,
                const std::set<std::string> &shared_descriptor_arrays_) :
            al(al_), shared_descriptor_arrays(shared_descriptor_arrays_) {}

        void replace_Var(ASR::Var_t* x) {
            std::string name = ASRUtils::symbol_name(x->m_v);
            if (shared_descriptor_arrays.count(name) != 0 &&
                    ASRUtils::symbol_parent_symtab(x->m_v) == current_scope) {
                ASR::symbol_t* sym = current_scope->get_symbol(thread_data_name + "_" + name);
                LCOMPILERS_ASSERT(sym != nullptr);
                *current_expr = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
                    al, x->base.base.loc, data_expr, sym, ASRUtils::symbol_type(sym), nullptr));
            }
        }
};

class SharedDescriptorArrayVisitor: public ASR::CallReplacerOnExpressionsVisitor<SharedDescriptorArrayVisitor> {
    private:
        ASR::expr_t* data_expr;
        SymbolTable* current_scope;
        std::string thread_data_name;
        ReplaceSharedDescriptorArray replacer;

    public:
        SharedDescriptorArrayVisitor(Allocator &al_, SymbolTable* current_scope_,
                std::string thread_data_name_, ASR::expr_t* data_expr_,
                const std::set<std::string> &shared_descriptor_arrays_) :
            data_expr(data_expr_), current_scope(current_scope_),
            thread_data_name(thread_data_name_),
            replacer(al_, shared_descriptor_arrays_) {}

        void call_replacer() {
            replacer.data_expr = data_expr;
            replacer.current_expr = current_expr;
            replacer.current_scope = current_scope;
            replacer.thread_data_name = thread_data_name;
            replacer.replace_expr(*current_expr);
        }

        void visit_BlockCall(const ASR::BlockCall_t &x) {
            visit_symbol(*x.m_m);
        }

        void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
            visit_symbol(*x.m_m);
        }
};

// The copies of procedures and local derived types contained in a program or
// procedure that code moved out of it uses, keyed by the original symbol (see
// import_procedure_implementation and import_struct_declaration).
struct OpenMPOutlineState {
    diag::Diagnostics &diagnostics;
    std::map<ASR::Function_t*, ASR::symbol_t*> procedure_copies;
    std::map<ASR::Struct_t*, ASR::symbol_t*> struct_copies;
    // For each outlined region's SymbolTable, maps the name of a shared
    // pointer/allocatable array variable to {tdata_sym, member_ext_sym} so
    // references to the variable in the outlined region directly access
    // `tdata%<name>` instead of a per-thread descriptor copy.
    std::map<SymbolTable*, std::map<std::string, std::pair<ASR::symbol_t*, ASR::symbol_t*>>>
        shared_descriptor_members;
    bool failed = false;

    OpenMPOutlineState(diag::Diagnostics &diagnostics_) :
        diagnostics(diagnostics_) {}
};

static ASR::symbol_t* import_procedure_implementation(Allocator &al,
        OpenMPOutlineState &copies, SymbolTable* scope, ASR::symbol_t* proc);
static ASR::symbol_t* import_struct_declaration(Allocator &al,
        OpenMPOutlineState &copies, SymbolTable* scope, ASR::symbol_t* decl);
static void import_scope_type_declarations(Allocator &al,
        OpenMPOutlineState &copies, SymbolTable* symtab);

// True if `proc` is a procedure (not a procedure variable) that is a dummy
// argument of the procedure that declares it.
static bool is_dummy_procedure(ASR::symbol_t* proc) {
    if (!ASR::is_a<ASR::Function_t>(*proc)) {
        return false;
    }
    ASR::asr_t* owner = ASR::down_cast<ASR::Function_t>(proc)->m_symtab->parent->asr_owner;
    if (owner == nullptr || !ASR::is_a<ASR::symbol_t>(*owner) ||
            !ASR::is_a<ASR::Function_t>(*ASR::down_cast<ASR::symbol_t>(owner))) {
        return false;
    }
    return ASRUtils::is_dummy_argument(*ASR::down_cast<ASR::Function_t>(
        ASR::down_cast<ASR::symbol_t>(owner)), proc);
}

// The symbol in `scope` for `sym`, a module-scope variable referenced by code
// moved into `scope` (for example, a copied internal procedure accessing a
// variable of its enclosing module). Imports it through an ExternalSymbol so
// the moved code stays self-contained at translation-unit scope. Returns
// nullptr for any symbol that is not a module-scope variable.
static ASR::symbol_t* import_module_variable(Allocator &al,
        SymbolTable* scope, ASR::symbol_t* sym) {
    if (sym == nullptr) return nullptr;
    ASR::symbol_t* target = ASRUtils::symbol_get_past_external(sym);
    if (!ASR::is_a<ASR::Variable_t>(*target)) {
        return nullptr;
    }
    ASR::symbol_t* owner = ASRUtils::get_asr_owner(target);
    if (owner == nullptr || !ASR::is_a<ASR::Module_t>(*owner)) {
        return nullptr;
    }
    std::string name = ASRUtils::symbol_name(sym);
    if (ASR::symbol_t* existing = scope->get_symbol(name)) {
        if (ASRUtils::symbol_get_past_external(existing) == target) {
            return existing;
        }
        name = scope->get_unique_name(name, false);
    }
    if (scope->resolve_symbol(name) == target) {
        return target;
    }
    ASR::symbol_t* imported = nullptr;
    if (ASR::is_a<ASR::ExternalSymbol_t>(*sym)) {
        ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(sym);
        imported = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
            al, sym->base.loc, scope, s2c(al, name), ext->m_external,
            ext->m_module_name, ext->m_scope_names, ext->n_scope_names,
            ext->m_original_name, ext->m_access));
    } else {
        ASR::Module_t* mod = ASR::down_cast<ASR::Module_t>(owner);
        imported = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
            al, sym->base.loc, scope, s2c(al, name), target,
            mod->m_name, nullptr, 0, ASRUtils::symbol_name(target),
            ASR::accessType::Public));
    }
    scope->add_symbol(name, imported);
    return imported;
}

static void collect_external_module_deps_from_scope(Allocator &al,
        SymbolTable* symtab, const ASR::Module_t* self_mod, SetChar &deps) {
    for (auto &item : symtab->get_scope()) {
        ASR::symbol_t* sym = item.second;
        if (ASR::is_a<ASR::ExternalSymbol_t>(*sym)) {
            ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(sym);
            if (ext->m_external != nullptr) {
                ASR::Module_t* dep_mod = ASRUtils::get_sym_module(ext->m_external);
                if (dep_mod != nullptr && dep_mod != self_mod &&
                        std::string(dep_mod->m_name) != std::string(self_mod->m_name)) {
                    deps.push_back(al, dep_mod->m_name);
                }
            }
        } else if (ASR::is_a<ASR::Function_t>(*sym)) {
            collect_external_module_deps_from_scope(al,
                ASR::down_cast<ASR::Function_t>(sym)->m_symtab, self_mod, deps);
        } else if (ASR::is_a<ASR::Block_t>(*sym)) {
            collect_external_module_deps_from_scope(al,
                ASR::down_cast<ASR::Block_t>(sym)->m_symtab, self_mod, deps);
        } else if (ASR::is_a<ASR::AssociateBlock_t>(*sym)) {
            collect_external_module_deps_from_scope(al,
                ASR::down_cast<ASR::AssociateBlock_t>(sym)->m_symtab, self_mod, deps);
        } else if (ASR::is_a<ASR::Struct_t>(*sym)) {
            collect_external_module_deps_from_scope(al,
                ASR::down_cast<ASR::Struct_t>(sym)->m_symtab, self_mod, deps);
        }
    }
}

// Records every module referenced by ExternalSymbols inside synthetic module
// `mod` into `mod->m_dependencies` so module codegen ordering emits those
// modules (and their global variables/types/procedures) before `mod`.
static void populate_external_module_dependencies(Allocator &al, ASR::Module_t* mod) {
    SetChar deps;
    deps.reserve(al, mod->n_dependencies + 1);
    for (size_t i = 0; i < mod->n_dependencies; i++) {
        deps.push_back(al, mod->m_dependencies[i]);
    }
    collect_external_module_deps_from_scope(al, mod->m_symtab, mod, deps);
    mod->m_dependencies = deps.p;
    mod->n_dependencies = deps.size();
}

// The symbol in `scope` for `proc`, a procedure referenced by code moved into
// `scope`, e.g. a procedure actual, the source or the interface of a procedure
// cast, or the interface of a procedure variable. A procedure without a body
// (an interface, or a procedure with an implicit interface) is declared in
// `scope`; a procedure with a body is imported (see
// import_procedure_implementation). Null for any other procedure.
static ASR::symbol_t* import_procedure_declaration(Allocator &al,
        OpenMPOutlineState &copies, SymbolTable* scope, ASR::symbol_t* proc) {
    if (copies.failed) return nullptr;
    std::string name = ASRUtils::symbol_name(proc);
    ASR::symbol_t* existing = scope->get_symbol(name);
    if (existing != nullptr) {
        return existing;
    }
    if (ASR::is_a<ASR::ExternalSymbol_t>(*proc)) {
        ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(proc);
        ASR::symbol_t* owner = ASRUtils::get_asr_owner(ext->m_external);
        if (owner == nullptr || !ASR::is_a<ASR::Module_t>(*owner)) {
            return nullptr;
        }
        ASR::symbol_t* imported = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
            al, proc->base.loc, scope, ext->m_name, ext->m_external, ext->m_module_name,
            ext->m_scope_names, ext->n_scope_names, ext->m_original_name, ext->m_access));
        scope->add_symbol(name, imported);
        return imported;
    }
    if (!ASR::is_a<ASR::Function_t>(*proc)) {
        return nullptr;
    }
    ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(proc);
    ASR::deftypeType deftype = ASRUtils::get_FunctionType(fn)->m_deftype;
    if (deftype == ASR::deftypeType::Implementation) {
        return import_procedure_implementation(al, copies, scope, proc);
    }
    if (deftype != ASR::deftypeType::Interface &&
            deftype != ASR::deftypeType::ImplicitInterface) {
        return nullptr;
    }
    // A dummy procedure is a value of the procedure it belongs to, not a
    // procedure that can be declared elsewhere.
    if (is_dummy_procedure(proc)) {
        return nullptr;
    }
    ASRUtils::SymbolDuplicator duplicator(al);
    ASR::symbol_t* declaration = duplicator.duplicate_Function(fn, scope);
    if (declaration == nullptr) {
        return nullptr;
    }
    scope->add_symbol(name, declaration);
    // A dummy argument of the declaration can be a procedure outside of it
    // (a call-site interface names a procedure actual itself), which is
    // imported as well.
    ASR::Function_t* declaration_fn = ASR::down_cast<ASR::Function_t>(declaration);
    for (size_t i = 0; i < declaration_fn->n_args; i++) {
        if (!ASR::is_a<ASR::Var_t>(*declaration_fn->m_args[i])) {
            continue;
        }
        ASR::Var_t* arg = ASR::down_cast<ASR::Var_t>(declaration_fn->m_args[i]);
        if (declaration_fn->m_symtab->resolve_symbol(ASRUtils::symbol_name(arg->m_v))
                == arg->m_v) {
            continue;
        }
        ASR::symbol_t* imported = import_procedure_declaration(al, copies, scope, arg->m_v);
        if (copies.failed) return nullptr;
        if (imported != nullptr) {
            arg->m_v = imported;
        }
    }
    return declaration;
}

// The symbol named `name` in `scope` or in a scope enclosing it, up to and
// including `outermost`: a scope nested in a visited procedure sees the
// symbols of the scopes of the procedure that enclose it, but not the symbols
// outside of the procedure.
static ASR::symbol_t* resolve_symbol_within(SymbolTable* scope,
        SymbolTable* outermost, const std::string &name) {
    for (SymbolTable* s = scope; s != nullptr; s = s->parent) {
        if (ASR::symbol_t* sym = s->get_symbol(name)) {
            return sym;
        }
        if (s == outermost) {
            break;
        }
    }
    return nullptr;
}

static ASR::expr_t* make_shared_descriptor_member_expr(Allocator &al,
        const OpenMPOutlineState &copies, SymbolTable* scope,
        const std::string &name, const Location &loc) {
    auto scope_it = copies.shared_descriptor_members.find(scope);
    if (scope_it == copies.shared_descriptor_members.end()) {
        return nullptr;
    }
    auto mem_it = scope_it->second.find(name);
    if (mem_it == scope_it->second.end()) {
        return nullptr;
    }
    ASR::expr_t* tdata_var = ASRUtils::EXPR(ASR::make_Var_t(
        al, loc, mem_it->second.first));
    ASR::symbol_t* member_sym = mem_it->second.second;
    return ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
        al, loc, tdata_var, member_sym,
        ASRUtils::symbol_type(member_sym), nullptr));
}

// The symbol in `current_scope` that names `component`, a procedure pointer
// component called by code moved into `current_scope`. It refers to the
// component of the derived type that `import_struct_declaration` makes
// visible there.
static ASR::symbol_t* import_procedure_component(Allocator &al,
        OpenMPOutlineState &copies, SymbolTable* current_scope,
        SymbolTable* outermost_scope, ASR::symbol_t* component) {
    ASR::symbol_t* member = ASRUtils::symbol_get_past_external(component);
    ASR::symbol_t* owner = ASRUtils::get_asr_owner(member);
    LCOMPILERS_ASSERT(owner != nullptr && ASR::is_a<ASR::Struct_t>(*owner));
    ASR::symbol_t* struct_decl = import_struct_declaration(al, copies,
        current_scope, owner);
    if (copies.failed || struct_decl == nullptr) return nullptr;
    ASR::symbol_t* struct_def = ASRUtils::symbol_get_past_external(struct_decl);
    bool copied = struct_def != owner;
    if (copied) {
        member = ASR::down_cast<ASR::Struct_t>(struct_def)->m_symtab->get_symbol(
            ASRUtils::symbol_name(member));
        LCOMPILERS_ASSERT(member != nullptr);
    }
    std::string name = ASRUtils::symbol_name(component);
    ASR::symbol_t* sym = resolve_symbol_within(current_scope, outermost_scope, name);
    if (sym != nullptr && ASRUtils::symbol_get_past_external(sym) == member) {
        return sym;
    }
    if (current_scope->get_symbol(name) != nullptr) {
        name = current_scope->get_unique_name(name, false);
    }
    char* module_name = ASR::down_cast<ASR::Struct_t>(struct_def)->m_name;
    char** scope_names = nullptr;
    size_t n_scope_names = 0;
    ASR::accessType access = ASR::accessType::Public;
    if (ASR::is_a<ASR::ExternalSymbol_t>(*component)) {
        ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(component);
        access = ext->m_access;
        if (!copied) {
            module_name = ext->m_module_name;
            scope_names = ext->m_scope_names;
            n_scope_names = ext->n_scope_names;
        }
    }
    sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al,
        component->base.loc, current_scope, s2c(al, name), member,
        module_name, scope_names, n_scope_names,
        ASRUtils::symbol_name(member), access));
    current_scope->add_symbol(name, sym);
    return sym;
}

template <typename T>
static void import_call_target(Allocator &al, OpenMPOutlineState &copies,
        SymbolTable* current_scope, SymbolTable* outermost_scope, const T &x) {
    if (copies.failed) return;
    T* x_copy = const_cast<T*>(&x);
    ASR::symbol_t* target = ASRUtils::symbol_get_past_external(x.m_name);
    if (ASR::is_a<ASR::Variable_t>(*target) && x.m_dt != nullptr) {
        // A call through a procedure pointer component of `x.m_dt`.
        ASR::symbol_t* component = import_procedure_component(al, copies,
            current_scope, outermost_scope, x.m_name);
        if (copies.failed) return;
        LCOMPILERS_ASSERT(component != nullptr);
        x_copy->m_name = component;
        if (x_copy->m_original_name) {
            ASR::symbol_t* original = import_procedure_declaration(al, copies,
                current_scope, x_copy->m_original_name);
            if (copies.failed) return;
            x_copy->m_original_name = original ? original : component;
        }
        return;
    }
    if (ASR::is_a<ASR::Variable_t>(*target)) {
        // A call through a procedure variable, which is either declared in
        // the visited scopes or is a module-scope procedure pointer.
        ASR::symbol_t* var_sym = resolve_symbol_within(current_scope, outermost_scope,
            ASRUtils::symbol_name(x.m_name));
        if (var_sym == nullptr) {
            var_sym = import_module_variable(al, current_scope, x.m_name);
        }
        LCOMPILERS_ASSERT(var_sym != nullptr);
        x_copy->m_name = var_sym;
        if (x_copy->m_original_name) {
            ASR::symbol_t* original = import_procedure_declaration(al, copies,
                current_scope, x_copy->m_original_name);
            if (copies.failed) return;
            x_copy->m_original_name = original ? original : var_sym;
        }
        return;
    }
    if (ASR::is_a<ASR::StructMethodDeclaration_t>(*target)) {
        // A type-bound procedure call: keep the StructMethodDeclaration
        // target (preserving method metadata and dynamic dispatch) and
        // import its ExternalSymbol into the outlined scope if needed.
        ASR::symbol_t* method_sym = resolve_symbol_within(current_scope, outermost_scope,
            ASRUtils::symbol_name(x.m_name));
        if (method_sym == nullptr
                || ASRUtils::symbol_get_past_external(method_sym) != target) {
            if (ASR::is_a<ASR::ExternalSymbol_t>(*x.m_name)) {
                ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(x.m_name);
                std::string sym_name = ASRUtils::symbol_name(x.m_name);
                if (current_scope->get_symbol(sym_name) != nullptr) {
                    sym_name = current_scope->get_unique_name(sym_name, false);
                }
                method_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
                    al, x.base.base.loc, current_scope, s2c(al, sym_name),
                    ext->m_external, ext->m_module_name,
                    ext->m_scope_names, ext->n_scope_names,
                    ext->m_original_name, ext->m_access));
                current_scope->add_symbol(sym_name, method_sym);
            } else {
                method_sym = x.m_name;
            }
        }
        x_copy->m_name = method_sym;
        if (x_copy->m_original_name != nullptr) {
            x_copy->m_original_name = method_sym;
        }
        return;
    }
    ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(target);
    ASR::asr_t* asr_owner = ASRUtils::symbol_parent_symtab(x.m_name)->asr_owner;
    if (asr_owner == nullptr) {
        // The symbol was imported into the scope of a region nested in
        // this one, which is still being moved out; import what it
        // refers to here as well.
        ASR::symbol_t* func_sym = import_procedure_implementation(al, copies,
            current_scope, x.m_name);
        if (copies.failed) return;
        LCOMPILERS_ASSERT(func_sym != nullptr);
        x_copy->m_name = func_sym;
        x_copy->m_original_name = func_sym;
        return;
    }
    if (!ASR::is_a<ASR::symbol_t>(*asr_owner)) {
        // A procedure of the translation unit is visible everywhere.
        return;
    }
    // The outline is parented at the translation unit, so it does not
    // contain a callee declared in the caller. Import one that is not
    // already there. A local interface has no body to import; duplicate
    // the declaration. Any other procedure is imported from its module,
    // or copied into one when a program or procedure contains it. Do not
    // resolve the name outside the outline: a module sibling is not in
    // that parent chain.
    ASR::symbol_t* func_sym = resolve_symbol_within(current_scope, outermost_scope,
        ASRUtils::symbol_name(x.m_name));
    if (func_sym == nullptr) {
        ASR::deftypeType deftype = ASRUtils::get_FunctionType(fn)->m_deftype;
        ASR::symbol_t* proc_owner = ASRUtils::get_asr_owner(&fn->base);
        bool in_module = proc_owner != nullptr
            && ASR::is_a<ASR::Module_t>(*proc_owner);
        if (!in_module && (deftype == ASR::deftypeType::Interface
                || deftype == ASR::deftypeType::ImplicitInterface)) {
            func_sym = import_procedure_declaration(al, copies, current_scope,
                &fn->base);
        } else {
            func_sym = import_procedure_implementation(al, copies,
                current_scope, x.m_name);
        }
    }
    if (copies.failed) return;
    LCOMPILERS_ASSERT(func_sym != nullptr);
    x_copy->m_name = func_sym;
    x_copy->m_original_name = func_sym;
}

class ReplaceExpression: public ASR::BaseExprReplacer<ReplaceExpression> {
    private:
        Allocator& al;
        OpenMPOutlineState& copies;
    public:
        SymbolTable* current_scope;
        SymbolTable* outermost_scope;
        bool array_physical_changed = false;
        const std::set<std::string>* skip_shared_descriptors = nullptr;
        bool in_omp_var_clause = false;
        bool in_nested_region = false;

        ReplaceExpression(Allocator& al_, OpenMPOutlineState& copies_) :
            al(al_), copies(copies_) {}

        void replace_Var(ASR::Var_t* x) {
            if (copies.failed) return;
            std::string name = ASRUtils::symbol_name(x->m_v);
            ASR::symbol_t* sym = resolve_symbol_within(current_scope, outermost_scope,
                name);
            if (sym != nullptr && !in_omp_var_clause && !in_nested_region
                    && (skip_shared_descriptors == nullptr || !skip_shared_descriptors->count(name))
                    && ASRUtils::symbol_parent_symtab(sym) == outermost_scope) {
                if (ASR::expr_t* member = make_shared_descriptor_member_expr(
                        al, copies, outermost_scope, name, x->base.base.loc)) {
                    *current_expr = member;
                    return;
                }
            }
            if (sym == nullptr) {
                sym = import_module_variable(al, current_scope, x->m_v);
            }
            if (sym == nullptr) {
                sym = import_procedure_declaration(al, copies, current_scope, x->m_v);
                if (copies.failed) return;
            }
            if (sym == nullptr) {
                // Nothing to import: the verifier reports a reference that
                // is out of scope.
                return;
            }
            ASR::symbol_t* old_target = ASRUtils::symbol_get_past_external(x->m_v);
            ASR::symbol_t* new_target = ASRUtils::symbol_get_past_external(sym);
            if (ASR::is_a<ASR::Variable_t>(*old_target) && ASR::is_a<ASR::Variable_t>(*new_target)) {
                ASR::ttype_t* old_type = ASRUtils::symbol_type(old_target);
                ASR::ttype_t* new_type = ASRUtils::symbol_type(new_target);
                if (old_type != nullptr && new_type != nullptr &&
                        ASRUtils::is_array(old_type) && ASRUtils::is_array(new_type) &&
                        ASRUtils::extract_physical_type(old_type) != ASRUtils::extract_physical_type(new_type)) {
                    array_physical_changed = true;
                }
            }
            *current_expr = ASRUtils::EXPR(ASR::make_Var_t(al, x->base.base.loc, sym));
        }

        void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x) {
            if (copies.failed) return;
            ASR::BaseExprReplacer<ReplaceExpression>::replace_ArrayPhysicalCast(x);
            if (copies.failed) return;
            ASR::ttype_t* arg_type = ASRUtils::expr_type(x->m_arg);
            if (!ASRUtils::is_array(arg_type)) return;
            ASR::array_physical_typeType actual_old = ASRUtils::extract_physical_type(arg_type);
            if (actual_old == x->m_new) {
                *current_expr = x->m_arg;
                array_physical_changed = true;
            } else if (actual_old != x->m_old) {
                x->m_old = actual_old;
                array_physical_changed = true;
            }
        }

        void replace_FunctionCall(ASR::FunctionCall_t* x) {
            if (copies.failed) return;
            // Import/rewrite the callee before replacing and rematching call
            // arguments: otherwise rematch_call_args would compare rewritten
            // argument types (e.g. copied host-frame Struct_t) against the
            // original uncopied callee's dummy parameters.
            import_call_target(al, copies, current_scope, outermost_scope, *x);
            if (copies.failed) return;
            bool changed_before = array_physical_changed;
            array_physical_changed = false;
            ASR::BaseExprReplacer<ReplaceExpression>::replace_FunctionCall(x);
            if (!copies.failed && array_physical_changed) {
                ASRUtils::rematch_call_args(al, *x);
            }
            array_physical_changed = changed_before || array_physical_changed;
        }

        void replace_StructInstanceMember(ASR::StructInstanceMember_t* x) {
            if (copies.failed) return;
            ASR::BaseExprReplacer<ReplaceExpression>::replace_StructInstanceMember(x);
            if (copies.failed || x->m_m == nullptr) return;
            ASR::symbol_t* orig_member = ASRUtils::symbol_get_past_external(x->m_m);
            SymbolTable* member_scope = ASRUtils::symbol_parent_symtab(orig_member);
            if (member_scope != nullptr && member_scope->asr_owner != nullptr &&
                    ASR::is_a<ASR::symbol_t>(*member_scope->asr_owner) &&
                    ASR::is_a<ASR::Struct_t>(*ASR::down_cast<ASR::symbol_t>(
                        member_scope->asr_owner))) {
                ASR::Struct_t* orig_st = ASR::down_cast<ASR::Struct_t>(
                    ASR::down_cast<ASR::symbol_t>(member_scope->asr_owner));
                ASR::symbol_t* mapped_decl = import_struct_declaration(
                    al, copies, current_scope, &orig_st->base);
                if (copies.failed || mapped_decl == nullptr) return;
                ASR::symbol_t* mapped_def = ASRUtils::symbol_get_past_external(mapped_decl);
                if (mapped_def != &orig_st->base && ASR::is_a<ASR::Struct_t>(*mapped_def)) {
                    ASR::Struct_t* copied_st = ASR::down_cast<ASR::Struct_t>(mapped_def);
                    ASR::symbol_t* new_m = copied_st->m_symtab->get_symbol(
                        ASRUtils::symbol_name(orig_member));
                    if (new_m != nullptr) {
                        if (ASR::is_a<ASR::ExternalSymbol_t>(*x->m_m)) {
                            ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(x->m_m);
                            if (resolve_symbol_within(current_scope, outermost_scope,
                                    ext->m_name) == x->m_m) {
                                ext->m_external = new_m;
                                ext->m_module_name = copied_st->m_name;
                            } else {
                                std::string ext_name = current_scope->get_unique_name(
                                    ext->m_name, false);
                                ASR::symbol_t* new_ext = ASR::down_cast<ASR::symbol_t>(
                                    ASR::make_ExternalSymbol_t(al, ext->base.base.loc,
                                        current_scope, s2c(al, ext_name), new_m,
                                        copied_st->m_name, nullptr, 0,
                                        ASRUtils::symbol_name(new_m), ext->m_access));
                                current_scope->add_symbol(ext_name, new_ext);
                                x->m_m = new_ext;
                            }
                        } else {
                            x->m_m = new_m;
                        }
                    }
                }
            }
        }

        void replace_StructConstructor(ASR::StructConstructor_t* x) {
            if (copies.failed) return;
            ASR::BaseExprReplacer<ReplaceExpression>::replace_StructConstructor(x);
            if (copies.failed || x->m_dt_sym == nullptr) return;
            x->m_dt_sym = import_struct_declaration(al, copies, current_scope, x->m_dt_sym);
        }

        void replace_StructConstant(ASR::StructConstant_t* x) {
            if (copies.failed) return;
            ASR::BaseExprReplacer<ReplaceExpression>::replace_StructConstant(x);
            if (copies.failed || x->m_dt_sym == nullptr) return;
            x->m_dt_sym = import_struct_declaration(al, copies, current_scope, x->m_dt_sym);
        }

};

class DoConcurrentStatementVisitor : public ASR::CallReplacerOnExpressionsVisitor<DoConcurrentStatementVisitor> {
    private:
        Allocator& al;
        OpenMPOutlineState& copies;
        ReplaceExpression replacer;
        // The scope the visitor starts in: a region, or a copied procedure.
        SymbolTable* outermost_scope;

    public:
        // `current_scope` is the base visitor's, which follows the scopes
        // nested in a visited procedure (contained procedures, interfaces,
        // BLOCKs), so their symbols resolve in their own scope first, then in
        // the enclosing scopes up to `outermost_scope`.
        DoConcurrentStatementVisitor(Allocator &al_, SymbolTable* current_scope_,
                OpenMPOutlineState &copies_) :
            al(al_), copies(copies_), replacer(al_, copies_),
            outermost_scope(current_scope_) {
            current_scope = current_scope_;
            outermost_scope = enclosing_non_block_scope(outermost_scope);
        }

    void set_skip_shared_descriptors(const std::set<std::string>* skip) {
        replacer.skip_shared_descriptors = skip;
    }

    // Inside any nested OpenMP construct (parallel, critical, atomic, task,
    // ...), resolve symbols in this scope (so the enclosing construct's
    // private and reduction copies apply to it), but keep shared descriptor
    // arrays as plain variables. A nested parallel region packs them into
    // its own thread data when it is outlined, where referring to this
    // scope's thread data would be invalid; the remaining plain references
    // are rewritten later by SharedDescriptorArrayVisitor.
    bool keep_descriptors_in_nested_regions = false;

    void visit_OMPRegion(const ASR::OMPRegion_t &x) {
        bool saved = replacer.in_nested_region;
        if (keep_descriptors_in_nested_regions) {
            replacer.in_nested_region = true;
        }
        ASR::CallReplacerOnExpressionsVisitor<DoConcurrentStatementVisitor>::visit_OMPRegion(x);
        replacer.in_nested_region = saved;
    }

    void visit_OMPPrivate(const ASR::OMPPrivate_t &x) {
        bool saved = replacer.in_omp_var_clause;
        replacer.in_omp_var_clause = true;
        ASR::CallReplacerOnExpressionsVisitor<DoConcurrentStatementVisitor>::visit_OMPPrivate(x);
        replacer.in_omp_var_clause = saved;
    }

    void visit_OMPFirstPrivate(const ASR::OMPFirstPrivate_t &x) {
        bool saved = replacer.in_omp_var_clause;
        replacer.in_omp_var_clause = true;
        ASR::CallReplacerOnExpressionsVisitor<DoConcurrentStatementVisitor>::visit_OMPFirstPrivate(x);
        replacer.in_omp_var_clause = saved;
    }

    void visit_OMPLastPrivate(const ASR::OMPLastPrivate_t &x) {
        bool saved = replacer.in_omp_var_clause;
        replacer.in_omp_var_clause = true;
        ASR::CallReplacerOnExpressionsVisitor<DoConcurrentStatementVisitor>::visit_OMPLastPrivate(x);
        replacer.in_omp_var_clause = saved;
    }

    void visit_OMPShared(const ASR::OMPShared_t &x) {
        bool saved = replacer.in_omp_var_clause;
        replacer.in_omp_var_clause = true;
        ASR::CallReplacerOnExpressionsVisitor<DoConcurrentStatementVisitor>::visit_OMPShared(x);
        replacer.in_omp_var_clause = saved;
    }

    void visit_OMPReduction(const ASR::OMPReduction_t &x) {
        bool saved = replacer.in_omp_var_clause;
        replacer.in_omp_var_clause = true;
        ASR::CallReplacerOnExpressionsVisitor<DoConcurrentStatementVisitor>::visit_OMPReduction(x);
        replacer.in_omp_var_clause = saved;
    }

    void visit_stmt(const ASR::stmt_t &x) {
        if (copies.failed) return;
        ASR::BaseVisitor<DoConcurrentStatementVisitor>::visit_stmt(x);
    }

    void visit_expr(const ASR::expr_t &x) {
        if (copies.failed) return;
        ASR::BaseVisitor<DoConcurrentStatementVisitor>::visit_expr(x);
    }

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        if (copies.failed) return;
        ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(x.m_m);
        if (block->m_symtab->parent != current_scope) {
            ASRUtils::SymbolDuplicator duplicator(al);
            ASR::Block_t* copy = ASR::down_cast<ASR::Block_t>(
                duplicator.duplicate_Block(block, current_scope));
            duplicator.fixup_local_declarations(copy->m_symtab, block->m_symtab);
            import_scope_type_declarations(al, copies, copy->m_symtab);
            if (copies.failed) return;
            duplicator.fixup_nested_block_bodies(copy->m_symtab, block->m_symtab);
            Vec<ASR::stmt_t*> body;
            if (!duplicator.reduplicate_body_in_scope(copy->m_symtab,
                    block->m_symtab, block->m_body, block->n_body, body)) {
                copies.failed = true;
                copies.diagnostics.message_label(
                    "could not copy block body while outlining an openmp region",
                    {x.base.base.loc}, "block body could not be copied",
                    diag::Level::Error, diag::Stage::ASRPass);
                return;
            }
            copy->m_body = body.p;
            copy->n_body = body.n;
            copy->m_name = s2c(al, current_scope->get_unique_name(block->m_name, false));
            visit_Block(*copy);
            if (copies.failed) return;
            current_scope->add_symbol(copy->m_name, &copy->base);
            const_cast<ASR::BlockCall_t&>(x).m_m = &copy->base;
            return;
        }
        visit_Block(*block);
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        if (copies.failed) return;
        ASR::AssociateBlock_t* block = ASR::down_cast<ASR::AssociateBlock_t>(x.m_m);
        if (block->m_symtab->parent != current_scope) {
            ASRUtils::SymbolDuplicator duplicator(al);
            ASR::symbol_t* dup = duplicator.duplicate_AssociateBlock(block, current_scope);
            if (dup == nullptr) {
                copies.failed = true;
                copies.diagnostics.message_label(
                    "could not copy associate block while outlining an openmp region",
                    {x.base.base.loc}, "associate block could not be copied",
                    diag::Level::Error, diag::Stage::ASRPass);
                return;
            }
            ASR::AssociateBlock_t* copy = ASR::down_cast<ASR::AssociateBlock_t>(dup);
            duplicator.fixup_local_declarations(copy->m_symtab, block->m_symtab);
            import_scope_type_declarations(al, copies, copy->m_symtab);
            if (copies.failed) return;
            duplicator.fixup_nested_block_bodies(copy->m_symtab, block->m_symtab);
            Vec<ASR::stmt_t*> body;
            if (!duplicator.reduplicate_body_in_scope(copy->m_symtab,
                    block->m_symtab, block->m_body, block->n_body, body)) {
                copies.failed = true;
                copies.diagnostics.message_label(
                    "could not copy associate block body while outlining an openmp region",
                    {x.base.base.loc}, "associate block body could not be copied",
                    diag::Level::Error, diag::Stage::ASRPass);
                return;
            }
            copy->m_body = body.p;
            copy->n_body = body.n;
            copy->m_name = s2c(al, current_scope->get_unique_name(block->m_name, false));
            visit_AssociateBlock(*copy);
            if (copies.failed) return;
            current_scope->add_symbol(copy->m_name, &copy->base);
            const_cast<ASR::AssociateBlockCall_t&>(x).m_m = &copy->base;
            return;
        }
        visit_AssociateBlock(*block);
    }

    void call_replacer() {
        if (copies.failed) return;
        replacer.current_expr = current_expr;
        replacer.current_scope = current_scope;
        replacer.outermost_scope = outermost_scope;
        replacer.replace_expr(*current_expr);
    }

    template <typename T>
    void visit_Call(const T &x) {
        import_call_target(al, copies, current_scope, outermost_scope, x);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        visit_Call(x);
        if (copies.failed) return;
        CallReplacerOnExpressionsVisitor::visit_FunctionCall(x);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        visit_Call(x);
        if (copies.failed) return;
        bool changed_before = replacer.array_physical_changed;
        replacer.array_physical_changed = false;
        CallReplacerOnExpressionsVisitor::visit_SubroutineCall(x);
        if (!copies.failed && replacer.array_physical_changed) {
            ASRUtils::rematch_call_args(al, const_cast<ASR::SubroutineCall_t&>(x));
        }
        replacer.array_physical_changed = changed_before || replacer.array_physical_changed;
    }

    void visit_FunctionPointerCast(const ASR::FunctionPointerCast_t &x) {
        CallReplacerOnExpressionsVisitor::visit_FunctionPointerCast(x);
        if (copies.failed) return;
        if (x.m_to != nullptr) {
            ASR::symbol_t* to = import_procedure_declaration(al, copies, current_scope, x.m_to);
            if (copies.failed) return;
            LCOMPILERS_ASSERT(to != nullptr);
            const_cast<ASR::FunctionPointerCast_t&>(x).m_to = to;
        }
    }
};

// The symbol in `scope` for `decl`, a derived type referenced by code moved
// into `scope`. A module type is imported through an ExternalSymbol. A type
// declared in a program or procedure is copied once into a module at TU scope
// and imported from there, so outlined regions and copied internal procedures
// share the exact same Struct_t definition (required e.g. for host frames).
static ASR::symbol_t* import_struct_declaration(Allocator &al,
        OpenMPOutlineState &copies, SymbolTable* scope, ASR::symbol_t* decl) {
    if (copies.failed || decl == nullptr) return decl;
    if (ASRUtils::is_visible_from(decl, scope)) {
        return decl;
    }
    ASR::symbol_t* definition = ASRUtils::symbol_get_past_external(decl);
    if (!ASR::is_a<ASR::Struct_t>(*definition)) {
        return decl;
    }
    ASR::Struct_t* st = ASR::down_cast<ASR::Struct_t>(definition);
    ASR::symbol_t* target = definition;
    ASR::symbol_t* owner = ASRUtils::get_asr_owner(definition);
    if (owner == nullptr || !ASR::is_a<ASR::Module_t>(*owner)) {
        ASR::symbol_t*& copy = copies.struct_copies[st];
        if (copy == nullptr) {
            SymbolTable* tu_scope = scope->get_tu_scope();
            SymbolTable* module_scope = al.make_new<SymbolTable>(tu_scope);
            char* module_name = s2c(al, tu_scope->get_unique_name(
                "lcompilers_user_defined_types"));
            ASR::symbol_t* module = ASR::down_cast<ASR::symbol_t>(ASR::make_Module_t(al,
                st->base.base.loc, module_scope, module_name, nullptr, nullptr, 0,
                false, false, false, false, nullptr));
            tu_scope->add_symbol(module_name, module);
            ASRUtils::SymbolDuplicator duplicator(al);
            ASR::symbol_t* moved = duplicator.duplicate_Struct(st, module_scope);
            if (moved == nullptr) {
                return decl;
            }
            module_scope->add_symbol(st->m_name, moved);
            copy = moved;
            ASR::Struct_t* moved_st = ASR::down_cast<ASR::Struct_t>(moved);
            if (moved_st->m_parent != nullptr &&
                    !ASRUtils::is_visible_from(moved_st->m_parent, module_scope)) {
                ASR::symbol_t* parent_decl = import_struct_declaration(al, copies,
                    module_scope, moved_st->m_parent);
                if (copies.failed) return nullptr;
                if (parent_decl != nullptr) {
                    moved_st->m_parent = parent_decl;
                }
            }
            std::vector<ASR::Variable_t*> members;
            for (auto &item : moved_st->m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                    members.push_back(ASR::down_cast<ASR::Variable_t>(item.second));
                }
            }
            for (ASR::Variable_t* v : members) {
                if (v->m_type_declaration == nullptr ||
                        ASRUtils::is_visible_from(v->m_type_declaration, moved_st->m_symtab)) {
                    continue;
                }
                ASR::symbol_t* member_def = ASRUtils::symbol_get_past_external(v->m_type_declaration);
                ASR::symbol_t* member_decl = ASR::is_a<ASR::Struct_t>(*member_def)
                    ? import_struct_declaration(al, copies, module_scope, v->m_type_declaration)
                    : import_procedure_declaration(al, copies, module_scope, v->m_type_declaration);
                if (copies.failed) return nullptr;
                if (member_decl != nullptr) {
                    v->m_type_declaration = member_decl;
                }
            }
            SetChar deps;
            deps.reserve(al, members.size());
            for (ASR::Variable_t* v : members) {
                if (v->m_type_declaration != nullptr) {
                    deps.push_back(al, s2c(al, ASRUtils::symbol_name(v->m_type_declaration)));
                }
                ASR::ttype_t* var_type = ASRUtils::type_get_past_pointer(v->m_type);
                if (ASR::is_a<ASR::EnumType_t>(*var_type)) {
                    ASR::symbol_t* enum_sym = ASR::down_cast<ASR::EnumType_t>(var_type)->m_enum_type;
                    if (enum_sym != nullptr &&
                            ASRUtils::symbol_parent_symtab(enum_sym) != moved_st->m_symtab) {
                        deps.push_back(al, s2c(al, ASRUtils::symbol_name(enum_sym)));
                    }
                }
            }
            moved_st->m_dependencies = deps.p;
            moved_st->n_dependencies = deps.n;
            populate_external_module_dependencies(al, ASR::down_cast<ASR::Module_t>(module));
        }
        target = copy;
        owner = ASRUtils::get_asr_owner(target);
    }
    if (owner == nullptr || !ASR::is_a<ASR::Module_t>(*owner)) {
        return decl;
    }
    std::string name = ASRUtils::symbol_name(target);
    if (ASR::symbol_t* existing = scope->get_symbol(name)) {
        if (ASRUtils::symbol_get_past_external(existing) == target) {
            return existing;
        }
        name = scope->get_unique_name(name, false);
    }
    if (scope->resolve_symbol(name) == target) {
        return target;
    }
    ASR::symbol_t* imported = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al,
        decl->base.loc, scope, s2c(al, name), target,
        ASR::down_cast<ASR::Module_t>(owner)->m_name, nullptr, 0,
        ASRUtils::symbol_name(target), ASR::accessType::Public));
    scope->add_symbol(name, imported);
    return imported;
}

static void import_scope_type_declarations(Allocator &al,
        OpenMPOutlineState &copies, SymbolTable* symtab) {
    std::vector<ASR::symbol_t*> syms;
    syms.reserve(symtab->get_scope().size());
    for (auto &item : symtab->get_scope()) {
        syms.push_back(item.second);
    }
    for (ASR::symbol_t* sym : syms) {
        if (ASR::is_a<ASR::Variable_t>(*sym)) {
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
            if (v->m_type_declaration == nullptr ||
                    ASRUtils::is_visible_from(v->m_type_declaration, symtab)) {
                continue;
            }
            ASR::symbol_t* def = ASRUtils::symbol_get_past_external(v->m_type_declaration);
            ASR::symbol_t* decl = ASR::is_a<ASR::Struct_t>(*def)
                ? import_struct_declaration(al, copies, symtab, v->m_type_declaration)
                : import_procedure_declaration(al, copies, symtab, v->m_type_declaration);
            if (copies.failed) return;
            if (decl != nullptr) {
                v->m_type_declaration = decl;
            }
        } else if (ASR::is_a<ASR::Block_t>(*sym)) {
            import_scope_type_declarations(al, copies,
                ASR::down_cast<ASR::Block_t>(sym)->m_symtab);
            if (copies.failed) return;
        } else if (ASR::is_a<ASR::AssociateBlock_t>(*sym)) {
            import_scope_type_declarations(al, copies,
                ASR::down_cast<ASR::AssociateBlock_t>(sym)->m_symtab);
            if (copies.failed) return;
        } else if (ASR::is_a<ASR::Function_t>(*sym)) {
            import_scope_type_declarations(al, copies,
                ASR::down_cast<ASR::Function_t>(sym)->m_symtab);
            if (copies.failed) return;
        }
    }
}

// The symbol in `scope` for `proc`, a procedure with a body used by code moved
// into `scope`. A module procedure is imported from its module. A procedure
// contained in a program or in another procedure cannot be imported from
// there, so it is copied, once, into a module of its own, and the procedures,
// interfaces and declarations the copy refers to are imported into it the
// same way. The copy is recorded in `copies`. The original procedure stays
// where it is; the rest of the program refers to it.
static ASR::symbol_t* import_procedure_implementation(Allocator &al,
        OpenMPOutlineState &copies, SymbolTable* scope, ASR::symbol_t* proc) {
    if (copies.failed) return nullptr;
    std::string name = ASRUtils::symbol_name(proc);
    if (ASR::symbol_t* existing = scope->get_symbol(name)) {
        return existing;
    }
    ASR::symbol_t* target = ASRUtils::symbol_get_past_external(proc);
    if (!ASR::is_a<ASR::Function_t>(*target)) {
        return nullptr;
    }
    ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(target);
    ASR::symbol_t* owner = ASRUtils::get_asr_owner(target);
    if (owner != nullptr && (ASR::is_a<ASR::Program_t>(*owner)
            || ASR::is_a<ASR::Function_t>(*owner))) {
        ASR::symbol_t*& copy = copies.procedure_copies[fn];
        if (copy == nullptr) {
            // A procedure contained in a module procedure is not a direct
            // child of the translation unit. A program procedure is.
            SymbolTable* owner_scope = ASRUtils::symbol_parent_symtab(target);
            SymbolTable* tu_scope = ASR::is_a<ASR::Function_t>(*owner)
                ? owner_scope->get_tu_scope() : owner_scope->parent;
            SymbolTable* module_scope = al.make_new<SymbolTable>(tu_scope);
            ASRUtils::SymbolDuplicator duplicator(al);
            ASR::symbol_t* moved = duplicator.duplicate_Function(fn, module_scope);
            if (moved == nullptr) {
                return nullptr;
            }
            char* module_name = s2c(al, tu_scope->get_unique_name(
                "lcompilers_user_defined_functions"));
            ASR::symbol_t* module = ASR::down_cast<ASR::symbol_t>(ASR::make_Module_t(al,
                fn->base.base.loc, module_scope, module_name, nullptr, nullptr, 0,
                false, false, false, false, nullptr));
            tu_scope->add_symbol(module_name, module);
            module_scope->add_symbol(fn->m_name, moved);
            // Recorded before the copy's body is visited, which can refer to
            // the procedure again.
            copy = moved;
            ASR::Function_t* moved_fn = ASR::down_cast<ASR::Function_t>(moved);
            import_scope_type_declarations(al, copies, moved_fn->m_symtab);
            if (copies.failed) return nullptr;
            DoConcurrentStatementVisitor moved_visitor(al, moved_fn->m_symtab, copies);
            moved_visitor.visit_Function(*moved_fn);
            if (copies.failed) return nullptr;
            populate_external_module_dependencies(al, ASR::down_cast<ASR::Module_t>(module));
        }
        target = copy;
        owner = ASRUtils::get_asr_owner(target);
    }
    if (owner == nullptr || !ASR::is_a<ASR::Module_t>(*owner)) {
        return nullptr;
    }
    if (scope->resolve_symbol(name) == target) {
        return target;
    }
    ASR::symbol_t* imported = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al,
        proc->base.loc, scope, s2c(al, name), target,
        ASR::down_cast<ASR::Module_t>(owner)->m_name, nullptr, 0,
        ASRUtils::symbol_name(target), ASR::accessType::Public));
    scope->add_symbol(name, imported);
    return imported;
}

// The loops that a `collapse(collapse_levels)` construct partitions as one
// iteration space, from the outermost one, `stmt`. The partitioning flattens
// the loops into a rectangular space, so only its rectangular prefix
// (`ASRUtils::rectangular_loop_nest_depth`) is collapsed. A loop whose bounds
// depend on the index of an enclosing collapsed loop, and the loops inside
// it, stay sequential loops in the body of the partitioned ones, which is
// the same set of iterations.
static std::vector<ASR::DoLoop_t*> collapsed_loop_nest(ASR::stmt_t* stmt,
        int collapse_levels) {
    std::vector<ASR::DoLoop_t*> loops;
    for (int i = 0; i < collapse_levels; i++) {
        if (!ASR::is_a<ASR::DoLoop_t>(*stmt)) {
            throw LCompilersException("Expected nested DoLoop for collapse level " + std::to_string(i + 1));
        }
        ASR::DoLoop_t* do_loop = ASR::down_cast<ASR::DoLoop_t>(stmt);
        loops.push_back(do_loop);
        if (i < collapse_levels - 1) {
            if (do_loop->n_body == 0) {
                throw LCompilersException("Expected nested DoLoop for collapse level " + std::to_string(i + 2));
            }
            stmt = do_loop->m_body[0];
        }
    }
    loops.resize(ASRUtils::rectangular_loop_nest_depth(loops));
    return loops;
}

class OMPPresentHoister : public ASR::BaseExprReplacer<OMPPresentHoister> {
public:
    Allocator &al;
    SymbolTable *host_scope;
    std::vector<ASR::stmt_t*> &before_region;
    std::map<ASR::symbol_t*, ASR::symbol_t*> hoisted;
    std::set<std::string> hoisted_flag_names;

    OMPPresentHoister(Allocator &al_, SymbolTable *host_scope_,
            std::vector<ASR::stmt_t*> &before_region_)
        : al(al_), host_scope(host_scope_), before_region(before_region_) {}

    void replace_IntrinsicElementalFunction(
            ASR::IntrinsicElementalFunction_t *x) {
        ASR::BaseExprReplacer<OMPPresentHoister>::
            replace_IntrinsicElementalFunction(x);
        if (x->m_intrinsic_id != static_cast<int64_t>(
                ASRUtils::IntrinsicElementalFunctions::Present)
                || x->n_args != 1 || !ASR::is_a<ASR::Var_t>(*x->m_args[0])) {
            return;
        }
        ASR::symbol_t *dummy = ASR::down_cast<ASR::Var_t>(x->m_args[0])->m_v;
        if (host_scope->resolve_symbol(ASRUtils::symbol_name(dummy)) != dummy) {
            return;
        }
        auto it = hoisted.find(dummy);
        if (it == hoisted.end()) {
            const Location &loc = x->base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);
            std::string flag_name = host_scope->get_unique_name(
                std::string("__lcompilers_omp_present_") + ASRUtils::symbol_name(dummy));
            ASR::expr_t *flag_expr = b.Variable(host_scope, flag_name,
                ASRUtils::duplicate_type(al, x->m_type),
                ASR::intentType::Local);
            ASR::symbol_t *flag = ASR::down_cast<ASR::Var_t>(flag_expr)->m_v;
            ASRUtils::ExprStmtDuplicator dup(al);
            before_region.push_back(ASRUtils::STMT(
                ASR::make_Assignment_t(al, loc,
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, flag)),
                    dup.duplicate_expr(ASRUtils::EXPR((ASR::asr_t*)x)),
                    nullptr, false, false, false, false)));
            it = hoisted.emplace(dummy, flag).first;
            hoisted_flag_names.insert(flag_name);
        }
        *current_expr = ASRUtils::EXPR(ASR::make_Var_t(al,
            x->base.base.loc, it->second));
    }
};

class OMPPresentHoisterVisitor : public ASR::CallReplacerOnExpressionsVisitor<OMPPresentHoisterVisitor> {
public:
    OMPPresentHoister replacer;

    OMPPresentHoisterVisitor(Allocator &al, SymbolTable *host_scope,
            std::vector<ASR::stmt_t*> &before_region)
        : replacer(al, host_scope, before_region) {}

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.replace_expr(*current_expr);
    }

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_m);
        if (s == nullptr || !ASR::is_a<ASR::Block_t>(*s)) return;
        ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(s);
        for (size_t i = 0; i < block->n_body; i++) {
            visit_stmt(*block->m_body[i]);
        }
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_m);
        if (s == nullptr || !ASR::is_a<ASR::AssociateBlock_t>(*s)) return;
        ASR::AssociateBlock_t *block = ASR::down_cast<ASR::AssociateBlock_t>(s);
        for (size_t i = 0; i < block->n_body; i++) {
            visit_stmt(*block->m_body[i]);
        }
    }
};

class InvolvedSymbolsCollector:
    public ASRUtils::BlockBodyWalkVisitor<InvolvedSymbolsCollector>
{
    private:
        Allocator &al;
        std::set<SymbolTable*> block_scopes;
        // Outermost OMPRegion being analyzed; its own OMPIf condition and
        // num_threads expression are evaluated in the enclosing scope before
        // launching the parallel region and must not be captured into
        // thread_data.
        const ASR::OMPRegion_t *root_region = nullptr;

        bool is_block_local(ASR::symbol_t* sym) {
            return block_scopes.count(ASRUtils::symbol_parent_symtab(sym)) != 0;
        }

        void record_mutated_descriptor_var(ASR::expr_t* expr) {
            if (expr != nullptr && ASR::is_a<ASR::Var_t>(*expr)) {
                ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(expr)->m_v;
                if (!is_block_local(sym)) {
                    mutated_descriptor_arrays.insert(ASRUtils::symbol_name(sym));
                }
            }
        }

    public:
        std::map<std::string, std::pair<ASR::ttype_t*, ASR::expr_t*>> &symbols;
        std::map<std::string, ASR::omp_clauseType> variable_accessibility;
        // Arrays that may be non-contiguous; the region receives their descriptor
        std::set<std::string> descriptor_arrays;
        // Arrays whose descriptor is mutated (allocated/deallocated/associated) inside the region
        std::set<std::string> mutated_descriptor_arrays;
        // Shared arrays accessed directly through tdata%<name> so descriptor mutations
        // (e.g. allocate inside single) are visible to all threads and after the region
        std::set<std::string> shared_descriptor_arrays;
        // Assumed-size arrays; the region keeps them as UnboundedPointerArray
        // with explicit bounds for dims 0..n_dims-2 and only lbound for dim n_dims-1
        std::set<std::string> assumed_size_arrays;
        // Explicit-shape arrays for which c_f_pointer's default bounds suffice.
        std::set<std::string> unit_lower_bounds;
        std::map<std::string, std::vector<ASR::expr_t*>> assumed_size_lbounds;
        std::map<std::string, std::vector<ASR::expr_t*>> assumed_size_sizes;
        // Arrays that may be non-contiguous but are passed by address and bounds
        std::set<std::string> contiguity_checked_arrays;
        // Arrays listed in a private, firstprivate, or reduction clause, with that clause
        std::map<std::string, ASR::omp_clauseType> private_arrays;
        std::map<std::string, ASR::ttype_t*> fixed_private_arrays;
        // Original shared array pointers inside the outlined procedure for array reductions
        std::map<std::string, ASR::expr_t*> reduction_original_arrays;
        // Scalar descriptor strings passed through a deferred-length pointer
        // member of the data struct so that both data pointer and length are kept
        std::set<std::string> descriptor_strings;
        // Scalar descriptor strings listed in a private or firstprivate clause
        std::map<std::string, ASR::omp_clauseType> private_strings;
        // Derived-type variables that the region receives by address and refers
        // to (shared), or copies (private or firstprivate clause), see
        // create_thread_data_module_omp
        std::set<std::string> struct_references;
        std::set<std::string> struct_copies;
        bool passes_struct_address(const std::string& name) {
            return struct_references.count(name) || struct_copies.count(name);
        }
        // Variables listed in a private or firstprivate clause
        std::set<std::string> private_clause_vars;
        // Shared allocatable variables passed via Reference_t + BindReference
        // and bound as HostAssociated in the outlined body, preserving their
        // Allocatable type and propagating allocations/deallocations back.
        std::set<std::string> reference_allocatables;
        // Variables explicitly listed in a private clause (not firstprivate/intent(in))
        std::set<std::string> explicit_private_vars;
        // True when the outlined region may execute after the enclosing scope
        // continues (e.g. an OpenMP task), so firstprivate data cannot alias
        // outer mutable storage. Set by create_thread_data_module_omp.
        bool deferred_execution = false;
        // Optional dummy variables captured by the region
        std::set<std::string> optional_vars;
        // Optional dummy variables passed as genuine Optional dummy arguments
        // to the outlined body (preserving presence for allocatable/pointer
        // optional forwarding), paired with their logical presence member names
        // in thread_data.
        std::set<std::string> optional_dummy_args;
        std::map<std::string, std::string> optional_present_members;
        // Named constants used in the region. They are not data passed to
        // the region; its procedure declares them with their values.
        std::map<std::string, ASR::symbol_t*> named_constants;
        // Threadprivate module variables used in the region. They are not
        // data passed to the region: its procedure refers to them directly,
        // so that every thread accesses its own copy.
        std::map<std::string, ASR::symbol_t*> threadprivate_vars;
        InvolvedSymbolsCollector(Allocator& al_, std::map<std::string, std::pair<ASR::ttype_t*, ASR::expr_t*>> &symbols) :
            al(al_), symbols(symbols) {}

        void visit_OMPRegion(const ASR::OMPRegion_t &x) {
            if (root_region == nullptr) {
                root_region = &x;
            }
            if (&x == root_region) {
                for (size_t i = 0; i < x.n_clauses; i++) {
                    if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPIf) continue;
                    if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPNumThreads) continue;
                    visit_omp_clause(*x.m_clauses[i]);
                }
                for (size_t i = 0; i < x.n_body; i++) {
                    visit_stmt(*x.m_body[i]);
                }
            } else {
                ASRUtils::BlockBodyWalkVisitor<InvolvedSymbolsCollector>::visit_OMPRegion(x);
            }
        }

        void visit_BlockCall(const ASR::BlockCall_t &x) {
            ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(x.m_m);
            block_scopes.insert(block->m_symtab);
            ASRUtils::BlockBodyWalkVisitor<InvolvedSymbolsCollector>::visit_BlockCall(x);
            block_scopes.erase(block->m_symtab);
        }

        void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
            ASR::AssociateBlock_t* block = ASR::down_cast<ASR::AssociateBlock_t>(x.m_m);
            block_scopes.insert(block->m_symtab);
            ASRUtils::BlockBodyWalkVisitor<InvolvedSymbolsCollector>::visit_AssociateBlockCall(x);
            block_scopes.erase(block->m_symtab);
        }

        // Records `sym` if it is a named constant, see `named_constants`.
        bool add_named_constant(ASR::symbol_t* sym) {
            ASR::symbol_t* target = ASRUtils::symbol_get_past_external(sym);
            if (!ASR::is_a<ASR::Variable_t>(*target)) {
                return false;
            }
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(target);
            if (v->m_storage != ASR::storage_typeType::Parameter || v->m_value == nullptr) {
                return false;
            }
            named_constants[ASRUtils::symbol_name(sym)] = sym;
            return true;
        }

        // Records `sym` if it is a threadprivate module variable, or a
        // variable of a threadprivate common block of a module, see
        // `threadprivate_vars`. A threadprivate variable of the translation
        // unit (see make_threadprivate_variables_global) is visible in the
        // region's procedure as it is, so it is not recorded, but it is not
        // data passed to the region either.
        bool add_threadprivate_var(ASR::symbol_t* sym) {
            ASR::symbol_t* target = ASRUtils::symbol_get_past_external(sym);
            if (!ASR::is_a<ASR::Variable_t>(*target)) {
                return false;
            }
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(target);
            bool threadprivate = v->m_common_block != nullptr
                ? ASR::down_cast<ASR::CommonBlock_t>(v->m_common_block)->m_storage
                    == ASR::storage_typeType::Threadprivate
                : v->m_storage == ASR::storage_typeType::Threadprivate;
            if (!threadprivate) {
                return false;
            }
            if (ASRUtils::is_tu_scope(ASRUtils::symbol_parent_symtab(target))) {
                return true;
            }
            ASR::symbol_t* owner = ASRUtils::get_asr_owner(target);
            if (owner == nullptr || !ASR::is_a<ASR::Module_t>(*owner)) {
                return false;
            }
            threadprivate_vars[ASRUtils::symbol_name(sym)] = sym;
            return true;
        }

        void visit_Allocate(const ASR::Allocate_t &x) {
            for (size_t i = 0; i < x.n_args; i++) {
                record_mutated_descriptor_var(x.m_args[i].m_a);
            }
            ASRUtils::BlockBodyWalkVisitor<InvolvedSymbolsCollector>::visit_Allocate(x);
        }

        void visit_ExplicitDeallocate(const ASR::ExplicitDeallocate_t &x) {
            for (size_t i = 0; i < x.n_vars; i++) {
                record_mutated_descriptor_var(x.m_vars[i]);
            }
            ASRUtils::BlockBodyWalkVisitor<InvolvedSymbolsCollector>::visit_ExplicitDeallocate(x);
        }

        void visit_Associate(const ASR::Associate_t &x) {
            record_mutated_descriptor_var(x.m_target);
            ASRUtils::BlockBodyWalkVisitor<InvolvedSymbolsCollector>::visit_Associate(x);
        }

        void visit_Var(const ASR::Var_t &x) {
            if (is_block_local(x.m_v)) {
                return;
            }
            std::string key = ASRUtils::symbol_name(x.m_v);
            if(symbols.find(key) != symbols.end()) {
                return; // Already added
            }
            if (!ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(x.m_v))) {
                // A procedure is not data: it is declared where the region
                // is moved to (see import_procedure_declaration).
                return;
            }
            if (add_named_constant(x.m_v) || add_threadprivate_var(x.m_v)) {
                return;
            }
            ASR::ttype_t* type = ASRUtils::symbol_type(x.m_v);
            if (ASR::is_a<ASR::FunctionType_t>(*type)) {
                // A procedure that is not a pointer, e.g. a dummy procedure
                // with an explicit interface, is a procedure value, not the
                // address of one: it enters the region as a procedure
                // pointer associated with it.
                type = ASRUtils::TYPE(ASR::make_Pointer_t(al, x.base.base.loc, type));
            }
            symbols[key].first = type;
            symbols[key].second = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, x.m_v));
            // A procedure variable is passed to the region by value.
            variable_accessibility[key] =
                ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_pointer(
                    ASRUtils::symbol_type(x.m_v)))
                ? ASR::omp_clauseType::OMPPrivate : ASR::omp_clauseType::OMPShared;
            return;
        }

        // A call through a procedure variable involves the variable. A call
        // through a procedure pointer component (`x.m_dt` set, e.g. `h%g`)
        // involves only the objects `x.m_dt` refers to (`h`), which the walk
        // visits; the component is not a variable of the region.
        template <typename T>
        void visit_procedure_variable_call(const T &x) {
            ASR::symbol_t* target = ASRUtils::symbol_get_past_external(x.m_name);
            if (ASR::is_a<ASR::Variable_t>(*target)) {
                if (x.m_dt != nullptr) {
                    return;
                }
                visit_Var(*ASR::down_cast<ASR::Var_t>(ASRUtils::EXPR(
                    ASR::make_Var_t(al, x.base.base.loc, x.m_name))));
            } else if (ASR::is_a<ASR::Function_t>(*target)) {
                ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(target);
                size_t n = std::min(x.n_args, fn->n_args);
                for (size_t i = 0; i < n; i++) {
                    if (x.m_args[i].m_value == nullptr || !ASR::is_a<ASR::Var_t>(*fn->m_args[i])) {
                        continue;
                    }
                    ASR::symbol_t* formal_sym = ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(fn->m_args[i])->m_v);
                    if (ASR::is_a<ASR::Variable_t>(*formal_sym)) {
                        ASR::Variable_t* fv = ASR::down_cast<ASR::Variable_t>(formal_sym);
                        if (ASRUtils::is_array(fv->m_type)
                                && (ASRUtils::is_allocatable(fv->m_type) || ASRUtils::is_pointer(fv->m_type))
                                && fv->m_intent != ASR::intentType::In) {
                            record_mutated_descriptor_var(x.m_args[i].m_value);
                        }
                    }
                }
            }
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
            visit_procedure_variable_call(x);
            ASR::BaseWalkVisitor<InvolvedSymbolsCollector>::visit_SubroutineCall(x);
        }

        void visit_FunctionCall(const ASR::FunctionCall_t &x) {
            visit_procedure_variable_call(x);
            ASR::BaseWalkVisitor<InvolvedSymbolsCollector>::visit_FunctionCall(x);
        }

        void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t &x) {
            if (x.m_var && ASR::is_a<ASR::Var_t>(*x.m_var) &&
                    !is_block_local(ASR::down_cast<ASR::Var_t>(x.m_var)->m_v) &&
                    !add_threadprivate_var(ASR::down_cast<ASR::Var_t>(x.m_var)->m_v)) {
                ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(x.m_var);
                std::string key = ASRUtils::symbol_name(var->m_v);
                variable_accessibility[key] = ASR::omp_clauseType::OMPPrivate;
                symbols[key].first = ASRUtils::symbol_type(var->m_v);
                symbols[key].second = &var->base;
            }
            if (x.m_start) {
                visit_expr(*x.m_start);
            }
            if (x.m_end) {
                visit_expr(*x.m_end);
            }
            if (x.m_increment) {
                visit_expr(*x.m_increment);
            }
            for (size_t i = 0; i < x.n_values; i++) {
                if (x.m_values[i]) {
                    visit_expr(*x.m_values[i]);
                }
            }
            if (x.m_value) {
                visit_expr(*x.m_value);
            }
        }

        void visit_do_loop_head(const ASR::do_loop_head_t &x) {
            ASR::Var_t* var;
            if (ASR::is_a<ASR::Var_t>(*x.m_v) &&
                    !is_block_local(ASR::down_cast<ASR::Var_t>(x.m_v)->m_v) &&
                    !add_threadprivate_var(ASR::down_cast<ASR::Var_t>(x.m_v)->m_v)) {
                var = ASR::down_cast<ASR::Var_t>(x.m_v);
                std::string key = ASRUtils::symbol_name(var->m_v);
                if(symbols.find(key) != symbols.end()) {
                    // Make the bool false in that pair
                    auto it = symbols.find(key);
                    if (it != symbols.end()) {
                        ASR::ttype_t* type_val = it->second.first;
                        symbols.erase(it);
                        symbols[key].first = type_val;
                    }
                }
                variable_accessibility[key] = ASR::omp_clauseType::OMPPrivate;
                symbols[key].first = ASRUtils::symbol_type(var->m_v);
                symbols[key].second = &var->base;
            }
            // Walk start, end, and step even when they are not Vars (`n-1`,
            // `2*n`). Loop bound variables keep their normal sharing attribute
            // so a shared scalar written inside the parallel region (e.g. in
            // !$omp single) is read through its shared pointer.
            if (x.m_start) {
                visit_expr(*x.m_start);
            }
            if (x.m_end) {
                visit_expr(*x.m_end);
            }
            if (x.m_increment) {
                visit_expr(*x.m_increment);
            }
            return;
        }

        void visit_OMPSchedule(const ASR::OMPSchedule_t &x) {
            if (x.m_chunk_size) {
                visit_expr(*x.m_chunk_size);
            }
        }
};
std::map<SymbolTable*, InvolvedSymbolsCollector*> involved_symbols_collector_map;

// Makes the references to the named constants that are keys of `renamed`
// refer to their values in `renamed` instead.
class ReplaceNamedConstants: public ASR::BaseExprReplacer<ReplaceNamedConstants> {
private:
    Allocator &al;
    const std::map<ASR::symbol_t*, ASR::symbol_t*> &renamed;

public:
    ReplaceNamedConstants(Allocator &al_,
            const std::map<ASR::symbol_t*, ASR::symbol_t*> &renamed_) :
        al(al_), renamed(renamed_) {}

    void replace_Var(ASR::Var_t *x) {
        auto it = renamed.find(x->m_v);
        if (it != renamed.end()) {
            *current_expr = ASRUtils::EXPR(ASR::make_Var_t(al, x->base.base.loc, it->second));
        }
    }
};

class ReplaceNamedConstantsVisitor:
    public ASR::CallReplacerOnExpressionsVisitor<ReplaceNamedConstantsVisitor> {

private:
    ReplaceNamedConstants replacer;

public:
    ReplaceNamedConstantsVisitor(Allocator &al,
            const std::map<ASR::symbol_t*, ASR::symbol_t*> &renamed) :
        replacer(al, renamed) {}

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.replace_expr(*current_expr);
    }
};

// Replaces all the symbols used inside the region with the same symbols
// passed as argument to the function
class ReplaceSymbols: public ASR::BaseExprReplacer<ReplaceSymbols> {
private:
    SymbolTable &fn_scope;

public:
    ReplaceSymbols(SymbolTable &fn_scope) : fn_scope(fn_scope) {}

    void replace_Var(ASR::Var_t *x) {
        x->m_v = fn_scope.get_symbol(ASRUtils::symbol_name(x->m_v));
    }

    void replace_FunctionCall(ASR::FunctionCall_t* x) {
        x->m_name = fn_scope.get_symbol(ASRUtils::symbol_name(x->m_name));
        if (x->m_original_name) x->m_original_name = fn_scope.get_symbol(ASRUtils::symbol_name(x->m_original_name));
    }
};

// Expression visitor to call the replacer
class ReplaceSymbolsVisitor:
    public ASR::CallReplacerOnExpressionsVisitor<ReplaceSymbolsVisitor> {

private:
    ReplaceSymbols replacer;

public:
    ReplaceSymbolsVisitor(SymbolTable &fn_scope): replacer(fn_scope) { }

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.replace_expr(*current_expr);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        replacer.replace_expr(&const_cast<ASR::FunctionCall_t*>(&x)->base);
    }
};

class ReplaceStatements: public ASR::BaseStmtReplacer<ReplaceStatements> {
private:
    SymbolTable &scope;

public:
    ReplaceStatements(SymbolTable &scope) : scope(scope) {}

    void replace_SubroutineCall(ASR::SubroutineCall_t* x) {
        x->m_name = scope.get_symbol(ASRUtils::symbol_name(x->m_name));
        if (x->m_original_name) x->m_original_name = scope.get_symbol(ASRUtils::symbol_name(x->m_original_name));
    }

};

class ReplaceStatementsVisitor: public ASR::CallReplacerOnExpressionsVisitor<ReplaceStatements> {
private:
    ReplaceStatements replacer;

public:
    ReplaceStatementsVisitor(SymbolTable &scope) : replacer(scope) {}

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        replacer.replace_stmt(&const_cast<ASR::SubroutineCall_t*>(&x)->base);
    }

};

// Loads the module `module_name` into the translation unit that holds `scope`.
static ASR::symbol_t* load_openmp_module(Allocator &al, PassOptions &pass_options,
        SymbolTable* scope, const Location& loc, const std::string &module_name) {
    while (scope->parent != nullptr) {
        scope = scope->parent;
    }
    LCompilers::LocationManager lm;
    lm.file_ends.push_back(0);
    LCompilers::LocationManager::FileLocations file;
    file.out_start.push_back(0); file.in_start.push_back(0); file.in_newlines.push_back(0);
    file.in_filename = "test"; file.current_line = 1; file.preprocessor = false; file.out_start0.push_back(0);
    file.in_start0.push_back(0); file.in_size0.push_back(0); file.interval_type0.push_back(0);
    file.in_newlines0.push_back(0);
    lm.files.push_back(file);
    std::set<std::string> empty_set;
    bool is_intrinsic = (module_name == "iso_c_binding");
    bool prefer_runtime_dir = (module_name == "omp_lib");
    ASR::symbol_t* module_sym = (ASR::symbol_t*)(ASRUtils::load_module(al, scope,
        module_name, loc, is_intrinsic, empty_set, pass_options, true,
        [&](const std::string &/*msg*/, const Location &/*loc*/) { }, lm,
        false, false, prefer_runtime_dir
        ));
    LCOMPILERS_ASSERT(module_sym != nullptr && ASR::is_a<ASR::Module_t>(*module_sym));
    return module_sym;
}

// Imports a single runtime procedure from `omp_lib` into `scope` under a
// compiler-reserved local name so lowered OpenMP constructs never collide with
// user-declared EXTERNAL OpenMP routines or local symbols.
static ASR::symbol_t* import_omp_runtime_symbol(Allocator &al,
        PassOptions &pass_options, SymbolTable* scope, const Location &loc,
        const std::string &name) {
    ASR::Module_t* omp_mod = ASR::down_cast<ASR::Module_t>(
        load_openmp_module(al, pass_options, scope, loc, "omp_lib"));
    ASR::symbol_t* target = omp_mod->m_symtab->get_symbol(name);
    LCOMPILERS_ASSERT(target != nullptr);
    std::string local_name = "__lcompilers_omp_" + name;
    if (ASR::symbol_t* existing = scope->get_symbol(local_name)) {
        if (ASRUtils::symbol_get_past_external(existing) == target) {
            return existing;
        }
        local_name = scope->get_unique_name(local_name, false);
    }
    ASR::symbol_t* ext = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
        al, target->base.loc,
        scope,
        s2c(al, local_name),
        target,
        omp_mod->m_name,
        nullptr, 0,
        ASRUtils::symbol_name(target),
        ASR::accessType::Public));
    scope->add_symbol(local_name, ext);
    return ext;
}

class ParallelRegionVisitor :
    public ASR::ASRPassBaseWalkVisitor<ParallelRegionVisitor>
{
    private:
        Allocator& al;
        bool remove_original_statement;
        Vec<ASR::stmt_t*> pass_result;
        PassOptions pass_options;
        int current_stmt_index = -1;
        int nesting_lvl = 0;
        // How many outlined OpenMP functions (parallel/task/teams) enclose the
        // statements being lowered; only outlined scopes need symbol rewriting.
        int outline_depth = 0;
        // How many teams regions enclose the statements being lowered
        int teams_depth = 0;
        struct OutlineScope {
            int &depth;
            explicit OutlineScope(int &d) : depth(d) { ++depth; }
            ~OutlineScope() { --depth; }
        };
        ASR::stmt_t** current_m_body = nullptr;
        size_t current_n_body = 0;
        std::vector<ASR::stmt_t*> nested_lowered_body={};
        std::vector<std::string> reduction_variables;
        std::map<int,std::vector<ASR::omp_clause_t*>> clauses_heirarchial;
        ASR::expr_t* tdata_expr_copy = nullptr;
        ASR::symbol_t* thread_data_sym_copy = nullptr;
        OpenMPOutlineState program_procedure_copies;
        ProcedureCallIndex procedure_calls;
        // BindReference statements for thread_data frames declared in each scope,
        // prepended to the start of that scope's body so every frame member is
        // bound before any branch, loop, or use of the frame.
        std::map<SymbolTable*, std::vector<ASR::stmt_t*>> scope_frame_bindings;

        void prepend_frame_bindings(SymbolTable* scope, ASR::stmt_t**& m_body, size_t& n_body) {
            auto it = scope_frame_bindings.find(scope);
            if (it == scope_frame_bindings.end() || it->second.empty()) {
                return;
            }
            Vec<ASR::stmt_t*> new_body;
            new_body.reserve(al, it->second.size() + n_body);
            for (ASR::stmt_t* stmt : it->second) {
                new_body.push_back(al, stmt);
            }
            for (size_t i = 0; i < n_body; i++) {
                new_body.push_back(al, m_body[i]);
            }
            m_body = new_body.p;
            n_body = new_body.size();
            scope_frame_bindings.erase(it);
        }

        void prepend_frame_bindings(SymbolTable* scope, Vec<ASR::stmt_t*>& fn_body) {
            auto it = scope_frame_bindings.find(scope);
            if (it == scope_frame_bindings.end() || it->second.empty()) {
                return;
            }
            Vec<ASR::stmt_t*> new_body;
            new_body.reserve(al, it->second.size() + fn_body.size());
            for (ASR::stmt_t* stmt : it->second) {
                new_body.push_back(al, stmt);
            }
            for (size_t i = 0; i < fn_body.size(); i++) {
                new_body.push_back(al, fn_body[i]);
            }
            fn_body = new_body;
            scope_frame_bindings.erase(it);
        }
    public:
        ParallelRegionVisitor(Allocator& al_, PassOptions pass_options_) :
        al(al_), remove_original_statement(false), pass_options(pass_options_),
        program_procedure_copies(*pass_options_.diagnostics) {
            pass_result.n = 0;
        }

        bool failed() const {
            return program_procedure_copies.failed;
        }

        void visit_stmt(const ASR::stmt_t &x) {
            if (failed()) return;
            ASR::BaseVisitor<ParallelRegionVisitor>::visit_stmt(x);
        }

        void visit_symbol(const ASR::symbol_t &x) {
            if (failed()) return;
            ASR::BaseVisitor<ParallelRegionVisitor>::visit_symbol(x);
        }

        // The type declaration, in `current_scope`, of a variable `var`
        // involved in a region: its derived type, or the interface of a
        // procedure variable.
        ASR::symbol_t* involved_type_declaration(ASR::expr_t* var) {
            if (var != nullptr && ASR::is_a<ASR::Var_t>(*var)) {
                ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(var)->m_v);
                if (ASR::is_a<ASR::Variable_t>(*sym)) {
                    ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
                    if (v->m_type_declaration && ASR::is_a<ASR::FunctionType_t>(
                            *ASRUtils::type_get_past_pointer(v->m_type))) {
                        return import_procedure_declaration(al, program_procedure_copies,
                            current_scope,
                            v->m_type_declaration);
                    }
                }
            }
            return ASRUtils::get_struct_sym_from_struct_expr(var);
        }

        // A type declared in the procedure that contains the region is not
        // visible from the outline, which lives in the translation unit, and
        // it cannot be imported from a program. Share one copy in a module
        // so outlined regions and copied internal procedures see the same type.
        ASR::symbol_t* outline_type_declaration(ASR::symbol_t* declaration,
                SymbolTable* scope) {
            return import_struct_declaration(al, program_procedure_copies,
                scope, declaration);
        }

        // `target = value` for a variable passed to a region by value. A
        // pointer is copied by pointer association.
        ASR::stmt_t* copy_value(ASR::expr_t* target, ASR::expr_t* value) {
            ASR::ttype_t* target_type = ASRUtils::expr_type(target);
            if (ASRUtils::is_pointer(target_type)) {
                return ASRUtils::STMT(ASR::make_Associate_t(al, target->base.loc,
                    target, value, ASR::pointer_bounds_formType::NoPointerBounds));
            }
            return ASRUtils::ASRBuilder(al, target->base.loc).Assignment(target, value);
        }

        // A non-array derived-type pointer (type or class) is passed in a
        // CPtr member because the thread data module imports no derived types.
        static bool is_struct_pointer(ASR::ttype_t* type) {
            if (ASRUtils::is_array(type) || !ASRUtils::is_pointer(type)) {
                return false;
            }
            ASR::ttype_t* base = ASRUtils::type_get_past_pointer(type);
            return ASR::is_a<ASR::StructType_t>(*base);
        }

        static bool is_polymorphic_struct_pointer(ASR::ttype_t* type) {
            return is_struct_pointer(type)
                && ASRUtils::is_class_type(ASRUtils::type_get_past_pointer(type));
        }

        // Declares the named constants used in region `x` in `current_scope`,
        // the scope of the region's procedure, with their values, and imports
        // the threadprivate module variables used in `x` there. The scope
        // already has symbols of its own, such as the imported iso_c_binding
        // and omp_lib entities and the `data` argument: a constant or variable
        // whose name is taken by another entity is declared under a new name,
        // to which the references of the region are renamed.
        void declare_named_constants(const Location &loc, const ASR::OMPRegion_t &x,
                InvolvedSymbolsCollector* c) {
            std::map<ASR::symbol_t*, ASR::symbol_t*> renamed;
            for (auto &it : c->named_constants) {
                ASR::symbol_t* sym = it.second;
                std::string name = it.first;
                if (ASR::symbol_t* existing = current_scope->get_symbol(name)) {
                    if (ASRUtils::symbol_get_past_external(existing)
                            == ASRUtils::symbol_get_past_external(sym)) {
                        continue;
                    }
                    name = current_scope->get_unique_name(name, false);
                }
                ASR::symbol_t* decl = nullptr;
                if (ASR::is_a<ASR::ExternalSymbol_t>(*sym)) {
                    ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(sym);
                    decl = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                        current_scope, s2c(al, name), ext->m_external, ext->m_module_name,
                        ext->m_scope_names, ext->n_scope_names, ext->m_original_name,
                        ASR::accessType::Public));
                } else if (ASR::symbol_t* owner = ASRUtils::get_asr_owner(sym);
                        owner != nullptr && ASR::is_a<ASR::Module_t>(*owner)) {
                    ASR::Module_t* mod = ASR::down_cast<ASR::Module_t>(owner);
                    decl = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                        current_scope, s2c(al, name), sym, mod->m_name,
                        nullptr, 0, ASRUtils::symbol_name(sym),
                        ASR::accessType::Public));
                } else {
                    ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
                    ASR::symbol_t* type_decl = nullptr;
                    if (v->m_type_declaration != nullptr) {
                        type_decl = outline_type_declaration(v->m_type_declaration, current_scope);
                        if (failed()) return;
                    }
                    // The value is a constant, unlike the symbolic value, which
                    // can refer to other variables of the enclosing scope.
                    ASRUtils::ExprStmtDuplicator duplicator(al);
                    ASR::expr_t* sym_val = duplicator.duplicate_expr(v->m_value);
                    ASR::expr_t* val = duplicator.duplicate_expr(v->m_value);
                    if (v->m_type_declaration != nullptr ||
                            ASRUtils::is_struct(*ASRUtils::extract_type(v->m_type))) {
                        ReplaceExpression struct_replacer(al, program_procedure_copies);
                        struct_replacer.current_scope = current_scope;
                        struct_replacer.outermost_scope = current_scope;
                        if (sym_val != nullptr) {
                            struct_replacer.current_expr = &sym_val;
                            struct_replacer.replace_expr(sym_val);
                            if (failed()) return;
                        }
                        if (val != nullptr) {
                            struct_replacer.current_expr = &val;
                            struct_replacer.replace_expr(val);
                            if (failed()) return;
                        }
                    }
                    decl = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(al,
                        loc, current_scope, s2c(al, name), nullptr, 0, ASR::intentType::Local,
                        sym_val, val,
                        ASR::storage_typeType::Parameter,
                        ASRUtils::duplicate_type(al, v->m_type), type_decl, v->m_abi,
                        ASR::accessType::Public, ASR::presenceType::Required, false));
                }
                current_scope->add_symbol(name, decl);
                if (name != it.first) {
                    renamed[sym] = decl;
                }
            }
            for (auto &it : c->threadprivate_vars) {
                ASR::symbol_t* decl = import_module_variable(al, current_scope, it.second);
                LCOMPILERS_ASSERT(decl != nullptr);
                if (ASRUtils::symbol_name(decl) != it.first) {
                    renamed[it.second] = decl;
                }
            }
            if (!renamed.empty()) {
                ReplaceNamedConstantsVisitor v(al, renamed);
                for (size_t i = 0; i < x.n_clauses; i++) {
                    if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPIf) continue;
                    if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPNumThreads) continue;
                    v.visit_omp_clause(*x.m_clauses[i]);
                }
                for (size_t i = 0; i < x.n_body; i++) {
                    v.visit_stmt(*x.m_body[i]);
                }
            }
        }

        void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
            if (failed()) return;
            if (nesting_lvl > 0) {
                Vec<ASR::stmt_t*> body;
                body.reserve(al, n_body);
                visit_region_body(m_body, n_body, body);
                if (failed()) return;
                m_body = body.p;
                n_body = body.n;
                return;
            }
            bool remove_original_statement_copy = remove_original_statement;
            ASR::stmt_t **saved_m_body = current_m_body;
            size_t saved_n_body = current_n_body;
            int saved_stmt_index = current_stmt_index;
            Vec<ASR::stmt_t*> body;
            body.reserve(al, n_body);
            current_m_body = m_body;
            current_n_body = n_body;
            for (size_t i=0; i<n_body; i++) {
                pass_result.n = 0;
                current_stmt_index = checked_integer_cast<int>(i);
                pass_result.reserve(al, 1);
                remove_original_statement = false;
                visit_stmt(*m_body[i]);
                if (failed()) {
                    current_m_body = saved_m_body;
                    current_n_body = saved_n_body;
                    current_stmt_index = saved_stmt_index;
                    remove_original_statement = remove_original_statement_copy;
                    return;
                }
                for (size_t j=0; j < pass_result.size(); j++) {
                    body.push_back(al, pass_result[j]);
                }
                if( !remove_original_statement ) {
                    body.push_back(al, m_body[i]);
                }
            }
            m_body = body.p;
            n_body = body.size();
            current_m_body = saved_m_body;
            current_n_body = saved_n_body;
            current_stmt_index = saved_stmt_index;
            pass_result.n = 0;
            remove_original_statement = remove_original_statement_copy;
        }

        void transform_stmts_do_loop(ASR::stmt_t **&m_body, size_t &n_body) {
            if (failed()) return;
            bool remove_original_statement_copy = remove_original_statement;
            Vec<ASR::stmt_t*> body;
            body.reserve(al, n_body);
            current_m_body = m_body;
            current_n_body = n_body;
            for (size_t i=0; i<n_body; i++) {
                pass_result.n = 0;
                current_stmt_index = checked_integer_cast<int>(i);
                pass_result.reserve(al, 1);
                remove_original_statement = false;
                visit_stmt(*m_body[i]);
                if (failed()) return;
                for (size_t j=0; j < pass_result.size(); j++) {
                    body.push_back(al, pass_result[j]);
                }
                if( !remove_original_statement ) {
                    body.push_back(al, m_body[i]);
                }
            }
            m_body = body.p;
            n_body = body.size();
            current_m_body = nullptr;
            current_n_body = 0;
            pass_result.n = 0;
            remove_original_statement = remove_original_statement_copy;
        }

        std::string import_all(const ASR::Module_t* m, bool to_submodule=false) {
            // Import all symbols from the module, e.g.:
            //     use a
            for (auto &item : m->m_symtab->get_scope()) {
                if( current_scope->get_symbol(item.first) != nullptr ) {
                    continue;
                }
                if (ASR::is_a<ASR::Function_t>(*item.second)) {
                    ASR::Function_t *mfn = ASR::down_cast<ASR::Function_t>(item.second);
                    if (mfn->m_access == ASR::accessType::Private) {
                        continue;
                    }
                    ASR::asr_t *fn = ASR::make_ExternalSymbol_t(
                        al, mfn->base.base.loc,
                        /* a_symtab */ current_scope,
                        /* a_name */ mfn->m_name,
                        (ASR::symbol_t*)mfn,
                        m->m_name, nullptr, 0, mfn->m_name,
                        ASR::accessType::Public
                        );
                    std::string sym = to_lower(mfn->m_name);
                    current_scope->add_symbol(sym, ASR::down_cast<ASR::symbol_t>(fn));
                } else if (ASR::is_a<ASR::GenericProcedure_t>(*item.second)) {
                    ASR::GenericProcedure_t *gp = ASR::down_cast<
                        ASR::GenericProcedure_t>(item.second);
                    ASR::asr_t *ep = ASR::make_ExternalSymbol_t(
                        al, gp->base.base.loc,
                        current_scope,
                        /* a_name */ gp->m_name,
                        (ASR::symbol_t*)gp,
                        m->m_name, nullptr, 0, gp->m_name,
                        ASR::accessType::Public
                        );
                    std::string sym = to_lower(gp->m_name);
                    current_scope->add_symbol(sym, ASR::down_cast<ASR::symbol_t>(ep));
                }  else if (ASR::is_a<ASR::CustomOperator_t>(*item.second)) {
                    ASR::CustomOperator_t *gp = ASR::down_cast<
                        ASR::CustomOperator_t>(item.second);
                    ASR::asr_t *ep = ASR::make_ExternalSymbol_t(
                        al, gp->base.base.loc,
                        current_scope,
                        /* a_name */ gp->m_name,
                        (ASR::symbol_t*)gp,
                        m->m_name, nullptr, 0, gp->m_name,
                        ASR::accessType::Public
                        );
                    std::string sym = to_lower(gp->m_name);
                    current_scope->add_symbol(sym, ASR::down_cast<ASR::symbol_t>(ep));
                } else if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                    ASR::Variable_t *mvar = ASR::down_cast<ASR::Variable_t>(item.second);
                    // check if m_access of mvar is public
                    if ( mvar->m_access == ASR::accessType::Public || to_submodule ) {
                        ASR::asr_t *var = ASR::make_ExternalSymbol_t(
                            al, mvar->base.base.loc,
                            /* a_symtab */ current_scope,
                            /* a_name */ mvar->m_name,
                            (ASR::symbol_t*)mvar,
                            m->m_name, nullptr, 0, mvar->m_name,
                            ASR::accessType::Public
                            );
                        std::string sym = to_lower(mvar->m_name);
                        current_scope->add_symbol(sym, ASR::down_cast<ASR::symbol_t>(var));
                    }
                } else if (ASR::is_a<ASR::ExternalSymbol_t>(*item.second)) {
                    // We have to "repack" the ExternalSymbol so that it lives in the
                    // local symbol table
                    ASR::ExternalSymbol_t *es0 = ASR::down_cast<ASR::ExternalSymbol_t>(item.second);
                    std::string sym;
                    sym = to_lower(es0->m_original_name);
                    ASR::asr_t *es = ASR::make_ExternalSymbol_t(
                        al, es0->base.base.loc,
                        /* a_symtab */ current_scope,
                        /* a_name */ s2c(al, sym),
                        es0->m_external,
                        es0->m_module_name, nullptr, 0,
                        es0->m_original_name,
                        ASR::accessType::Public
                        );
                    current_scope->add_or_overwrite_symbol(sym, ASR::down_cast<ASR::symbol_t>(es));
                } else if( ASR::is_a<ASR::Struct_t>(*item.second) ) {
                    ASR::Struct_t *mv = ASR::down_cast<ASR::Struct_t>(item.second);
                    // `mv` is the Variable in a module. Now we construct
                    // an ExternalSymbol that points to it.
                    Str name;
                    name.from_str(al, item.first);
                    char *cname = name.c_str(al);
                    ASR::asr_t *v = ASR::make_ExternalSymbol_t(
                        al, mv->base.base.loc,
                        /* a_symtab */ current_scope,
                        /* a_name */ cname,
                        (ASR::symbol_t*)mv,
                        m->m_name, nullptr, 0, mv->m_name,
                        ASR::accessType::Public
                        );
                    current_scope->add_symbol(item.first, ASR::down_cast<ASR::symbol_t>(v));
                } else if (ASR::is_a<ASR::Requirement_t>(*item.second)) {
                    ASR::Requirement_t *req = ASR::down_cast<ASR::Requirement_t>(item.second);
                    Str name;
                    name.from_str(al, item.first);
                    char *cname = name.c_str(al);
                    ASR::asr_t *v = ASR::make_ExternalSymbol_t(
                        al, req->base.base.loc,
                        current_scope,
                        cname,
                        (ASR::symbol_t*)req,
                        m->m_name, nullptr, 0, req->m_name,
                        ASR::accessType::Public
                    );
                    current_scope->add_symbol(item.first, ASR::down_cast<ASR::symbol_t>(v));
                } else if (ASR::is_a<ASR::Template_t>(*item.second)) {
                    ASR::Template_t *temp = ASR::down_cast<ASR::Template_t>(item.second);
                    Str name;
                    name.from_str(al, item.first);
                    char *cname = name.c_str(al);
                    ASR::asr_t *v = ASR::make_ExternalSymbol_t(
                        al, temp->base.base.loc,
                        current_scope,
                        cname,
                        (ASR::symbol_t*)temp,
                        m->m_name, nullptr, 0, temp->m_name,
                        ASR::accessType::Public
                    );
                    current_scope->add_symbol(item.first, ASR::down_cast<ASR::symbol_t>(v));
                } else {
                    return item.first;
                }
            }
            return "";
        }

        ASR::symbol_t* create_module(const Location& loc, std::string module_name) {
            return load_openmp_module(al, pass_options, current_scope, loc, module_name);
        }

        ASR::symbol_t* import_omp_runtime_symbol(const Location &loc,
                const std::string &name) {
            return LCompilers::import_omp_runtime_symbol(al, pass_options,
                current_scope, loc, name);
        }

        std::vector<ASR::symbol_t*> create_modules_for_lcompilers_function(const Location &loc) {
            std::vector<ASR::symbol_t*> module_symbols;
            ASR::symbol_t* mod_sym = create_module(loc, "iso_c_binding");
            LCOMPILERS_ASSERT(mod_sym != nullptr && ASR::is_a<ASR::Module_t>(*mod_sym));
            module_symbols.push_back(mod_sym);
            mod_sym = create_module(loc, "omp_lib");
            LCOMPILERS_ASSERT(mod_sym != nullptr && ASR::is_a<ASR::Module_t>(*mod_sym));
            module_symbols.push_back(mod_sym);
            return module_symbols;
        }

        ASR::ttype_t* f_type_to_c_type(ASR::ttype_t* /*f_type*/) {
            // populate it when required
            // right now in ASR `integer(c_int) :: n` is represented same as `integer :: n`
            return nullptr;
        }

        ASR::symbol_t* create_interface_lcompilers_function(ASR::Function_t* func) {
            ASRUtils::ASRBuilder b(al, func->base.base.loc);
            SymbolTable* target_scope = enclosing_non_block_scope(current_scope);
            SymbolTable* interface_scope = al.make_new<SymbolTable>(target_scope);
            ASR::expr_t* data_expr = b.Variable(interface_scope, "__lcompilers_omp_data", ASRUtils::TYPE(ASR::make_CPtr_t(al, func->base.base.loc, ASR::cptr_kindType::CPtrUnspecified)), ASR::intentType::Unspecified, nullptr, ASR::abiType::BindC, true);
            Vec<ASR::expr_t*> args; args.reserve(al, 1);
            args.push_back(al, data_expr);
            ASR::symbol_t* interface_function = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Function_t_util(al, func->base.base.loc,
                    interface_scope, func->m_name, func->m_dependencies, func->n_dependencies,
                    args.p, args.n, nullptr, 0, nullptr, ASR::abiType::BindC, ASR::accessType::Public,
                    ASR::deftypeType::Interface, nullptr, false, false, false, false, false, nullptr, 0,
                    false, false, false, nullptr));
            target_scope->add_symbol(ASRUtils::symbol_name(interface_function), interface_function);
            return interface_function;
        }

        /*
            This function is invoked only if array variables are used in OMP DoConcurrent
            It does the following:
            1. As we changed declaration of array variables to pointers, we need to allocate memory for them
               and update the function body accordingly
            2. Update the function signature for array variables
            3. Search for function / subroutine calls to existing function in entire ASR
            4. Recursively call this function for all the function calls found in step 3
        */
        void recursive_function_call_resolver(SymbolTable* current_scope, std::vector<std::string> array_variables,
                std::map<int, std::map<std::string, std::vector<ASR::symbol_t*>>> scoped_array_variable_map,
                std::unordered_map<unsigned int, std::unordered_set<std::string>>& visited_scope_vars,
                bool first_call=false, std::string func_name = "") {
            if (array_variables.empty()) {
                return;
            }
            ASR::asr_t* asr_owner = current_scope->asr_owner;
            if (ASR::is_a<ASR::symbol_t>(*asr_owner)) {
                ASR::symbol_t* sym = ASR::down_cast<ASR::symbol_t>(asr_owner);
                if (ASR::is_a<ASR::Function_t>(*sym)) {
                    auto &visited_vars = visited_scope_vars[current_scope->counter];
                    std::vector<std::string> new_array_variables;
                    for (const auto &var_name : array_variables) {
                        if (visited_vars.insert(var_name).second) {
                            new_array_variables.push_back(var_name);
                        }
                    }
                    ASRUtils::ASRBuilder b(al, sym->base.loc);
                    ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(sym);
                    bool is_interface = ASR::down_cast<ASR::FunctionType_t>(func->m_function_signature)->m_deftype == ASR::deftypeType::Interface;
                    if (!first_call && !new_array_variables.empty()) {
                        Vec<ASR::stmt_t*> new_body; new_body.reserve(al, func->n_body);
                        for (size_t i = 0; i < new_array_variables.size(); i++) {
                            ASR::symbol_t* sym = current_scope->resolve_symbol(new_array_variables[i]);
                            if (sym == nullptr) {
                                continue;
                            }
                            ASR::ttype_t* sym_type = ASRUtils::symbol_type(sym);
                            // look at comment in Program_t case
                            if (ASR::is_a<ASR::Array_t>(*sym_type)) {
                                ASR::symbol_t* local_sym = current_scope->get_symbol(new_array_variables[i]);
                                if (local_sym == nullptr || ASR::is_a<ASR::ExternalSymbol_t>(*local_sym)) {
                                    continue;
                                }
                                ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(sym_type);
                                bool dimension_empty = ASRUtils::is_dimension_empty(*array_type->m_dims);
                                bool is_arg = check_is_argument(current_scope, ASRUtils::symbol_name(sym));
                                Vec<ASR::dimension_t> dims; dims.reserve(al, array_type->n_dims);
                                ASR::dimension_t empty_dim; empty_dim.loc = array_type->base.base.loc;
                                empty_dim.m_start = nullptr; empty_dim.m_length = nullptr;
                                for (size_t i = 0; i < array_type->n_dims; i++) {
                                    dims.push_back(al, empty_dim);
                                }
                                ASR::expr_t* array_expr = b.VariableOverwrite(current_scope, ASRUtils::symbol_name(sym),
                                        ASRUtils::TYPE(ASR::make_Pointer_t(al, array_type->base.base.loc,
                                                ASRUtils::TYPE(ASR::make_Array_t(al, array_type->base.base.loc,
                                                array_type->m_type, dims.p, dims.n, ASR::array_physical_typeType::DescriptorArray, ASR::memory_spaceType::Global)))),
                                            is_arg ? ASR::intentType::InOut : ASR::intentType::Local);
                                LCOMPILERS_ASSERT(array_expr != nullptr);
                                pass_pointer_arrays.insert(ASR::down_cast<ASR::Var_t>(array_expr)->m_v);
                                /*
                                    We allocate memory for array variables only if we have information about their sizes.
                                    We skip allocation for dummy arguments as the caller provides the memory.
                                */
                                if (!is_interface && !dimension_empty && !is_arg) new_body.push_back(al, b.Allocate(array_expr, array_type->m_dims, array_type->n_dims));
                            }
                        }
                        for (size_t i = 0; i < func->n_body; i++) {
                            new_body.push_back(al, func->m_body[i]);
                        }
                        func->m_body = new_body.p;
                        func->n_body = new_body.n;
                    }
                    // update function body (also rematches call sites to newly-updated callees on re-visits)
                    ArrayVisitor v(al, func->m_symtab, array_variables);
                    for (size_t i=0; i<func->n_body; i++) {
                        v.visit_stmt(*func->m_body[i]);
                    }
                    if (new_array_variables.empty()) {
                        return;
                    }

                    // update function signature for arrays
                    std::map<std::string, int> array_arg_mapping;
                    for (size_t i = 0; i < func->n_args; i++) {
                        std::string arg_name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(func->m_args[i])->m_v);
                        if (std::find(new_array_variables.begin(), new_array_variables.end(), arg_name) != new_array_variables.end()) {
                            array_arg_mapping[arg_name] = checked_integer_cast<int>(i);
                            func->m_args[i] = b.Var(func->m_symtab->resolve_symbol(arg_name));
                        }
                    }
                    ASR::FunctionType_t* func_type = ASR::down_cast<ASR::FunctionType_t>(func->m_function_signature);
                    for (auto it: array_arg_mapping) {
                        func_type->m_arg_types[it.second] = ASRUtils::symbol_type(func->m_symtab->resolve_symbol(it.first));
                    }
                    // types of the remaining variables, e.g. `y(size(ap)-1)`, can refer to the replaced arrays
                    for (auto &item: func->m_symtab->get_scope()) {
                        if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                            v.visit_symbol(*item.second);
                        }
                    }
                    v.visit_ttype(*func->m_function_signature);

                    // only dummy arguments have a counterpart at the call sites
                    std::vector<int> array_variables_indices;
                    std::vector<std::string> array_arguments;
                    for (auto it: new_array_variables) {
                        if (array_arg_mapping.find(it) != array_arg_mapping.end()) {
                            array_variables_indices.push_back(array_arg_mapping[it]);
                            array_arguments.push_back(it);
                        }
                    }

                    // callers are affected only through dummy arguments
                    if (array_arguments.empty() || is_interface) {
                        return;
                    }

                    // search for function / subroutine calls to existing function
                    std::vector<SymbolTable*> scopes;
                    scoped_array_variable_map.clear();
                    FunctionSubroutineCallVisitor fsv(func->m_name, scopes, array_variables_indices, array_arguments, scoped_array_variable_map);

                    // get global scope
                    SymbolTable* global_scope = current_scope;
                    while (global_scope->parent != nullptr) {
                        global_scope = global_scope->parent;
                    }
                    procedure_calls.visit_possible_callers(
                        *ASR::down_cast2<ASR::TranslationUnit_t>(global_scope->asr_owner),
                        func->m_name, fsv);

                    std::vector<SymbolTable*> unique_scopes;
                    for(auto it: scopes) {
                        if (std::find(unique_scopes.begin(), unique_scopes.end(), it) == unique_scopes.end()) {
                            unique_scopes.push_back(it);
                        }
                    }
                    for (auto it: unique_scopes ) {
                        std::vector<std::string> caller_array_variables;
                        for (auto it2: scoped_array_variable_map[it->counter]) {
                            for (auto it3: it2.second) {
                                caller_array_variables.push_back(ASRUtils::symbol_name(it3));
                            }
                        }
                        recursive_function_call_resolver(it, caller_array_variables, scoped_array_variable_map, visited_scope_vars, false, func->m_name);
                    }
                    scopes.clear();
                } else if (ASR::is_a<ASR::Program_t>(*sym)) {
                    ASRUtils::ASRBuilder b(al, sym->base.loc);
                    ASR::Program_t* prog = ASR::down_cast<ASR::Program_t>(sym);
                    if (!first_call) {
                        Vec<ASR::stmt_t*> new_body; new_body.reserve(al, prog->n_body);
                        for (size_t i = 0; i < array_variables.size(); i++) {
                            ASR::symbol_t* sym = current_scope->resolve_symbol(array_variables[i]);
                            if (sym == nullptr) {
                                continue;
                            }
                            ASR::ttype_t* sym_type = ASRUtils::symbol_type(sym);
                            /*
                                For pointer and allocatable arrays, we already have the symbol with the correct type
                                and we don't need to allocate memory for them as they are already allocated.

                                So special handling is required only for non-pointer and non-allocatable arrays.
                            */
                            if (ASR::is_a<ASR::Array_t>(*sym_type)) {
                                ASR::symbol_t* local_sym = current_scope->get_symbol(array_variables[i]);
                                if (local_sym == nullptr || ASR::is_a<ASR::ExternalSymbol_t>(*local_sym)) {
                                    continue;
                                }
                                ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(sym_type);
                                /*
                                    More precisely dimension cannot be empty for arrays in program, so
                                    it is just a check to see if we have information about the size of the array.
                                */
                                if (!ASRUtils::is_dimension_empty(*array_type->m_dims)) {
                                    Vec<ASR::dimension_t> dims; dims.reserve(al, array_type->n_dims);
                                    ASR::dimension_t empty_dim; empty_dim.loc = array_type->base.base.loc;
                                    empty_dim.m_start = nullptr; empty_dim.m_length = nullptr;
                                    for (size_t i = 0; i < array_type->n_dims; i++) {
                                        dims.push_back(al, empty_dim);
                                    }
                                    ASR::expr_t* array_expr = b.VariableOverwrite(prog->m_symtab, ASRUtils::symbol_name(sym),
                                            ASRUtils::TYPE(ASR::make_Pointer_t(al, array_type->base.base.loc,
                                                    ASRUtils::TYPE(ASR::make_Array_t(al, array_type->base.base.loc,
                                                    array_type->m_type, dims.p, dims.n, ASR::array_physical_typeType::DescriptorArray, ASR::memory_spaceType::Global)))),
                                                ASR::intentType::Local);
                                    LCOMPILERS_ASSERT(array_expr != nullptr);
                                    pass_pointer_arrays.insert(ASR::down_cast<ASR::Var_t>(array_expr)->m_v);
                                    new_body.push_back(al, b.Allocate(array_expr, array_type->m_dims, array_type->n_dims));
                                } else {
                                    // we have no information about what size to allocate
                                }
                            }
                        }
                        for (size_t i = 0; i < prog->n_body; i++) {
                            new_body.push_back(al, prog->m_body[i]);
                        }
                        prog->m_body = new_body.p;
                        prog->n_body = new_body.n;
                    }
                    // update function body
                    ArrayVisitor v(al, prog->m_symtab, array_variables);
                    for (size_t i=0; i<prog->n_body; i++) {
                        // we can create a replacer but then there will be too many replacers to handle.
                        ArrayPhysicalCastVisitor apcv(al, array_variables, func_name);
                        apcv.current_expr = nullptr;
                        apcv.visit_stmt(*prog->m_body[i]);
                        v.visit_stmt(*prog->m_body[i]);
                    }
                } else if (ASR::is_a<ASR::Block_t>(*sym)) {
                    ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(sym);
                    ArrayVisitor v(al, block->m_symtab, array_variables);
                    for (size_t i = 0; i < block->n_body; i++) {
                        v.visit_stmt(*block->m_body[i]);
                    }
                } else if (ASR::is_a<ASR::AssociateBlock_t>(*sym)) {
                    ASR::AssociateBlock_t* block = ASR::down_cast<ASR::AssociateBlock_t>(sym);
                    ArrayVisitor v(al, block->m_symtab, array_variables);
                    for (size_t i = 0; i < block->n_body; i++) {
                        v.visit_stmt(*block->m_body[i]);
                    }
                }
            } else {
                LCOMPILERS_ASSERT(false);
            }
        }

        bool check_is_argument(SymbolTable *current_scope, std::string arg_name) {
            if (current_scope->asr_owner != nullptr &&
                ASR::is_a<ASR::symbol_t>(*current_scope->asr_owner) &&
                ASR::is_a<ASR::Function_t>(*ASR::down_cast<ASR::symbol_t>(current_scope->asr_owner)) ) {
                ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(ASR::down_cast<ASR::symbol_t>(current_scope->asr_owner));
                for (size_t i = 0; i < func->n_args; i++) {
                    if (ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(func->m_args[i])->m_v) == arg_name) {
                        return true;
                    }
                }
            }
            return false;
        }

        // Lowering a region adds symbols to the translation unit, among them
        // copies of internal procedures, whose bodies can hold constructs too.
        // The symbol table is ordered by name, so a walk over it reaches only
        // the new symbols that happen to sort after the current one. Visit in
        // rounds until none is new, each symbol once.
        void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
            SymbolTable* current_scope_copy = current_scope;
            current_scope = x.m_symtab;
            std::set<ASR::symbol_t*> visited;
            std::vector<ASR::symbol_t*> pending;
            do {
                pending.clear();
                for (auto &item : x.m_symtab->get_scope()) {
                    if (visited.insert(item.second).second) {
                        pending.push_back(item.second);
                    }
                }
                for (ASR::symbol_t* sym : pending) {
                    visit_symbol(*sym);
                }
            } while (!pending.empty() && !failed());
            current_scope = current_scope_copy;
        }

        void visit_Function(const ASR::Function_t &x) {
            if (failed()) return;
            // The body of a procedure defined elsewhere is lowered where it
            // is defined; outlining its OpenMP regions here would emit dead
            // outlined helpers into this translation unit.
            if (pass_options.skip_bodies_defined_elsewhere
                    && ASRUtils::is_defined_elsewhere(x)) {
                return;
            }
            // FIXME: this is a hack, we need to pass in a non-const `x`,
            // which requires to generate a TransformVisitor.
            ASR::Function_t& xx = const_cast<ASR::Function_t&>(x);
            SymbolTable* current_scope_copy = current_scope;
            current_scope = xx.m_symtab;

            for (auto &item : x.m_symtab->get_scope()) {
                this->visit_symbol(*item.second);
            }

            transform_stmts(xx.m_body, xx.n_body);
            prepend_frame_bindings(xx.m_symtab, xx.m_body, xx.n_body);
            current_scope = current_scope_copy;
        }

        void visit_Program(const ASR::Program_t &x) {
            if (failed()) return;
            ASR::Program_t& xx = const_cast<ASR::Program_t&>(x);
            SymbolTable* current_scope_copy = current_scope;
            current_scope = xx.m_symtab;

            for (auto &a : xx.m_symtab->get_scope()) {
                this->visit_symbol(*a.second);
            }

            transform_stmts(xx.m_body, xx.n_body);
            prepend_frame_bindings(xx.m_symtab, xx.m_body, xx.n_body);
            current_scope = current_scope_copy;
        }

        // A construct executes at its call, not while walking declarations.
        void visit_Block(const ASR::Block_t & /*x*/) {}

        void visit_BlockCall(const ASR::BlockCall_t &x) {
            if (failed()) return;
            ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(x.m_m);
            SymbolTable* saved_scope = current_scope;
            current_scope = block->m_symtab;
            transform_stmts(block->m_body, block->n_body);
            if (!failed()) {
                prepend_frame_bindings(block->m_symtab, block->m_body, block->n_body);
            }
            current_scope = saved_scope;
        }

        // A FORALL contains no OpenMP construct. Lowering the IF of its mask
        // here would replace the whole FORALL by that IF.
        void visit_ForAllSingle(const ASR::ForAllSingle_t & /*x*/) {}

        void visit_AssociateBlock(const ASR::AssociateBlock_t & /*x*/) {}

        void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
            if (failed()) return;
            ASR::AssociateBlock_t* block = ASR::down_cast<ASR::AssociateBlock_t>(x.m_m);
            SymbolTable* saved_scope = current_scope;
            current_scope = block->m_symtab;
            transform_stmts(block->m_body, block->n_body);
            if (!failed()) {
                prepend_frame_bindings(block->m_symtab, block->m_body, block->n_body);
            }
            current_scope = saved_scope;
        }

        void visit_FunctionCall(const ASR::FunctionCall_t &x) {
            SymbolTable* current_scope_copy = current_scope;
            current_scope = ASRUtils::symbol_parent_symtab(x.m_name);

            ReplaceSymbolsVisitor sym_replacer(*current_scope);
            sym_replacer.visit_FunctionCall(x);

            current_scope = current_scope_copy;
        }

        void visit_If(const ASR::If_t &x) {
            if(nesting_lvl) {
                nested_lowered_body = {};
                ASR::If_t& xx = const_cast<ASR::If_t&>(x);
                if (outline_depth > 0 && xx.m_test) {
                    DoConcurrentStatementVisitor stmt_visitor(al, current_scope, program_procedure_copies);
                    stmt_visitor.current_expr = &xx.m_test;
                    stmt_visitor.call_replacer();
                    stmt_visitor.current_expr = nullptr;
                    if (failed()) return;
                    stmt_visitor.visit_expr(*xx.m_test);
                    if (failed()) return;
                }
                Vec<ASR::stmt_t*> if_body, else_body;
                if_body.reserve(al, x.n_body);
                else_body.reserve(al, x.n_orelse);
                visit_region_body(x.m_body, x.n_body, if_body);
                if (failed()) return;
                visit_region_body(x.m_orelse, x.n_orelse, else_body);
                if (failed()) return;

                // Create the If statement with the processed body
                ASR::stmt_t* if_stmt = ASRUtils::STMT(ASR::make_If_t(al,
                    x.base.base.loc, x.m_name, x.m_test,
                    if_body.p, if_body.size(), else_body.p, else_body.size()));
                nested_lowered_body.push_back(if_stmt);
            } else {
                ASR::If_t& xx = const_cast<ASR::If_t&>(x);
                transform_stmts(xx.m_body, xx.n_body);
                if (failed()) return;
                transform_stmts(xx.m_orelse, xx.n_orelse);
            }
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
            SymbolTable* current_scope_copy = current_scope;
            current_scope = ASRUtils::symbol_parent_symtab(x.m_name);

            ReplaceStatementsVisitor stmt_replacer(*current_scope);
            stmt_replacer.visit_SubroutineCall(x);

            current_scope = current_scope_copy;
        }

        void visit_region_body(ASR::stmt_t** body, size_t n_body,
                Vec<ASR::stmt_t*>& dest_body) {
            if (failed()) return;
            DoConcurrentStatementVisitor stmt_visitor(al, current_scope, program_procedure_copies);
            stmt_visitor.current_expr = nullptr;

            for (size_t j = 0; j < n_body; j++) {
                if (outline_depth > 0) {
                    if (!ASR::is_a<ASR::OMPRegion_t>(*body[j]) && !ASR::is_a<ASR::DoLoop_t>(*body[j]) && !ASR::is_a<ASR::If_t>(*body[j])) {
                        stmt_visitor.visit_stmt(*body[j]);
                    }
                    if (failed()) return;
                }
                for (ASR::stmt_t* stmt : lower_nested_stmt(body[j])) {
                    dest_body.push_back(al, stmt);
                }
                if (failed()) return;
            }
        }

        // The statements that replace `stmt`, a statement inside a region,
        // once the constructs anywhere in it are lowered. A statement that is
        // not a construct itself is lowered in place and replaces itself.
        std::vector<ASR::stmt_t*> lower_nested_stmt(ASR::stmt_t* stmt) {
            std::vector<ASR::stmt_t*> saved_body = std::move(nested_lowered_body);
            nested_lowered_body = {};
            this->visit_stmt(*stmt);
            std::vector<ASR::stmt_t*> lowered = std::move(nested_lowered_body);
            nested_lowered_body = std::move(saved_body);
            if (lowered.empty()) {
                lowered.push_back(stmt);
            }
            return lowered;
        }

        void visit_OMPBody(const ASR::OMPRegion_t* omp_region, Vec<ASR::stmt_t*>& dest_body) {
            visit_region_body(omp_region->m_body, omp_region->n_body, dest_body);
        }

        
        void visit_DoLoop(const ASR::DoLoop_t &x) {
            if(nesting_lvl == 0) {
                ASR::DoLoop_t& xx = const_cast<ASR::DoLoop_t&>(x);

                visit_do_loop_head(xx.m_head);

                transform_stmts_do_loop(xx.m_body, xx.n_body);
                if (failed()) return;
                transform_stmts_do_loop(xx.m_orelse, xx.n_orelse);
            } else {
                DoConcurrentStatementVisitor stmt_visitor(al, current_scope, program_procedure_copies);
                stmt_visitor.current_expr = nullptr;
                nested_lowered_body = {};
                if (outline_depth > 0) {
                    stmt_visitor.visit_do_loop_head(x.m_head);
                    if (failed()) return;
                }
                Vec<ASR::stmt_t*> loop_body, loop_orelse;
                loop_body.reserve(al, x.n_body);
                loop_orelse.reserve(al, x.n_orelse);
                visit_region_body(x.m_body, x.n_body, loop_body);
                if (failed()) return;
                visit_region_body(x.m_orelse, x.n_orelse, loop_orelse);
                if (failed()) return;

                // Create the DoLoop with the processed body
                ASR::stmt_t* do_loop_stmt = ASRUtils::STMT(ASR::make_DoLoop_t(al,
                    x.base.base.loc, x.m_name, x.m_head,
                    loop_body.p, loop_body.size(), loop_orelse.p, loop_orelse.size()));
                nested_lowered_body.push_back(do_loop_stmt);
            }
        }

        // Helper to determine if a variable should be treated as shared/default (using CPtr) or private (using original type)
        bool is_shared_or_default_variable(const std::string& var_name, const ASR::OMPRegion_t& x) {
            // Check all clauses to determine if variable is explicitly private
            for (size_t i = 0; i < x.n_clauses; i++) {
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPPrivate) {
                    ASR::OMPPrivate_t* private_clause = ASR::down_cast<ASR::OMPPrivate_t>(x.m_clauses[i]);
                    for (size_t j = 0; j < private_clause->n_vars; j++) {
                        if (ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(private_clause->m_vars[j])->m_v) == var_name) {
                            return false; // Variable is explicitly private
                        }
                    }
                }
                // Add other private-like clauses (firstprivate, lastprivate, etc.)
                else if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPFirstPrivate) {
                    ASR::OMPFirstPrivate_t* firstprivate_clause = ASR::down_cast<ASR::OMPFirstPrivate_t>(x.m_clauses[i]);
                    for (size_t j = 0; j < firstprivate_clause->n_vars; j++) {
                        if (ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(firstprivate_clause->m_vars[j])->m_v) == var_name) {
                            return false; // Variable is firstprivate (treated as private)
                        }
                    }
                }
                // Check it it's Reduction Var
                else if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPReduction) {
                    ASR::OMPReduction_t* reduction_clause = ASR::down_cast<ASR::OMPReduction_t>(x.m_clauses[i]);
                    for (size_t j = 0; j < reduction_clause->n_vars; j++) {
                        if (ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(reduction_clause->m_vars[j])->m_v) == var_name) {
                            return false; // Variable is a reduction variable (treated as private)
                        }
                    }
                } 
                // else if ()
            }
            // Default behavior: variables are shared unless explicitly made private
            return true;
        }

        // Array and string variables that this pass declared as pointers
        // itself, to pass them to outlined functions; any other pointer array
        // or pointer string is one declared by the program
        std::set<ASR::symbol_t*> pass_pointer_arrays;
        std::set<ASR::symbol_t*> pass_allocatable_arrays;
        // Local variables in outlined OpenMP regions that originate from optional dummies
        std::set<ASR::symbol_t*> outlined_optional_vars;
        std::set<ASR::symbol_t*> pass_pointer_strings;

        bool is_program_pointer_array(SymbolTable* scope, const std::string& name) {
            ASR::symbol_t* sym = scope->resolve_symbol(name);
            if (sym == nullptr) {
                return false;
            }
            ASR::ttype_t* sym_type = ASRUtils::symbol_type(ASRUtils::symbol_get_past_external(sym));
            return ASRUtils::is_array(sym_type) && ASRUtils::is_pointer(sym_type)
                && pass_pointer_arrays.find(sym) == pass_pointer_arrays.end();
        }

        bool is_local_allocatable_array(SymbolTable* scope, const std::string& name) {
            ASR::symbol_t* sym = scope->resolve_symbol(name);
            if (sym == nullptr) {
                return false;
            }
            if (pass_allocatable_arrays.count(sym)) {
                return true;
            }
            ASR::symbol_t* declared_here = scope->get_symbol(name);
            if (declared_here == nullptr || ASR::is_a<ASR::ExternalSymbol_t>(*declared_here)) {
                return false;
            }
            if (ASR::is_a<ASR::Variable_t>(*declared_here)
                    && ASRUtils::is_host_associated(*ASR::down_cast<ASR::Variable_t>(declared_here))) {
                return false;
            }
            if (check_is_argument(scope, name)) {
                return false;
            }
            ASR::ttype_t* sym_type = ASRUtils::symbol_type(declared_here);
            return ASRUtils::is_array(sym_type) && ASR::is_a<ASR::Allocatable_t>(*sym_type);
        }

        ASR::expr_t* resolve_shared_descriptor_expr(SymbolTable* scope,
                const std::string& name, const Location& loc) {
            ASRUtils::ASRBuilder b(al, loc);
            SymbolTable* non_block_scope = enclosing_non_block_scope(scope);
            ASR::symbol_t* sym = scope->resolve_symbol(name);
            if (sym != nullptr && ASRUtils::symbol_parent_symtab(sym) == non_block_scope) {
                if (ASR::expr_t* member = make_shared_descriptor_member_expr(
                        al, program_procedure_copies, non_block_scope, name, loc)) {
                    return member;
                }
            }
            return b.Var(sym);
        }

        void copy_back_shared_descriptor_arrays(const Location& loc,
                const InvolvedSymbolsCollector& c, ASR::symbol_t* thread_data_sym,
                ASR::expr_t* data_expr) {
            for (const auto& name : c.shared_descriptor_arrays) {
                ASR::symbol_t* actual_sym = current_scope->resolve_symbol(name);
                if (actual_sym == nullptr || !(ASRUtils::is_pointer(ASRUtils::symbol_type(actual_sym))
                        || ASRUtils::is_allocatable(ASRUtils::symbol_type(actual_sym)))) {
                    continue;
                }
                ASR::expr_t* target_expr = resolve_shared_descriptor_expr(current_scope, name, loc);
                ASR::symbol_t* sym = current_scope->get_symbol(
                    std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + name);
                LCOMPILERS_ASSERT(sym != nullptr);
                ASR::stmt_t* copy_back = ASRUtils::STMT(ASR::make_Associate_t(al, loc,
                    target_expr,
                    ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc,
                        data_expr, sym, ASRUtils::symbol_type(sym), nullptr)),
                    ASR::pointer_bounds_formType::NoPointerBounds));
                if (c.optional_vars.count(name)) {
                    ASRUtils::ASRBuilder b(al, loc);
                    nested_lowered_body.push_back(b.If(make_present_expr(loc, actual_sym), {copy_back}, {}));
                } else {
                    nested_lowered_body.push_back(copy_back);
                }
            }
        }

        bool is_program_pointer_string(SymbolTable* scope, const std::string& name) {
            ASR::symbol_t* sym = scope->resolve_symbol(name);
            if (sym == nullptr) {
                return false;
            }
            ASR::ttype_t* sym_type = ASRUtils::symbol_type(ASRUtils::symbol_get_past_external(sym));
            return is_descriptor_string_scalar(sym_type) && ASRUtils::is_pointer(sym_type)
                && pass_pointer_strings.find(sym) == pass_pointer_strings.end();
        }

        // Records the arrays that the private and firstprivate clauses of
        // the region name, so that the outlined function gives each of them
        // storage of its own instead of pointing at the original array.
        // Pointer arrays of the program own no storage: each thread already
        // gets a pointer of its own that is associated with the original
        // target, and the pass must neither allocate nor free that target
        void collect_private_arrays(const ASR::OMPRegion_t& x, InvolvedSymbolsCollector& c) {
            for (size_t i = 0; i < x.n_clauses; i++) {
                ASR::expr_t** vars = nullptr;
                size_t n_vars = 0;
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPPrivate) {
                    ASR::OMPPrivate_t* private_clause = ASR::down_cast<ASR::OMPPrivate_t>(x.m_clauses[i]);
                    vars = private_clause->m_vars;
                    n_vars = private_clause->n_vars;
                } else if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPFirstPrivate) {
                    ASR::OMPFirstPrivate_t* firstprivate_clause = ASR::down_cast<ASR::OMPFirstPrivate_t>(x.m_clauses[i]);
                    vars = firstprivate_clause->m_vars;
                    n_vars = firstprivate_clause->n_vars;
                } else if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPReduction) {
                    ASR::OMPReduction_t* reduction_clause = ASR::down_cast<ASR::OMPReduction_t>(x.m_clauses[i]);
                    vars = reduction_clause->m_vars;
                    n_vars = reduction_clause->n_vars;
                }
                for (size_t j = 0; j < n_vars; j++) {
                    std::string var_name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(vars[j])->m_v);
                    if (x.m_clauses[i]->type != ASR::omp_clauseType::OMPReduction) {
                        c.private_clause_vars.insert(var_name);
                    }
                    if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPPrivate) {
                        c.explicit_private_vars.insert(var_name);
                    }
                    auto sym = c.symbols.find(var_name);
                    if (sym != c.symbols.end() && ASRUtils::is_array(sym->second.first)
                            && !is_program_pointer_array(current_scope, var_name)) {
                        c.private_arrays[var_name] = x.m_clauses[i]->type;
                    } else if (sym != c.symbols.end()
                            && is_descriptor_string_scalar(sym->second.first)
                            && has_nonconstant_string_length(sym->second.first)
                            && !is_program_pointer_string(current_scope, var_name)) {
                        c.private_strings[var_name] = x.m_clauses[i]->type;
                    }
                }
            }
        }

        ASR::expr_t* make_allocated_check(const Location& loc, ASR::expr_t* var_expr) {
            ASRUtils::ExprStmtDuplicator d(al);
            Vec<ASR::expr_t*> args;
            args.reserve(al, 1);
            args.push_back(al, d.duplicate_expr(var_expr));
            return ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(
                al, loc,
                static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
                args.p, args.n, 0,
                ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
        }

        ASR::expr_t* make_associated_check(const Location& loc, ASR::expr_t* var_expr) {
            return ASRUtils::EXPR(ASR::make_PointerAssociated_t(al, loc, var_expr, nullptr,
                ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
        }

        static bool is_private_allocatable_scalar(const std::string& name,
                ASR::ttype_t* sym_type, InvolvedSymbolsCollector* c) {
            bool is_shared = c->variable_accessibility[name] == ASR::omp_clauseType::OMPShared;
            return !ASRUtils::is_array(sym_type) && !is_shared
                && !c->passes_struct_address(name)
                && !c->descriptor_strings.count(name)
                && !c->reference_allocatables.count(name)
                && !is_struct_pointer(sym_type)
                && ASRUtils::is_allocatable(sym_type);
        }

        ASR::stmt_t* copy_allocatable_scalar(ASR::expr_t* dst, ASR::expr_t* src,
                ASR::ttype_t* sym_type, bool copy_data, const Location& loc) {
            ASRUtils::ASRBuilder b(al, loc);
            ASRUtils::ExprStmtDuplicator d(al);
            ASR::expr_t* len_expr = nullptr;
            if (ASRUtils::is_string_only(sym_type)) {
                len_expr = ASRUtils::EXPR(ASR::make_StringLen_t(
                    al, loc, d.duplicate_expr(src),
                    ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr));
            }
            std::vector<ASR::stmt_t*> body = {
                b.Allocate(d.duplicate_expr(dst), nullptr, 0, len_expr)
            };
            if (copy_data) {
                body.push_back(copy_value(d.duplicate_expr(dst), d.duplicate_expr(src)));
            }
            return b.If(make_allocated_check(loc, src), body, {});
        }

        template <typename BodyVec>
        void deallocate_packed_allocatable_scalars(const Location& loc,
                InvolvedSymbolsCollector* c, ASR::symbol_t* thread_data_sym,
                ASR::expr_t* data_expr, BodyVec& body) {
            ASRUtils::ASRBuilder b(al, loc);
            for (auto& it: c->symbols) {
                ASR::ttype_t* sym_type = it.second.first;
                if (!is_private_allocatable_scalar(it.first, sym_type, c)) {
                    continue;
                }
                ASR::symbol_t* member_sym = current_scope->get_symbol(
                    std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + it.first);
                LCOMPILERS_ASSERT(member_sym != nullptr);
                ASR::expr_t* member = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
                    al, loc, data_expr, member_sym, ASRUtils::symbol_type(member_sym), nullptr));
                ASR::stmt_t* cleanup = b.If(make_allocated_check(loc, member),
                    {b.Deallocate(member)}, {});
                if constexpr (std::is_same_v<BodyVec, Vec<ASR::stmt_t*>>) {
                    body.push_back(al, cleanup);
                } else {
                    body.push_back(cleanup);
                }
            }
        }
        // Frees the storage of the private arrays of the outlined function
        // whose scope is current_scope, at the end of its body
        void deallocate_private_arrays(const Location& loc, InvolvedSymbolsCollector* c, Vec<ASR::stmt_t*>& body) {
            ASRUtils::ASRBuilder b(al, loc);
            for (auto& it: c->private_arrays) {
                ASR::expr_t* private_array = b.Var(current_scope->get_symbol(it.first));
                ASR::expr_t* is_allocated = ASR::is_a<ASR::Allocatable_t>(*ASRUtils::expr_type(private_array))
                    ? make_allocated_check(loc, private_array)
                    : ASRUtils::EXPR(ASR::make_PointerAssociated_t(al, loc,
                        private_array, nullptr, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
                body.push_back(al, b.If(is_allocated, {b.Deallocate(private_array)}, {}));
            }
            for (auto& it: c->private_strings) {
                ASR::expr_t* private_str = b.Var(current_scope->get_symbol(it.first));
                ASR::expr_t* is_associated = ASRUtils::EXPR(ASR::make_PointerAssociated_t(al, loc,
                    private_str, nullptr, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
                body.push_back(al, b.If(is_associated, {b.Deallocate(private_str)}, {}));
            }
            for (auto& it: c->symbols) {
                if (is_private_allocatable_scalar(it.first, it.second.first, c)) {
                    ASR::expr_t* private_scalar = b.Var(current_scope->get_symbol(it.first));
                    body.push_back(al, b.If(make_allocated_check(loc, private_scalar),
                        {b.Deallocate(private_scalar)}, {}));
                }
            }
        }

        static bool is_descriptor_string_scalar(ASR::ttype_t* type) {
            if (ASRUtils::is_array(type) || ASRUtils::is_allocatable(type)
                    || !ASRUtils::is_string_only(type)) {
                return false;
            }
            ASR::String_t* str_type = ASRUtils::get_string_type(type);
            return str_type->m_physical_type == ASR::string_physical_typeType::DescriptorString;
        }

        static bool has_nonconstant_string_length(ASR::ttype_t* type) {
            ASR::String_t* str_type = ASRUtils::get_string_type(type);
            return str_type->m_len_kind != ASR::string_length_kindType::ExpressionLength
                || str_type->m_len == nullptr
                || ASRUtils::expr_value(str_type->m_len) == nullptr;
        }

        ASR::ttype_t* descriptor_string_pointer_type(ASR::ttype_t* type) {
            ASR::String_t* str_type = ASRUtils::get_string_type(type);
            return ASRUtils::TYPE(ASR::make_Pointer_t(al, str_type->base.base.loc,
                ASRUtils::TYPE(ASR::make_String_t(al, str_type->base.base.loc,
                    str_type->m_kind, nullptr, ASR::string_length_kindType::DeferredLength,
                    ASR::string_physical_typeType::DescriptorString))));
        }

        ASR::ttype_t* descriptor_pointer_type(ASR::ttype_t* type) {
            ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_allocatable_pointer(type));
            Vec<ASR::dimension_t> dims; dims.reserve(al, array_type->n_dims);
            ASR::dimension_t empty_dim; empty_dim.loc = array_type->base.base.loc;
            empty_dim.m_start = nullptr; empty_dim.m_length = nullptr;
            for (size_t i = 0; i < array_type->n_dims; i++) {
                dims.push_back(al, empty_dim);
            }
            ASR::ttype_t* elem_type = array_type->m_type;
            if (ASR::is_a<ASR::String_t>(*elem_type) && has_nonconstant_string_length(elem_type)) {
                ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(elem_type);
                if (str_type->m_physical_type == ASR::string_physical_typeType::DescriptorString) {
                    elem_type = ASRUtils::TYPE(ASR::make_String_t(al, str_type->base.base.loc,
                        str_type->m_kind, nullptr, ASR::string_length_kindType::DeferredLength,
                        ASR::string_physical_typeType::DescriptorString));
                }
            }
            return ASRUtils::TYPE(ASR::make_Pointer_t(al, array_type->base.base.loc,
                ASRUtils::TYPE(ASR::make_Array_t(al, array_type->base.base.loc,
                elem_type, dims.p, dims.n, ASR::array_physical_typeType::DescriptorArray, ASR::memory_spaceType::Global))));
        }

        ASR::ttype_t* build_outlined_assumed_size_type(const Location &loc,
                const std::string &name, ASR::ttype_t* var_type, InvolvedSymbolsCollector* c) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::Array_t* orig_arr = ASR::down_cast<ASR::Array_t>(
                ASRUtils::type_get_past_allocatable_pointer(var_type));
            ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            Vec<ASR::dimension_t> dims;
            dims.reserve(al, orig_arr->n_dims);
            auto& lb_vars = c->assumed_size_lbounds[name];
            auto& sz_vars = c->assumed_size_sizes[name];
            lb_vars.clear();
            sz_vars.clear();
            for (size_t i = 0; i < orig_arr->n_dims; i++) {
                ASR::expr_t* lb_var = b.Variable(current_scope,
                    current_scope->get_unique_name("__lcompilers_omp_lbound_" + name + "_" + std::to_string(i)),
                    int_type, ASR::intentType::Local, nullptr, ASR::abiType::BindC);
                lb_vars.push_back(lb_var);
                ASR::dimension_t dim;
                dim.loc = loc;
                dim.m_start = lb_var;
                if (i + 1 < orig_arr->n_dims) {
                    ASR::expr_t* sz_var = b.Variable(current_scope,
                        current_scope->get_unique_name("__lcompilers_omp_size_" + name + "_" + std::to_string(i)),
                        int_type, ASR::intentType::Local, nullptr, ASR::abiType::BindC);
                    sz_vars.push_back(sz_var);
                    dim.m_length = sz_var;
                } else {
                    dim.m_length = nullptr;
                }
                dims.push_back(al, dim);
            }
            return ASRUtils::TYPE(ASR::make_Array_t(al, loc, orig_arr->m_type,
                dims.p, dims.n, ASR::array_physical_typeType::UnboundedPointerArray,
                orig_arr->m_memory_space));
        }

        /*
            A deferred task receives the data address and bounds of an array and
            rebuilds a contiguous array from them. That is the same array only if each
            dimension with more than one element steps to the next element in storage;
            a dimension with one element and an array with no elements always match.
            Build the same view here and compare the address of the element one step
            from the first element along each dimension. Strides cannot be passed to
            the task, so an array that does not match stops with a run-time error.
        */
        void check_task_array_view(const Location& loc, const std::string& name,
                ASR::expr_t* array_ref, ASR::expr_t* address, ASR::ttype_t* view_type,
                ASR::symbol_t* type_decl = nullptr) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASR::ttype_t* cptr_type = ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified));
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(array_ref));
            ASR::expr_t* view = b.Variable(current_scope, current_scope->get_unique_name("task_view_" + name),
                view_type, ASR::intentType::Local, type_decl);
            auto element_address = [&](ASR::expr_t* array, size_t step_dim) {
                std::vector<ASR::expr_t*> idx;
                for (size_t i = 0; i < n_dims; i++) {
                    ASR::expr_t* lbound = b.ArrayLBound(array_ref, i + 1);
                    idx.push_back(i == step_dim ? b.Add(lbound, b.i32(1)) : lbound);
                }
                ASR::expr_t* item = b.ArrayItem_01(array, idx);
                return b.PointerToCPtr(ASRUtils::EXPR(ASR::make_GetPointer_t(al, loc, item,
                    ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, ASRUtils::expr_type(item))), nullptr)), cptr_type);
            };
            Vec<ASR::expr_t*> shape; shape.reserve(al, n_dims);
            Vec<ASR::expr_t*> lbounds; lbounds.reserve(al, n_dims);
            for (size_t i = 0; i < n_dims; i++) {
                shape.push_back(al, b.ArraySize(array_ref, b.i32(i + 1), int_type));
                lbounds.push_back(al, b.ArrayLBound(array_ref, i + 1));
            }
            std::vector<ASR::stmt_t*> checks;
            // call c_f_pointer(tdata%<sym>, task_view, shape(<sym>), lbound(<sym>))
            checks.push_back(b.CPtrToPointer(address, view,
                ASRUtils::EXPR(ASRUtils::make_ArrayConstructor_t_util(al, loc, shape.p, shape.n,
                    int_type, ASR::arraystorageType::ColMajor)),
                ASRUtils::EXPR(ASRUtils::make_ArrayConstructor_t_util(al, loc, lbounds.p, lbounds.n,
                    int_type, ASR::arraystorageType::ColMajor))));
            std::string msg = "array '" + name + "' used in an openmp task is not contiguous, which is not supported yet";
            for (size_t i = 0; i < n_dims; i++) {
                ASR::stmt_t* error_stop = ASRUtils::STMT(ASR::make_ErrorStop_t(al, loc, b.StringConstant(msg,
                    b.String(b.i32(msg.size()), ASR::ExpressionLength, ASR::DescriptorString, 1))));
                ASR::expr_t* mismatch = ASRUtils::EXPR(ASR::make_CPtrCompare_t(al, loc,
                    element_address(array_ref, i), ASR::cmpopType::NotEq, element_address(view, i),
                    ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
                checks.push_back(b.If(b.Gt(b.ArraySize(array_ref, b.i32(i + 1), int_type), b.i32(1)),
                    {b.If(mismatch, {error_stop}, {})}, {}));
            }
            nested_lowered_body.push_back(b.If(b.Gt(b.ArraySize(array_ref, nullptr, int_type), b.i32(0)),
                checks, {}));
        }

        /*
            A pointer array, or an assumed-shape array (dummy argument or from an
            enclosing scope), can be associated with a section that has strides, so
            its data address and bounds do not describe it. The region receives such
            an array through a pointer member of the data struct, which keeps the
            strides. The member type is declared in the data module, so arrays whose
            element type cannot be imported there (local or polymorphic derived types,
            non-constant character lengths) keep the old path.
        */
        bool may_be_noncontiguous_array(SymbolTable* scope, const std::string& name) {
            ASR::symbol_t* sym = scope->resolve_symbol(name);
            if (sym == nullptr) {
                return false;
            }
            sym = ASRUtils::symbol_get_past_external(sym);
            if (!ASR::is_a<ASR::Variable_t>(*sym)) {
                return false;
            }
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            ASR::ttype_t* type = var->m_type;
            if (ASR::is_a<ASR::Allocatable_t>(*type) || !can_store_descriptor_in_thread_data(var)) {
                return false;
            }
            if (ASR::is_a<ASR::Pointer_t>(*type)) {
                return true;
            }
            ASR::symbol_t* declared_here = scope->get_symbol(name);
            bool is_host_associated = declared_here == nullptr
                || (ASR::is_a<ASR::Variable_t>(*declared_here)
                    && ASRUtils::is_host_associated(*ASR::down_cast<ASR::Variable_t>(declared_here)));
            bool is_argument = check_is_argument(scope, name);
            return (is_host_associated || is_argument)
                && ASRUtils::extract_physical_type(type) == ASR::array_physical_typeType::DescriptorArray;
        }

        static bool is_module_defined_struct(ASR::symbol_t* type_decl) {
            if (type_decl == nullptr) {
                return false;
            }
            ASR::symbol_t* def = ASRUtils::symbol_get_past_external(type_decl);
            if (!ASR::is_a<ASR::Struct_t>(*def)) {
                return false;
            }
            SymbolTable* def_parent = ASRUtils::symbol_parent_symtab(def);
            return def_parent != nullptr && def_parent->asr_owner != nullptr
                && ASR::is_a<ASR::symbol_t>(*def_parent->asr_owner)
                && ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(def_parent->asr_owner));
        }

        static bool can_store_descriptor_in_thread_data(ASR::Variable_t* var) {
            ASR::ttype_t* type = var->m_type;
            if (!ASRUtils::is_array(type)) {
                return false;
            }
            ASR::ttype_t* element_type = ASRUtils::extract_type(type);
            if (ASR::is_a<ASR::StructType_t>(*element_type)) {
                if (ASRUtils::is_class_type(element_type)
                        || !is_module_defined_struct(var->m_type_declaration)) {
                    return false;
                }
            }
            if (ASR::is_a<ASR::String_t>(*element_type)) {
                ASR::String_t* string_type = ASR::down_cast<ASR::String_t>(element_type);
                if (has_nonconstant_string_length(element_type)
                        && string_type->m_physical_type != ASR::string_physical_typeType::DescriptorString) {
                    return false;
                }
            }
            return true;
        }

        bool can_pass_by_reference(ASR::Variable_t* var) {
            bool is_allocatable = ASR::is_a<ASR::Allocatable_t>(*var->m_type);
            bool is_polymorphic_descriptor_array = ASRUtils::is_array(var->m_type)
                && ASRUtils::extract_physical_type(var->m_type)
                    == ASR::array_physical_typeType::DescriptorArray
                && ASRUtils::is_class_type(ASRUtils::extract_type(var->m_type));
            if (!is_allocatable && !is_polymorphic_descriptor_array) {
                return false;
            }
            ASR::ttype_t* elem = ASRUtils::extract_type(var->m_type);
            if (ASR::is_a<ASR::FunctionType_t>(*elem)) {
                return false;
            }
            if (ASR::is_a<ASR::String_t>(*elem)) {
                ASR::String_t* str = ASR::down_cast<ASR::String_t>(elem);
                if (str->m_len != nullptr && ASRUtils::expr_value(str->m_len) == nullptr) {
                    return false;
                }
            }
            if (ASR::is_a<ASR::StructType_t>(*elem)) {
                if (ASRUtils::is_unlimited_polymorphic_type(elem)) {
                    if (var->m_type_declaration == nullptr) {
                        return false;
                    }
                    ASR::symbol_t* def = ASRUtils::symbol_get_past_external(var->m_type_declaration);
                    if (!ASR::is_a<ASR::Struct_t>(*def)) {
                        return false;
                    }
                } else if (!is_module_defined_struct(var->m_type_declaration)) {
                    return false;
                }
            }
            return true;
        }

        ASR::symbol_t* import_struct_to_scope(const Location& loc, SymbolTable* scope,
                ASR::symbol_t* type_decl, SetChar* module_deps = nullptr,
                std::set<std::string>* added_module_deps = nullptr) {
            if (type_decl == nullptr) {
                return nullptr;
            }
            ASR::symbol_t* def = ASRUtils::symbol_get_past_external(type_decl);
            if (!ASR::is_a<ASR::Struct_t>(*def)) {
                return nullptr;
            }
            SymbolTable* def_parent = ASRUtils::symbol_parent_symtab(def);
            if (def_parent == nullptr || def_parent->asr_owner == nullptr
                    || !ASR::is_a<ASR::symbol_t>(*def_parent->asr_owner)
                    || !ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(def_parent->asr_owner))) {
                return nullptr;
            }
            ASR::symbol_t* mod_sym = ASR::down_cast<ASR::symbol_t>(def_parent->asr_owner);
            std::string mod_name = ASRUtils::symbol_name(mod_sym);
            if (module_deps != nullptr && added_module_deps != nullptr) {
                if (added_module_deps->insert(mod_name).second) {
                    module_deps->push_back(al, s2c(al, mod_name));
                }
            }
            std::string orig_name = ASRUtils::symbol_name(def);
            std::string local_name = to_lower(orig_name);
            ASR::symbol_t* existing = scope->get_symbol(local_name);
            if (existing != nullptr && ASRUtils::symbol_get_past_external(existing) == def) {
                return existing;
            }
            if (existing != nullptr) {
                local_name = scope->get_unique_name(local_name);
            }
            ASR::symbol_t* ext = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
                al, loc, scope, s2c(al, local_name), def, s2c(al, mod_name),
                nullptr, 0, s2c(al, orig_name), ASR::accessType::Public));
            scope->add_symbol(local_name, ext);
            return ext;
        }

        void declare_host_associated_allocatable(const Location& loc, SymbolTable* scope,
                ASR::symbol_t* thread_data_sym, ASR::expr_t* tdata_expr,
                const std::string& name, ASR::expr_t* orig_var_expr) {
            ASR::symbol_t* thread_data_ext_sym = ASRUtils::symbol_get_past_external(thread_data_sym);
            SymbolTable* thread_data_symtab = ASRUtils::symbol_symtab(thread_data_ext_sym);
            std::string sym_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + name;
            ASR::symbol_t* member_sym = thread_data_symtab->resolve_symbol(name);
            LCOMPILERS_ASSERT(member_sym != nullptr && ASR::is_a<ASR::Variable_t>(*member_sym));
            ASR::symbol_t* ext_member_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
                al, loc, scope, s2c(al, sym_name), member_sym, ASRUtils::symbol_name(thread_data_sym),
                nullptr, 0, s2c(al, name), ASR::accessType::Public));
            scope->add_symbol(sym_name, ext_member_sym);

            ASR::Variable_t* member_var = ASR::down_cast<ASR::Variable_t>(member_sym);
            ASRUtils::ExprStmtDuplicator duplicator(al);
            ASR::ttype_t* referenced_type = duplicator.duplicate_ttype(
                ASR::down_cast<ASR::Reference_t>(member_var->m_type)->m_type);
            ASR::ttype_t* var_type = duplicator.duplicate_ttype(referenced_type);
            ASR::expr_t* symbolic_value = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
                al, loc, tdata_expr, ext_member_sym, referenced_type, nullptr));

            ASR::symbol_t* type_decl = nullptr;
            if (member_var->m_type_declaration != nullptr) {
                type_decl = import_struct_to_scope(loc, scope, member_var->m_type_declaration);
                if (type_decl == nullptr) {
                    type_decl = outline_type_declaration(member_var->m_type_declaration, scope);
                }
            }

            bool target = false, is_volatile = false, is_asynchronous = false;
            if (orig_var_expr != nullptr && ASR::is_a<ASR::Var_t>(*orig_var_expr)) {
                ASR::symbol_t* orig_sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(orig_var_expr)->m_v);
                if (ASR::is_a<ASR::Variable_t>(*orig_sym)) {
                    ASR::Variable_t* orig_var = ASR::down_cast<ASR::Variable_t>(orig_sym);
                    target = orig_var->m_target_attr;
                    is_volatile = orig_var->m_is_volatile;
                    is_asynchronous = orig_var->m_is_asynchronous;
                }
            }

            ASR::symbol_t* var_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
                al, loc, scope, s2c(al, name), nullptr, 0, ASR::intentType::Local,
                symbolic_value, nullptr, ASR::storage_typeType::HostAssociated,
                var_type, type_decl, ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false, target, false, nullptr,
                is_volatile, is_asynchronous));
            scope->add_symbol(name, var_sym);
        }

        ASR::expr_t* declare_optional_dummy_arg(const Location& loc, SymbolTable* scope,
                ASR::symbol_t* thread_data_sym, const std::string& name,
                ASR::expr_t* orig_var_expr) {
            ASR::symbol_t* thread_data_ext_sym = ASRUtils::symbol_get_past_external(thread_data_sym);
            SymbolTable* thread_data_symtab = ASRUtils::symbol_symtab(thread_data_ext_sym);
            ASR::symbol_t* member_sym = thread_data_symtab->resolve_symbol(name);
            LCOMPILERS_ASSERT(member_sym != nullptr && ASR::is_a<ASR::Variable_t>(*member_sym));
            ASR::Variable_t* member_var = ASR::down_cast<ASR::Variable_t>(member_sym);
            ASRUtils::ExprStmtDuplicator duplicator(al);
            ASR::ttype_t* raw_type = ASR::is_a<ASR::Reference_t>(*member_var->m_type)
                ? ASR::down_cast<ASR::Reference_t>(member_var->m_type)->m_type
                : member_var->m_type;
            ASR::ttype_t* var_type = duplicator.duplicate_ttype(raw_type);

            ASR::symbol_t* type_decl = nullptr;
            if (member_var->m_type_declaration != nullptr) {
                type_decl = import_struct_to_scope(loc, scope, member_var->m_type_declaration);
                if (type_decl == nullptr) {
                    type_decl = outline_type_declaration(member_var->m_type_declaration, scope);
                }
            }

            ASR::intentType intent = ASR::intentType::InOut;
            bool target = false, is_volatile = false, is_asynchronous = false;
            if (orig_var_expr != nullptr && ASR::is_a<ASR::Var_t>(*orig_var_expr)) {
                ASR::symbol_t* orig_sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(orig_var_expr)->m_v);
                if (ASR::is_a<ASR::Variable_t>(*orig_sym)) {
                    ASR::Variable_t* orig_var = ASR::down_cast<ASR::Variable_t>(orig_sym);
                    if (orig_var->m_intent == ASR::intentType::In) {
                        intent = ASR::intentType::In;
                    }
                    target = orig_var->m_target_attr;
                    is_volatile = orig_var->m_is_volatile;
                    is_asynchronous = orig_var->m_is_asynchronous;
                }
            }

            ASR::symbol_t* var_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
                al, loc, scope, s2c(al, name), nullptr, 0, intent,
                nullptr, nullptr, ASR::storage_typeType::Default,
                var_type, type_decl, ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false, target, false, nullptr,
                is_volatile, is_asynchronous));
            scope->add_symbol(name, var_sym);
            return ASRUtils::EXPR(ASR::make_Var_t(al, loc, var_sym));
        }

        // Builds a linear chain of Source-ABI dispatchers that unpacks each
        // optional_dummy_arg from thread_data based on its logical presence
        // member and forwards it (present or omitted) to `body_fn`.
        ASR::symbol_t* wrap_optional_dummy_dispatch(const Location& loc,
                const std::string& base_name, ASR::symbol_t* body_fn,
                const std::string& thread_data_module_name,
                const std::string& data_root_name, InvolvedSymbolsCollector* c) {
            std::vector<std::string> opt_names(
                c->optional_dummy_args.begin(), c->optional_dummy_args.end());
            SymbolTable* global_scope = current_scope->parent;
            SymbolTable* saved_scope = current_scope;
            ASR::symbol_t* target_fn = body_fn;

            for (int idx = static_cast<int>(opt_names.size()) - 1; idx >= 0; idx--) {
                current_scope = al.make_new<SymbolTable>(global_scope);
                ASR::symbol_t* mod_sym = create_module(loc, thread_data_module_name);
                LCOMPILERS_ASSERT(mod_sym != nullptr && ASR::is_a<ASR::Module_t>(*mod_sym));
                std::string unsupported_sym_name = import_all(ASR::down_cast<ASR::Module_t>(mod_sym));
                LCOMPILERS_ASSERT(unsupported_sym_name == "");

                ASRUtils::ASRBuilder b(al, loc);
                ASR::symbol_t* thread_data_sym = current_scope->get_symbol(
                    data_root_name + thread_data_module_name.substr(data_root_name.size() + 7));
                ASR::symbol_t* thread_data_ext_sym = ASRUtils::symbol_get_past_external(thread_data_sym);
                SymbolTable* thread_data_symtab = ASRUtils::symbol_symtab(thread_data_ext_sym);

                ASR::expr_t* tdata_expr = b.Variable(current_scope,
                    current_scope->get_unique_name("__lcompilers_omp_tdata"),
                    ASRUtils::make_StructType_t_util(al, loc, thread_data_sym, true),
                    ASR::intentType::InOut, thread_data_sym, ASR::abiType::Source);

                Vec<ASR::expr_t*> fn_args; fn_args.reserve(al, idx + 1);
                fn_args.push_back(al, tdata_expr);
                for (int j = 0; j < idx; j++) {
                    const std::string& prev_name = opt_names[j];
                    fn_args.push_back(al, declare_optional_dummy_arg(
                        loc, current_scope, thread_data_sym, prev_name, c->symbols[prev_name].second));
                }

                const std::string& cur_name = opt_names[idx];
                const std::string& present_member_name = c->optional_present_members.at(cur_name);

                std::string member_ext_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + cur_name;
                ASR::symbol_t* member_sym = thread_data_symtab->resolve_symbol(cur_name);
                LCOMPILERS_ASSERT(member_sym != nullptr && ASR::is_a<ASR::Variable_t>(*member_sym));
                ASR::symbol_t* ext_member_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
                    al, loc, current_scope, s2c(al, member_ext_name), member_sym,
                    ASRUtils::symbol_name(thread_data_sym), nullptr, 0,
                    s2c(al, cur_name), ASR::accessType::Public));
                current_scope->add_symbol(member_ext_name, ext_member_sym);

                std::string present_ext_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + present_member_name;
                ASR::symbol_t* present_sym = thread_data_symtab->resolve_symbol(present_member_name);
                LCOMPILERS_ASSERT(present_sym != nullptr);
                ASR::symbol_t* ext_present_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
                    al, loc, current_scope, s2c(al, present_ext_name), present_sym,
                    ASRUtils::symbol_name(thread_data_sym), nullptr, 0,
                    s2c(al, present_member_name), ASR::accessType::Public));
                current_scope->add_symbol(present_ext_name, ext_present_sym);

                ASR::Variable_t* member_var = ASR::down_cast<ASR::Variable_t>(member_sym);
                ASRUtils::ExprStmtDuplicator duplicator(al);
                ASR::ttype_t* raw_type = ASR::is_a<ASR::Reference_t>(*member_var->m_type)
                    ? duplicator.duplicate_ttype(ASR::down_cast<ASR::Reference_t>(member_var->m_type)->m_type)
                    : duplicator.duplicate_ttype(member_var->m_type);
                ASR::expr_t* member_expr = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
                    al, loc, tdata_expr, ext_member_sym, raw_type, nullptr));
                ASR::expr_t* present_expr = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
                    al, loc, tdata_expr, ext_present_sym, ASRUtils::symbol_type(ext_present_sym), nullptr));

                Vec<ASR::call_arg_t> present_args; present_args.reserve(al, idx + 2);
                Vec<ASR::call_arg_t> absent_args; absent_args.reserve(al, idx + 2);
                for (size_t a = 0; a < fn_args.size(); a++) {
                    ASR::call_arg_t ca; ca.loc = loc; ca.m_value = fn_args[a];
                    present_args.push_back(al, ca);
                    absent_args.push_back(al, ca);
                }
                ASR::call_arg_t cur_present_arg; cur_present_arg.loc = loc; cur_present_arg.m_value = member_expr;
                present_args.push_back(al, cur_present_arg);
                ASR::call_arg_t cur_absent_arg; cur_absent_arg.loc = loc; cur_absent_arg.m_value = nullptr;
                absent_args.push_back(al, cur_absent_arg);

                ASR::stmt_t* call_present = ASRUtils::STMT(ASR::make_SubroutineCall_t(
                    al, loc, target_fn, nullptr, present_args.p, present_args.n, nullptr, false));
                ASR::stmt_t* call_absent = ASRUtils::STMT(ASR::make_SubroutineCall_t(
                    al, loc, target_fn, nullptr, absent_args.p, absent_args.n, nullptr, false));

                Vec<ASR::stmt_t*> dispatch_body; dispatch_body.reserve(al, 1);
                dispatch_body.push_back(al, b.If(present_expr, {call_present}, {call_absent}));

                Vec<char*> deps; deps.reserve(al, 1);
                deps.push_back(al, s2c(al, ASRUtils::symbol_name(target_fn)));

                std::string dispatch_name = global_scope->get_unique_name(base_name);
                ASR::symbol_t* dispatch_fn = ASR::down_cast<ASR::symbol_t>(
                    ASRUtils::make_Function_t_util(al, loc, current_scope,
                    s2c(al, dispatch_name), deps.p, deps.n, fn_args.p, fn_args.n,
                    dispatch_body.p, dispatch_body.n, nullptr, ASR::abiType::Source,
                    ASR::accessType::Public, ASR::deftypeType::Implementation,
                    nullptr, false, false, false, false, false, nullptr, 0,
                    false, false, false, nullptr));
                global_scope->add_symbol(ASRUtils::symbol_name(dispatch_fn), dispatch_fn);
                target_fn = dispatch_fn;
            }

            current_scope = saved_scope;
            return target_fn;
        }

        // Wraps an outlined body taking `type(thread_data), intent(in) :: tdata`
        // in a `bind(c)` entry taking `type(c_ptr), value :: data` for libgomp.
        ASR::symbol_t* wrap_with_cptr_entry(const Location& loc, const std::string& base_name,
                ASR::symbol_t* body_fn, const std::string& thread_data_module_name,
                const std::string& data_root_name, std::vector<ASR::symbol_t*>& module_symbols) {
            SymbolTable* global_scope = current_scope->parent;
            SymbolTable* saved_scope = current_scope;
            current_scope = al.make_new<SymbolTable>(global_scope);

            std::string unsupported_sym_name = import_all(ASR::down_cast<ASR::Module_t>(module_symbols[0]));
            LCOMPILERS_ASSERT(unsupported_sym_name == "");
            ASR::symbol_t* mod_sym = create_module(loc, thread_data_module_name);
            LCOMPILERS_ASSERT(mod_sym != nullptr && ASR::is_a<ASR::Module_t>(*mod_sym));
            unsupported_sym_name = import_all(ASR::down_cast<ASR::Module_t>(mod_sym));
            LCOMPILERS_ASSERT(unsupported_sym_name == "");

            ASRUtils::ASRBuilder b(al, loc);
            ASR::symbol_t* thread_data_sym = current_scope->get_symbol(
                data_root_name + thread_data_module_name.substr(data_root_name.size() + 7));
            ASR::expr_t* data_expr = b.Variable(current_scope,
                current_scope->get_unique_name("__lcompilers_omp_data"),
                ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified)),
                ASR::intentType::InOut, nullptr, ASR::abiType::BindC, true);
            ASR::expr_t* tdata_expr = b.Variable(current_scope,
                current_scope->get_unique_name("__lcompilers_omp_tdata"),
                ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                    ASRUtils::make_StructType_t_util(al, loc, thread_data_sym, true))),
                ASR::intentType::Local, thread_data_sym, ASR::abiType::BindC);

            Vec<ASR::stmt_t*> wrapper_body; wrapper_body.reserve(al, 2);
            wrapper_body.push_back(al, b.CPtrToPointer(data_expr, tdata_expr));
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 1);
            ASR::call_arg_t arg; arg.loc = loc; arg.m_value = tdata_expr;
            call_args.push_back(al, arg);
            wrapper_body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, body_fn, nullptr, call_args.p, call_args.n, nullptr, false)));

            Vec<ASR::expr_t*> wrapper_args; wrapper_args.reserve(al, 1);
            wrapper_args.push_back(al, data_expr);
            Vec<char*> deps; deps.reserve(al, 1);
            deps.push_back(al, s2c(al, ASRUtils::symbol_name(body_fn)));

            std::string wrapper_name = global_scope->get_unique_name(base_name);
            ASR::symbol_t* wrapper_fn = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Function_t_util(al, loc, current_scope,
                s2c(al, wrapper_name), deps.p, deps.n, wrapper_args.p, wrapper_args.n,
                wrapper_body.p, wrapper_body.n, nullptr, ASR::abiType::BindC,
                ASR::accessType::Public, ASR::deftypeType::Implementation,
                nullptr, false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr));
            global_scope->add_symbol(ASRUtils::symbol_name(wrapper_fn), wrapper_fn);
            current_scope = saved_scope;
            return wrapper_fn;
        }

        /*
            share_descriptors: the region runs before the enclosing procedure continues, so
            a pointer member that refers to the enclosing procedure's descriptor stays valid.
            A deferred task can run later; its data is copied, so it gets address and bounds.
        */
        std::pair<std::string, ASR::symbol_t*> create_thread_data_module_omp(InvolvedSymbolsCollector* c, const Location& loc, std::string data_struct_name = "thread_data", bool share_descriptors = true, bool allow_shared_descriptor_arrays = false) {
            c->deferred_execution = !share_descriptors;
            
            SymbolTable* current_scope_copy = current_scope;
            while (current_scope->parent != nullptr) {
                current_scope = current_scope->parent;
            }
            
            SetChar module_dependencies; module_dependencies.reserve(al, 1);
            std::set<std::string> added_module_deps;
            SetChar struct_dependencies; struct_dependencies.reserve(al, 0);
            std::set<std::string> added_struct_deps;
            LCompilers::LocationManager lm;
            lm.file_ends.push_back(0);
            LCompilers::LocationManager::FileLocations file;
            file.out_start.push_back(0); file.in_start.push_back(0); file.in_newlines.push_back(0);
            file.in_filename = "test"; file.current_line = 1; file.preprocessor = false; file.out_start0.push_back(0);
            file.in_start0.push_back(0); file.in_size0.push_back(0); file.interval_type0.push_back(0);
            file.in_newlines0.push_back(0);
            lm.files.push_back(file);
            std::set<std::string> empty_set;
            ASR::symbol_t* iso_c_binding = (ASR::symbol_t*)(ASRUtils::load_module(al, current_scope,
                "iso_c_binding", loc, true, empty_set, pass_options, true,
                [&](const std::string &/*msg*/, const Location &/*loc*/) { }, lm
                ));
            LCOMPILERS_ASSERT(iso_c_binding != nullptr && ASR::is_a<ASR::Module_t>(*iso_c_binding));
            std::string iso_c_dep_name = ASRUtils::symbol_name(iso_c_binding);
            module_dependencies.push_back(al, s2c(al, iso_c_dep_name));
            added_module_deps.insert(iso_c_dep_name);
            current_scope = al.make_new<SymbolTable>(current_scope);
            std::string unsupported_sym_name = import_all(ASR::down_cast<ASR::Module_t>(iso_c_binding));
            LCOMPILERS_ASSERT(unsupported_sym_name == "");

            // Create Struct
            ASRUtils::ASRBuilder b(al, loc);
            SymbolTable* parent_scope = current_scope;
            current_scope = al.make_new<SymbolTable>(parent_scope);
            std::map<std::string, std::pair<ASR::ttype_t*, ASR::expr_t*>>& involved_symbols = c->symbols;
            SetChar involved_symbols_set; involved_symbols_set.reserve(al, involved_symbols.size());
            
            for (auto it: involved_symbols) {
                ASR::ttype_t* sym_type = nullptr;
                bool is_array = ASRUtils::is_array(it.second.first);
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(ASRUtils::symbol_get_past_external(current_scope_copy->resolve_symbol(it.first)));
                bool is_shared = c->variable_accessibility[it.first] == ASR::omp_clauseType::OMPShared && !(var->m_storage == ASR::storage_typeType::Parameter);

                bool is_reference_allocatable = share_descriptors
                    && is_shared
                    && !c->private_clause_vars.count(it.first)
                    && c->private_arrays.count(it.first) == 0
                    && can_pass_by_reference(var);
                bool noncontiguous = is_array && may_be_noncontiguous_array(current_scope_copy, it.first);
                // A shared allocatable passed by reference already shares its
                // descriptor, including allocations made inside the region.
                bool is_shared_mutated_array = allow_shared_descriptor_arrays && share_descriptors
                    && !is_reference_allocatable
                    && is_array && is_shared && c->private_arrays.count(it.first) == 0
                    && c->mutated_descriptor_arrays.count(it.first) != 0
                    && can_store_descriptor_in_thread_data(var);
                // A shared program pointer array, or a local allocatable array not
                // passed by reference, also keeps its descriptor in `tdata%<name>`.
                bool shared_desc_array = share_descriptors && !is_reference_allocatable
                    && is_array && is_shared
                    && c->private_arrays.find(it.first) == c->private_arrays.end()
                    && var->m_intent != ASR::intentType::In
                    && can_store_descriptor_in_thread_data(var)
                    && (is_program_pointer_array(current_scope_copy, it.first)
                        || is_local_allocatable_array(current_scope_copy, it.first));
                bool has_nonconstant_string_elem = is_array
                    && ASR::is_a<ASR::String_t>(*ASRUtils::extract_type(var->m_type))
                    && ASRUtils::get_string_type(ASRUtils::extract_type(var->m_type))->m_physical_type
                        == ASR::string_physical_typeType::DescriptorString
                    && has_nonconstant_string_length(ASRUtils::extract_type(var->m_type));
                bool shares_descriptor = (noncontiguous && share_descriptors)
                    || is_shared_mutated_array || shared_desc_array
                    || (share_descriptors && !is_reference_allocatable && has_nonconstant_string_elem);
                if (is_shared_mutated_array || shared_desc_array) {
                    c->shared_descriptor_arrays.insert(it.first);
                }
                bool is_optional_dummy_arg = c->optional_vars.count(it.first) != 0
                    && c->private_arrays.count(it.first) == 0
                    && (is_reference_allocatable
                        || (shares_descriptor && ASRUtils::is_pointer(var->m_type)));
                if (is_optional_dummy_arg) {
                    c->optional_dummy_args.insert(it.first);
                }
                bool is_assumed_size = is_array && !shares_descriptor
                    && ASRUtils::is_assumed_size_array(var->m_type)
                    && !ASRUtils::is_character(*var->m_type);
                if (is_assumed_size) {
                    c->assumed_size_arrays.insert(it.first);
                }
                // A private array is not associated with the original in the task,
                // so the task never reaches the original's elements through the copy.
                bool is_private = c->variable_accessibility[it.first] == ASR::omp_clauseType::OMPPrivate;
                if (noncontiguous && !share_descriptors && !is_private) {
                    c->contiguity_checked_arrays.insert(it.first);
                }
                // A region that runs before the enclosing procedure continues receives
                // a non-array, non-allocatable, non-pointer derived-type variable (type
                // or class, not class(*)) by address in a CPtr member. The data module
                // imports no derived types, so a member of the variable's own type would
                // have no type declaration; by address, a polymorphic variable also keeps
                // its dynamic type. A variable listed in a private or firstprivate clause
                // gets a copy of the original. Any other one, such as an intent(in)
                // dummy argument, is shared: the region refers to the original.
                bool is_struct = share_descriptors && !is_array
                    && ASR::is_a<ASR::StructType_t>(*it.second.first)
                    && !ASRUtils::is_unlimited_polymorphic_type(it.second.first);
                if (is_struct) {
                    (c->private_clause_vars.count(it.first) ? c->struct_copies
                        : c->struct_references).insert(it.first);
                }
                // Arrays that may be non-contiguous keep their descriptor in a pointer member.
                // Shared allocatables keep a Reference to the original variable/descriptor.
                // Shared or non-constant-length scalar strings keep their descriptor in a
                // deferred-length string pointer member so that both data and length are kept.
                // Other arrays and shared/default variables use CPtr.
                // For private variables, use original type
                bool is_descriptor_string = is_descriptor_string_scalar(it.second.first)
                    && (is_shared || has_nonconstant_string_length(it.second.first));
                ASR::symbol_t* type_decl = nullptr;
                if (is_reference_allocatable) {
                    c->reference_allocatables.insert(it.first);
                    ASRUtils::ExprStmtDuplicator duplicator(al);
                    ASR::ttype_t* dup_type = duplicator.duplicate_ttype(var->m_type);
                    ASR::ttype_t* arr_past = ASRUtils::type_get_past_allocatable_pointer(dup_type);
                    if (ASR::is_a<ASR::Array_t>(*arr_past)
                            && ASR::down_cast<ASR::Array_t>(arr_past)->m_physical_type
                                == ASR::array_physical_typeType::DescriptorArray) {
                        ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(arr_past);
                        for (size_t i = 0; i < arr->n_dims; i++) {
                            arr->m_dims[i].m_start = nullptr;
                            arr->m_dims[i].m_length = nullptr;
                        }
                    }
                    ASR::ttype_t* elem = ASRUtils::extract_type(dup_type);
                    if (ASR::is_a<ASR::StructType_t>(*elem)) {
                        if (ASRUtils::is_unlimited_polymorphic_type(elem)) {
                            type_decl = outline_type_declaration(var->m_type_declaration, parent_scope);
                        } else {
                            type_decl = import_struct_to_scope(loc, parent_scope,
                                var->m_type_declaration, &module_dependencies, &added_module_deps);
                        }
                        if (type_decl != nullptr
                                && added_struct_deps.insert(ASRUtils::symbol_name(type_decl)).second) {
                            struct_dependencies.push_back(al, s2c(al, ASRUtils::symbol_name(type_decl)));
                        }
                    }
                    sym_type = ASRUtils::TYPE(ASR::make_Reference_t(al, loc, dup_type));
                } else if (shares_descriptor) {
                    sym_type = descriptor_pointer_type(var->m_type);
                    ASR::ttype_t* elem = ASRUtils::extract_type(sym_type);
                    if (ASR::is_a<ASR::StructType_t>(*elem)) {
                        type_decl = import_struct_to_scope(loc, parent_scope,
                            var->m_type_declaration, &module_dependencies, &added_module_deps);
                        if (type_decl != nullptr
                                && added_struct_deps.insert(ASRUtils::symbol_name(type_decl)).second) {
                            struct_dependencies.push_back(al, s2c(al, ASRUtils::symbol_name(type_decl)));
                        }
                    }
                    c->descriptor_arrays.insert(it.first);
                } else if (is_descriptor_string) {
                    sym_type = descriptor_string_pointer_type(it.second.first);
                    c->descriptor_strings.insert(it.first);
                } else if (is_array || is_shared || is_struct
                        || is_struct_pointer(it.second.first)) {
                    sym_type = b.CPtr();
                } else {
                    sym_type = it.second.first;
                }

                // A procedure variable passed by value keeps its interface.
                if (!is_reference_allocatable && !is_array && !is_shared && var->m_type_declaration &&
                        ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_pointer(sym_type))) {
                    type_decl = import_procedure_declaration(al, program_procedure_copies,
                        parent_scope,
                        var->m_type_declaration);
                    if (failed()) {
                        current_scope = current_scope_copy;
                        return {"", nullptr};
                    }
                }
                b.VariableDeclaration(current_scope, it.first, sym_type, ASR::intentType::Local,
                    type_decl);

                if (is_array && !shares_descriptor && !is_reference_allocatable) {
                    // Add lbound and ubound variables for arrays
                    ASR::Array_t* arr_type = ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_pointer(it.second.first)));
                    if (pass_options.fast && !is_assumed_size && !c->private_arrays.count(it.first)
                            && ASR::is_a<ASR::Array_t>(*var->m_type)) {
                        auto *decl = ASR::down_cast<ASR::Array_t>(var->m_type);
                        if ((decl->m_physical_type == ASR::array_physical_typeType::PointerArray
                                || decl->m_physical_type == ASR::array_physical_typeType::FixedSizeArray)
                                && std::all_of(decl->m_dims, decl->m_dims + decl->n_dims,
                                    [](const ASR::dimension_t &dim) {
                                        int64_t lb;
                                        return dim.m_start && ASRUtils::extract_value(dim.m_start, lb) && lb == 1;
                                    })) {
                            c->unit_lower_bounds.insert(it.first);
                        }
                    }
                    for (size_t i = 0; i < arr_type->n_dims; i++) {
                        if (!c->unit_lower_bounds.count(it.first)) {
                            std::string lbound_name = "lbound_" + it.first + "_" + std::to_string(i);
                            b.VariableDeclaration(current_scope, lbound_name, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), ASR::intentType::Local);
                            involved_symbols_set.push_back(al, s2c(al, lbound_name));
                        }
                        if (!(is_assumed_size && i + 1 == arr_type->n_dims)) {
                            std::string ubound_name = "ubound_" + it.first + "_" + std::to_string(i);
                            b.VariableDeclaration(current_scope, ubound_name, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), ASR::intentType::Local);
                            involved_symbols_set.push_back(al, s2c(al, ubound_name));
                        }
                    }
                }
                involved_symbols_set.push_back(al, s2c(al, it.first));
                if (is_optional_dummy_arg) {
                    std::string present_name = current_scope->get_unique_name("present_" + it.first);
                    b.VariableDeclaration(current_scope, present_name,
                        ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), ASR::intentType::Local);
                    involved_symbols_set.push_back(al, s2c(al, present_name));
                    c->optional_present_members[it.first] = present_name;
                }
            }
            
            std::string thread_data_module_name = parent_scope->parent->get_unique_name(data_struct_name + "_module");
            std::string suffix = thread_data_module_name.substr(data_struct_name.size()+7);
            std::string thread_data_name = data_struct_name + suffix;
            
            ASR::symbol_t* thread_data_struct = ASR::down_cast<ASR::symbol_t>(ASR::make_Struct_t(al, loc,
                current_scope, s2c(al, thread_data_name), nullptr, struct_dependencies.p, struct_dependencies.n, involved_symbols_set.p, involved_symbols_set.n, nullptr, 0, ASR::abiType::Source,
                ASR::accessType::Public, false, false, false, nullptr, 0, nullptr, nullptr, nullptr, 0, nullptr));
            ASR::ttype_t* struct_type = ASRUtils::make_StructType_t_util(al, loc, thread_data_struct, true);
            ASR::Struct_t* struct_ = ASR::down_cast<ASR::Struct_t>(thread_data_struct);
            struct_->m_struct_signature = struct_type;
            thread_data_struct = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)struct_);
            current_scope->parent->add_symbol(thread_data_name, thread_data_struct);
            current_scope = parent_scope;
            
            ASR::symbol_t* thread_data_module = ASR::down_cast<ASR::symbol_t>(ASR::make_Module_t(al, loc,
                                                current_scope, s2c(al, thread_data_module_name), nullptr,
                                                module_dependencies.p, module_dependencies.n, false, false, false, false, nullptr));
            current_scope->parent->add_symbol(thread_data_module_name, thread_data_module);
            current_scope = current_scope_copy;
            return {thread_data_module_name, thread_data_struct};
        }

        void unpack_data_from_thread_data_omp(const LCompilers::Location &loc, std::string thread_data_module_name, ASR::expr_t* tdata_expr, Vec<ASR::stmt_t*> &body, InvolvedSymbolsCollector* c, std::string data_root_name="thread_data") {
            
            ASR::symbol_t* thread_data_sym = current_scope->get_symbol(data_root_name + thread_data_module_name.substr(data_root_name.size() + 7));
            ASR::symbol_t* thread_data_ext_sym = ASRUtils::symbol_get_past_external(thread_data_sym);
            ASRUtils::ASRBuilder b(al, loc);
            
            // Add external symbols to struct members
            SymbolTable* thread_data_symtab = ASRUtils::symbol_symtab(thread_data_ext_sym);
            std::map<std::string, std::pair<ASR::ttype_t*, ASR::expr_t*>> &involved_symbols = c->symbols;
            for (auto it: involved_symbols) {
                if (c->optional_vars.count(it.first)) {
                    ASR::symbol_t* local_sym = current_scope->get_symbol(it.first);
                    if (local_sym != nullptr) {
                        outlined_optional_vars.insert(local_sym);
                    }
                }
                if (c->reference_allocatables.count(it.first) || c->optional_dummy_args.count(it.first)) {
                    continue;
                }
                std::string sym_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + it.first;
                ASR::symbol_t* sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                    current_scope, s2c(al, sym_name), thread_data_symtab->resolve_symbol(it.first), ASRUtils::symbol_name(thread_data_sym), nullptr, 0,
                    s2c(al, it.first), ASR::accessType::Public));
                current_scope->add_symbol(sym_name, sym);

                ASR::ttype_t* sym_type = it.second.first;
                bool is_array = ASRUtils::is_array(sym_type);
                bool is_shared = c->variable_accessibility[it.first] == ASR::omp_clauseType::OMPShared;
                
                if (c->passes_struct_address(it.first)) {
                    // call c_f_pointer(tdata%<sym>, original_<sym>)
                    // <sym> => original_<sym>                       ! shared
                    // allocate(copy_<sym>, source=original_<sym>)   ! private or firstprivate
                    // <sym> => copy_<sym>
                    // call c_f_pointer(c_null_ptr, original_<sym>)
                    // `<sym>` is a pointer, so that a nested region passes it on like
                    // any other. A class pointer owns its {vptr, data} wrapper, but
                    // `original_<sym>` holds the one of the original: it is
                    // disassociated without freeing it.
                    ASR::symbol_t* var_sym_local = current_scope->get_symbol(it.first);
                    ASR::expr_t* var = b.Var(var_sym_local);
                    ASR::symbol_t* declaration = ASRUtils::get_struct_sym_from_struct_expr(var);
                    ASR::expr_t* original = b.Variable(current_scope,
                        current_scope->get_unique_name("original_" + it.first),
                        ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, sym_type)), ASR::intentType::Local,
                        declaration, ASR::abiType::BindC);
                    ASR::symbol_t* original_sym = ASR::down_cast<ASR::Var_t>(original)->m_v;
                    auto make_tdata_member = [&]() {
                        return ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                            sym, ASRUtils::symbol_type(sym), nullptr));
                    };
                    std::vector<ASR::stmt_t*> unpack_struct;
                    unpack_struct.push_back(b.CPtrToPointer(make_tdata_member(), b.Var(original_sym), nullptr));
                    ASR::symbol_t* target_sym = original_sym;
                    if (c->struct_copies.count(it.first)) {
                        ASR::expr_t* copy_expr = b.Variable(current_scope,
                            current_scope->get_unique_name("copy_" + it.first),
                            ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc, sym_type)),
                            ASR::intentType::Local, declaration, ASR::abiType::BindC);
                        target_sym = ASR::down_cast<ASR::Var_t>(copy_expr)->m_v;
                        unpack_struct.push_back(b.Allocate(b.Var(target_sym), nullptr, 0, nullptr, b.Var(original_sym)));
                    }
                    unpack_struct.push_back(ASRUtils::STMT(ASR::make_Associate_t(al, loc, b.Var(var_sym_local), b.Var(target_sym),
                        ASR::pointer_bounds_formType::NoPointerBounds)));
                    unpack_struct.push_back(b.CPtrToPointer(ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                        al, loc, b.CPtr(), nullptr)), b.Var(original_sym), nullptr));
                    if (c->optional_vars.count(it.first)) {
                        ASR::expr_t* is_present_ptr = ASRUtils::EXPR(ASR::make_PointerAssociated_t(al, loc,
                            make_tdata_member(), nullptr, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
                        ASR::expr_t* null_struct = ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                            al, loc, ASRUtils::symbol_type(var_sym_local), b.Var(var_sym_local)));
                        body.push_back(al, b.If(is_present_ptr, unpack_struct, {
                            ASRUtils::STMT(ASRUtils::make_Associate_t_util(al, loc, b.Var(var_sym_local), null_struct))
                        }));
                    } else {
                        for (auto* s : unpack_struct) body.push_back(al, s);
                    }
                    continue;
                }
                // Handle private non-array variables (direct value assignment)
                if (!is_array && !is_shared && !c->descriptor_strings.count(it.first)
                        && !is_struct_pointer(sym_type)) {
                    ASR::expr_t* local_var = b.Var(current_scope->get_symbol(it.first));
                    ASR::expr_t* member = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                        sym, ASRUtils::symbol_type(sym), nullptr));
                    if (ASRUtils::is_allocatable(sym_type)) {
                        bool copy_data = !c->explicit_private_vars.count(it.first);
                        body.push_back(al, copy_allocatable_scalar(
                            local_var, member, sym_type, copy_data, loc));
                    } else {
                        body.push_back(al, copy_value(local_var, member));
                    }
                }
            }

            // Process arrays and shared variables (both use CPtr approach)
            for (auto it: involved_symbols) {
                if (c->optional_vars.count(it.first)) {
                    ASR::symbol_t* local_sym = current_scope->get_symbol(it.first);
                    if (local_sym != nullptr) {
                        outlined_optional_vars.insert(local_sym);
                    }
                }
                if (c->reference_allocatables.count(it.first) || c->optional_dummy_args.count(it.first)) {
                    continue;
                }
                std::string sym_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + it.first;
                ASR::symbol_t* sym = current_scope->get_symbol(sym_name);

                ASR::ttype_t* sym_type = it.second.first;
                bool is_array = ASRUtils::is_array(sym_type);
                bool is_shared = c->variable_accessibility[it.first] == ASR::omp_clauseType::OMPShared
                    && !c->passes_struct_address(it.first);

                if (is_array && c->descriptor_arrays.count(it.first)) {
                    if (c->shared_descriptor_arrays.count(it.first)) {
                        // Accessed directly via tdata%<sym> in the outlined body so
                        // descriptor mutations (e.g. allocate in single) are shared.
                        ASR::symbol_t* tdata_sym = ASR::down_cast<ASR::Var_t>(tdata_expr)->m_v;
                        program_procedure_copies.shared_descriptor_members[current_scope][it.first] = {tdata_sym, sym};
                        continue;
                    }
                    ASR::expr_t* descriptor = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                        sym, ASRUtils::symbol_type(sym), nullptr));
                    auto private_array = c->private_arrays.find(it.first);
                    if (private_array == c->private_arrays.end()) {
                        // <sym> => tdata%<sym>
                        body.push_back(al, ASRUtils::STMT(ASR::make_Associate_t(al, loc,
                            b.Var(current_scope->get_symbol(it.first)), descriptor, ASR::pointer_bounds_formType::NoPointerBounds)));
                        continue;
                    }
                    // A private copy exists only if the original is associated, which an
                    // array the pass turned into a pointer may not be, and then has the
                    // bounds of the original, which may have strides:
                    // original_<sym> => tdata%<sym>
                    // if (associated(original_<sym>)) then
                    //     allocate(<sym>(lbound(original_<sym>):ubound(original_<sym>)))
                    //     <sym> = original_<sym>    ! firstprivate
                    // end if
                    ASR::symbol_t* declaration = involved_type_declaration(it.second.second);
                    if (failed()) return;
                    declaration = outline_type_declaration(declaration, current_scope);
                    ASR::expr_t* original = b.Variable(current_scope,
                        current_scope->get_unique_name("original_" + it.first), ASRUtils::expr_type(descriptor),
                        ASR::intentType::Local, declaration, ASR::abiType::BindC);
                    body.push_back(al, ASRUtils::STMT(ASR::make_Associate_t(al, loc, original, descriptor, ASR::pointer_bounds_formType::NoPointerBounds)));
                    ASR::expr_t* copy = b.Var(current_scope->get_symbol(it.first));
                    size_t n_dims = ASRUtils::extract_n_dims_from_ttype(sym_type);
                    Vec<ASR::dimension_t> dims; dims.reserve(al, n_dims);
                    for (size_t i = 0; i < n_dims; i++) {
                        ASR::dimension_t dim;
                        dim.loc = loc;
                        dim.m_start = b.ArrayLBound(original, i + 1);
                        dim.m_length = b.ArraySize(original, b.i32(i + 1), ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)));
                        dims.push_back(al, dim);
                    }
                    ASR::expr_t* str_len = nullptr;
                    ASR::ttype_t* copy_elem = ASRUtils::extract_type(ASRUtils::expr_type(copy));
                    if (ASR::is_a<ASR::String_t>(*copy_elem) && has_nonconstant_string_length(copy_elem)) {
                        str_len = ASRUtils::EXPR(ASR::make_StringLen_t(
                            al, loc, original, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr));
                    }
                    std::vector<ASR::stmt_t*> allocate_copy = {b.Allocate(copy, dims.p, dims.n, str_len)};
                    if (private_array->second == ASR::omp_clauseType::OMPFirstPrivate) {
                        allocate_copy.push_back(b.Assignment(copy, original));
                    } else if (private_array->second == ASR::omp_clauseType::OMPReduction) {
                        c->reduction_original_arrays[it.first] = original;
                    }
                    ASR::expr_t* is_associated = ASRUtils::EXPR(ASR::make_PointerAssociated_t(al, loc,
                        original, nullptr, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
                    body.push_back(al, b.If(is_associated, allocate_copy, {}));
                } else if (is_array && c->assumed_size_arrays.count(it.first)) {
                    ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_allocatable_pointer(sym_type));
                    auto& lb_vars = c->assumed_size_lbounds[it.first];
                    auto& sz_vars = c->assumed_size_sizes[it.first];
                    for (size_t i = 0; i < array_type->n_dims; i++) {
                        std::string lbound_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_lbound_" + it.first + "_" + std::to_string(i);
                        ASR::symbol_t* lbound_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                            current_scope, s2c(al, lbound_name), thread_data_symtab->resolve_symbol("lbound_" + it.first + "_" + std::to_string(i)), ASRUtils::symbol_name(thread_data_sym), nullptr, 0,
                            s2c(al, "lbound_" + it.first + "_" + std::to_string(i)), ASR::accessType::Public));
                        current_scope->add_symbol(lbound_name, lbound_sym);
                        ASR::expr_t* lbound = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                            lbound_sym, ASRUtils::symbol_type(lbound_sym), nullptr));
                        body.push_back(al, b.Assignment(lb_vars[i], lbound));

                        if (i + 1 < array_type->n_dims) {
                            std::string ubound_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_ubound_" + it.first + "_" + std::to_string(i);
                            ASR::symbol_t* ubound_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                                current_scope, s2c(al, ubound_name), thread_data_symtab->resolve_symbol("ubound_" + it.first + "_" + std::to_string(i)), ASRUtils::symbol_name(thread_data_sym), nullptr, 0,
                                s2c(al, "ubound_" + it.first + "_" + std::to_string(i)), ASR::accessType::Public));
                            current_scope->add_symbol(ubound_name, ubound_sym);
                            ASR::expr_t* ubound = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                                ubound_sym, ASRUtils::symbol_type(ubound_sym), nullptr));
                            body.push_back(al, b.Assignment(sz_vars[i], b.Add(b.Sub(ubound, lb_vars[i]), b.i32(1))));
                        }
                    }
                    ASR::expr_t* original_data = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                        sym, ASRUtils::symbol_type(sym), nullptr));
                    body.push_back(al, b.CPtrToPointer(
                        original_data,
                        b.Var(current_scope->get_symbol(it.first)),
                        nullptr
                    ));
                } else if (is_array) {
                    // Handle arrays (existing logic)
                    ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_allocatable_pointer(sym_type));
                    Vec<ASR::expr_t*> size_args; size_args.reserve(al, array_type->n_dims);
                    Vec<ASR::expr_t*> lbounds; lbounds.reserve(al, array_type->n_dims);
                    
                    for (size_t i = 0; i < array_type->n_dims; i++) {
                        std::string ubound_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_ubound_" + it.first + "_" + std::to_string(i);
                        ASR::symbol_t* ubound_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                            current_scope, s2c(al, ubound_name), thread_data_symtab->resolve_symbol("ubound_" + it.first + "_" + std::to_string(i)), ASRUtils::symbol_name(thread_data_sym), nullptr, 0,
                            s2c(al, "ubound_" + it.first + "_" + std::to_string(i)), ASR::accessType::Public));
                        current_scope->add_symbol(ubound_name, ubound_sym);
                        ASR::expr_t* ubound = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                            ubound_sym, ASRUtils::symbol_type(ubound_sym), nullptr));
                        if (c->unit_lower_bounds.count(it.first)) {
                            size_args.push_back(al, ubound);
                            continue;
                        }

                        std::string lbound_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_lbound_" + it.first + "_" + std::to_string(i);
                        ASR::symbol_t* lbound_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                            current_scope, s2c(al, lbound_name), thread_data_symtab->resolve_symbol("lbound_" + it.first + "_" + std::to_string(i)), ASRUtils::symbol_name(thread_data_sym), nullptr, 0,
                            s2c(al, "lbound_" + it.first + "_" + std::to_string(i)), ASR::accessType::Public));
                        current_scope->add_symbol(lbound_name, lbound_sym);
                        ASR::expr_t* lbound = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                            lbound_sym, ASRUtils::symbol_type(lbound_sym), nullptr));
                        size_args.push_back(al, b.Add(b.Sub(ubound, lbound), b.i32(1)));
                        lbounds.push_back(al, lbound);
                    }
                    
                    ASR::expr_t* shape = ASRUtils::EXPR(ASRUtils::make_ArrayConstructor_t_util(al, loc,
                        size_args.p, size_args.n, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), ASR::arraystorageType::ColMajor));
                    ASR::expr_t* lbounds_constructor = lbounds.n == 0 ? nullptr : ASRUtils::EXPR(ASRUtils::make_ArrayConstructor_t_util(al, loc,
                        lbounds.p, lbounds.n, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), ASR::arraystorageType::ColMajor));
                    ASR::expr_t* original_data = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                        sym, ASRUtils::symbol_type(sym), nullptr));

                    auto private_array = c->private_arrays.find(it.first);
                    if (private_array == c->private_arrays.end()) {
                        ASR::symbol_t* arr_sym = current_scope->get_symbol(it.first);
                        std::vector<ASR::stmt_t*> unpack_arr;
                        if (ASRUtils::is_class_type(ASRUtils::extract_type(sym_type))) {
                            // A polymorphic array pointer owns its {vptr, data*}
                            // wrapper, so aliasing tdata%<sym> directly via
                            // c_f_pointer would free the caller's wrapper on
                            // scope exit. Associate through a temporary pointer
                            // and clear it without freeing.
                            ASR::expr_t* arr_var = b.Var(arr_sym);
                            ASR::symbol_t* declaration = ASRUtils::get_struct_sym_from_struct_expr(arr_var);
                            ASR::expr_t* original = b.Variable(current_scope,
                                current_scope->get_unique_name("original_" + it.first),
                                ASRUtils::duplicate_type(al, ASRUtils::symbol_type(arr_sym)),
                                ASR::intentType::Local, declaration, ASR::abiType::BindC);
                            ASR::symbol_t* original_sym = ASR::down_cast<ASR::Var_t>(original)->m_v;
                            ASRUtils::ExprStmtDuplicator dup(al);
                            ASR::expr_t* shape_copy = dup.duplicate_expr(shape);
                            ASR::expr_t* lbounds_copy = lbounds_constructor
                                ? dup.duplicate_expr(lbounds_constructor) : nullptr;
                            unpack_arr.push_back(b.CPtrToPointer(
                                original_data, b.Var(original_sym), shape, lbounds_constructor));
                            unpack_arr.push_back(ASRUtils::STMT(ASR::make_Associate_t(
                                al, loc, b.Var(arr_sym), b.Var(original_sym),
                                ASR::pointer_bounds_formType::NoPointerBounds)));
                            unpack_arr.push_back(b.CPtrToPointer(
                                ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                                    al, loc, b.CPtr(), nullptr)),
                                b.Var(original_sym), shape_copy, lbounds_copy));
                        } else {
                            // call c_f_pointer(tdata%<sym>, <sym>, [ubound-lbound+1])
                            unpack_arr.push_back(b.CPtrToPointer(
                                original_data,
                                b.Var(arr_sym),
                                shape,
                                lbounds_constructor
                            ));
                        }
                        if (c->optional_vars.count(it.first)) {
                            ASR::expr_t* assoc_arg = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                                sym, ASRUtils::symbol_type(sym), nullptr));
                            ASR::expr_t* is_present_ptr = ASRUtils::EXPR(ASR::make_PointerAssociated_t(al, loc,
                                assoc_arg, nullptr, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
                            ASR::expr_t* null_arr = ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                                al, loc, ASRUtils::symbol_type(arr_sym), b.Var(arr_sym)));
                            body.push_back(al, b.If(is_present_ptr, unpack_arr, {
                                ASRUtils::STMT(ASRUtils::make_Associate_t_util(al, loc, b.Var(arr_sym), null_arr))
                            }));
                        } else {
                            for (ASR::stmt_t* s : unpack_arr) {
                                body.push_back(al, s);
                            }
                        }
                        continue;
                    }

                    // A private copy exists only if the original array is
                    // allocated, and then has the bounds of the original:
                    // if (c_associated(tdata%<sym>)) then
                    //     allocate(<sym>(lbound:ubound))
                    //     call c_f_pointer(tdata%<sym>, original_<sym>, [ubound-lbound+1], [lbound])  ! firstprivate
                    //     <sym> = original_<sym>                                                    ! firstprivate
                    // end if
                    ASR::expr_t* copy = b.Var(current_scope->get_symbol(it.first));
                    Vec<ASR::dimension_t> dims; dims.reserve(al, array_type->n_dims);
                    for (size_t i = 0; i < array_type->n_dims; i++) {
                        ASR::dimension_t dim;
                        dim.loc = loc;
                        dim.m_start = lbounds[i];
                        dim.m_length = size_args[i];
                        dims.push_back(al, dim);
                    }
                    std::vector<ASR::stmt_t*> allocate_copy = {b.Allocate(copy, dims.p, dims.n)};
                    if (private_array->second == ASR::omp_clauseType::OMPFirstPrivate
                            || private_array->second == ASR::omp_clauseType::OMPReduction) {
                        ASR::symbol_t* declaration = involved_type_declaration(it.second.second);
                        if (failed()) return;
                        declaration = outline_type_declaration(declaration, current_scope);
                        ASR::ttype_t* original_type = ASR::is_a<ASR::Pointer_t>(*sym_type)
                            ? sym_type : descriptor_pointer_type(sym_type);
                        ASR::expr_t* original = b.Variable(current_scope,
                            current_scope->get_unique_name("original_" + it.first), original_type,
                            ASR::intentType::Local, declaration,
                            ASR::abiType::BindC);
                        allocate_copy.push_back(b.CPtrToPointer(original_data, original, shape, lbounds_constructor));
                        if (private_array->second == ASR::omp_clauseType::OMPFirstPrivate) {
                            allocate_copy.push_back(b.Assignment(copy, original));
                        } else {
                            c->reduction_original_arrays[it.first] = original;
                        }
                    }
                    ASR::expr_t* is_allocated = ASRUtils::EXPR(ASR::make_PointerAssociated_t(al, loc,
                        original_data, nullptr, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
                    body.push_back(al, b.If(is_allocated, allocate_copy, {}));
                } else if (c->descriptor_strings.count(it.first)) {
                    ASR::expr_t* descriptor = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                        sym, ASRUtils::symbol_type(sym), nullptr));
                    auto private_str = c->private_strings.find(it.first);
                    if (private_str == c->private_strings.end()) {
                        body.push_back(al, ASRUtils::STMT(ASR::make_Associate_t(al, loc,
                            b.Var(current_scope->get_symbol(it.first)), descriptor,
                            ASR::pointer_bounds_formType::NoPointerBounds)));
                    } else {
                        ASR::expr_t* copy = b.Var(current_scope->get_symbol(it.first));
                        ASR::expr_t* str_len = ASRUtils::EXPR(ASR::make_StringLen_t(
                            al, loc, descriptor, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr));
                        std::vector<ASR::stmt_t*> allocate_copy = {b.Allocate(copy, nullptr, 0, str_len)};
                        if (private_str->second == ASR::omp_clauseType::OMPFirstPrivate) {
                            allocate_copy.push_back(b.Assignment(copy, descriptor));
                        }
                        ASR::expr_t* is_associated = ASRUtils::EXPR(ASR::make_PointerAssociated_t(al, loc,
                            descriptor, nullptr, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
                        body.push_back(al, b.If(is_associated, allocate_copy, {}));
                    }
                } else if (!is_shared && is_polymorphic_struct_pointer(sym_type)) {
                    if (c->explicit_private_vars.count(it.first)) {
                        // Explicit private polymorphic pointer starts disassociated;
                        // each thread allocates its own heap wrapper on first association.
                    } else if (c->deferred_execution) {
                        // Deferred tasks own the per-task snapshot heap wrapper
                        // created at pack time; bind it directly so the task's
                        // local finalizer frees it once on exit.
                        body.push_back(al, b.CPtrToPointer(
                            ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                                sym, ASRUtils::symbol_type(sym), nullptr)),
                            b.Var(current_scope->get_symbol(it.first)),
                            nullptr));
                    } else {
                        // A local polymorphic pointer owns its heap {vptr, data}
                        // wrapper, so aliasing tdata%<sym> directly via c_f_pointer
                        // would make threads race on and double-free the outer
                        // wrapper. Associate through a temporary pointer and
                        // disassociate it without freeing.
                        ASR::symbol_t* var_sym_local = current_scope->get_symbol(it.first);
                        ASR::expr_t* var = b.Var(var_sym_local);
                        ASR::symbol_t* declaration = ASRUtils::get_struct_sym_from_struct_expr(var);
                        ASR::expr_t* original = b.Variable(current_scope,
                            current_scope->get_unique_name("original_" + it.first),
                            ASRUtils::duplicate_type(al, sym_type), ASR::intentType::Local,
                            declaration, ASR::abiType::BindC);
                        ASR::symbol_t* original_sym = ASR::down_cast<ASR::Var_t>(original)->m_v;
                        body.push_back(al, b.CPtrToPointer(
                            ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                                sym, ASRUtils::symbol_type(sym), nullptr)),
                            b.Var(original_sym), nullptr));
                        body.push_back(al, ASRUtils::STMT(ASR::make_Associate_t(al, loc,
                            b.Var(var_sym_local), b.Var(original_sym),
                            ASR::pointer_bounds_formType::NoPointerBounds)));
                        body.push_back(al, b.CPtrToPointer(
                            ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                                al, loc, b.CPtr(), nullptr)),
                            b.Var(original_sym), nullptr));
                    }
                } else if (is_shared || is_struct_pointer(sym_type)) {
                    // Handle shared non-array variables and derived-type scalar
                    // pointers using CPtr approach
                    // call c_f_pointer(tdata%<sym>, temp_ptr)
                    body.push_back(al, b.CPtrToPointer(
                        ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr,
                        sym, ASRUtils::symbol_type(sym), nullptr)),
                        b.Var(current_scope->get_symbol(it.first)),
                        nullptr  // No shape needed for scalars
                    ));
                }
            }
        }

        void pack_data_to_thread_data_omp(const LCompilers::Location &loc, SymbolTable* current_scope, std::pair<std::string, ASR::symbol_t*> thread_data_module, ASR::expr_t* data_expr, std::vector<std::string>& array_variables,  InvolvedSymbolsCollector* c) {

            ASRUtils::ASRBuilder b(al, loc);
            std::map<std::string, std::pair<ASR::ttype_t*, ASR::expr_t*>> &involved_symbols = c->symbols;

            // Process arrays first (existing logic with some modifications)
            for (auto it: involved_symbols) {
                if (c->reference_allocatables.count(it.first)) {
                    continue;
                }
                ASR::ttype_t* sym_type = it.second.first;
                if (ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_pointer(sym_type))) {
                    continue;
                }
                ASR::symbol_t* scope_sym = current_scope->resolve_symbol(it.first);
                if (scope_sym != nullptr && ASRUtils::is_array(sym_type)) {
                    ASR::ttype_t* scope_type = ASRUtils::symbol_type(scope_sym);
                    if (ASR::is_a<ASR::Pointer_t>(*scope_type) && ASRUtils::is_array(scope_type)) {
                        /*
                            A region nested in an outlined function still refers to the
                            original dummy argument, which keeps its type. The outlined
                            function declares that array as a pointer, use its type.
                        */
                        sym_type = scope_type;
                        involved_symbols[it.first].first = scope_type;
                    }
                }
                if (c->assumed_size_arrays.count(it.first)) {
                    ASR::Variable_t* array_variable = ASR::down_cast<ASR::Variable_t>(
                        ASRUtils::symbol_get_past_external(current_scope->resolve_symbol(it.first)));
                    ASR::Array_t* orig_arr = ASR::down_cast<ASR::Array_t>(
                        ASRUtils::type_get_past_allocatable_pointer(array_variable->m_type));
                    array_variable->m_type = ASRUtils::duplicate_type(al, array_variable->m_type,
                        nullptr, orig_arr->m_physical_type, true);
                    continue;
                }
                if (c->descriptor_arrays.count(it.first) && !c->shared_descriptor_arrays.count(it.first)) {
                    // The region associates its own pointer with the array's descriptor
                    if (ASR::is_a<ASR::Pointer_t>(*sym_type)) {
                        array_variables.push_back(it.first);
                    } else {
                        ASR::Variable_t* array_variable = ASR::down_cast<ASR::Variable_t>(
                            ASRUtils::symbol_get_past_external(current_scope->resolve_symbol(it.first)));
                        ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(
                            ASRUtils::type_get_past_allocatable(sym_type));
                        array_variable->m_type = ASRUtils::duplicate_type(al, array_variable->m_type,
                            nullptr, array_type->m_physical_type, true);
                        involved_symbols[it.first].first = descriptor_pointer_type(sym_type);
                    }
                    continue;
                } else if (ASR::is_a<ASR::Pointer_t>(*sym_type) && ASRUtils::is_array(sym_type)) {
                    array_variables.push_back(it.first);
                    continue;
                } else if (ASR::is_a<ASR::Array_t>(*ASRUtils::type_get_past_allocatable(sym_type))) {
                    ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_allocatable(sym_type));
                    ASR::ttype_t* array_pointer_type = descriptor_pointer_type(sym_type);
                    /*
                        Keep the array variable in the enclosing scope as it is
                        (whether it is a dummy argument, host/use-associated array,
                        or local fixed-size/automatic/allocatable array). Its storage
                        is contiguous, so the outlined region receives its data
                        address and bounds and associates its own pointer with them.
                        The region's statements move to the outlined function, which
                        replaces their variables in place, also in the dimensions of
                        expression types that share the array's declared type. Give
                        the declaration a type of its own, so that its dimensions keep
                        referring to variables of its own scope.
                    */
                    ASR::Variable_t* array_variable = ASR::down_cast<ASR::Variable_t>(
                        ASRUtils::symbol_get_past_external(current_scope->resolve_symbol(it.first)));
                    array_variable->m_type = ASRUtils::duplicate_type(al, array_variable->m_type,
                        nullptr, array_type->m_physical_type, true);
                    if (ASR::is_a<ASR::Allocatable_t>(*sym_type) && c->private_arrays.count(it.first)) {
                        ASRUtils::ExprStmtDuplicator duplicator(al);
                        involved_symbols[it.first].first = duplicator.duplicate_ttype(sym_type);
                    } else {
                        involved_symbols[it.first].first = array_pointer_type;
                    }
                    continue;
                }
            }

            // Add external symbols to struct members
            ASR::symbol_t* thread_data_sym = thread_data_module.second;
            SymbolTable* thread_data_symtab = ASRUtils::symbol_symtab(thread_data_sym);

            // Bind all Reference members first so the frame is fully bound
            // before any other member of data_expr is accessed.
            for (auto it: involved_symbols) {
                if (!c->reference_allocatables.count(it.first)) {
                    continue;
                }
                std::string sym_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + it.first;
                ASR::symbol_t* sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                    current_scope, s2c(al, sym_name), thread_data_symtab->resolve_symbol(it.first), ASRUtils::symbol_name(thread_data_sym), nullptr, 0,
                    s2c(al, it.first), ASR::accessType::Public));
                current_scope->add_symbol(sym_name, sym);

                ASR::Variable_t* member_var = ASR::down_cast<ASR::Variable_t>(
                    ASRUtils::symbol_get_past_external(sym));
                ASRUtils::ExprStmtDuplicator duplicator(al);
                ASR::ttype_t* referenced_type = duplicator.duplicate_ttype(
                    ASR::down_cast<ASR::Reference_t>(member_var->m_type)->m_type);
                ASR::expr_t* member_ref = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
                    al, loc, data_expr, sym, referenced_type, nullptr));
                ASR::symbol_t* resolved_sym = current_scope->resolve_symbol(it.first);
                ASR::expr_t* var_ref = nullptr;
                if (ASR::is_a<ASR::Variable_t>(*resolved_sym) && ASRUtils::is_host_associated(
                        *ASR::down_cast<ASR::Variable_t>(resolved_sym))) {
                    var_ref = duplicator.duplicate_expr(
                        ASR::down_cast<ASR::Variable_t>(resolved_sym)->m_symbolic_value);
                } else {
                    var_ref = b.Var(resolved_sym);
                }
                scope_frame_bindings[current_scope].push_back(ASRUtils::STMT(ASR::make_BindReference_t(
                    al, loc, member_ref, var_ref)));
            }

            for (const auto& opt_it : c->optional_present_members) {
                const std::string& var_name = opt_it.first;
                const std::string& present_member_name = opt_it.second;
                std::string ext_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + present_member_name;
                ASR::symbol_t* present_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                    current_scope, s2c(al, ext_name), thread_data_symtab->resolve_symbol(present_member_name),
                    ASRUtils::symbol_name(thread_data_sym), nullptr, 0,
                    s2c(al, present_member_name), ASR::accessType::Public));
                current_scope->add_symbol(ext_name, present_sym);
                ASR::symbol_t* orig_sym = current_scope->resolve_symbol(var_name);
                ASR::expr_t* member_expr = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
                    al, loc, data_expr, present_sym, ASRUtils::symbol_type(present_sym), nullptr));
                nested_lowered_body.push_back(b.Assignment(member_expr, make_present_expr(loc, orig_sym)));
            }
            
            for (auto it: involved_symbols) {
                if (c->reference_allocatables.count(it.first)) {
                    continue;
                }
                std::string sym_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + it.first;
                ASR::symbol_t* sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                    current_scope, s2c(al, sym_name), thread_data_symtab->resolve_symbol(it.first), ASRUtils::symbol_name(thread_data_sym), nullptr, 0,
                    s2c(al, it.first), ASR::accessType::Public));
                current_scope->add_symbol(sym_name, sym);

                ASR::ttype_t* sym_type = it.second.first;
                bool is_array = ASRUtils::is_array(sym_type);
                ASR::symbol_t* orig_sym = current_scope->resolve_symbol(it.first);
                ASR::Variable_t* var_sym = ASR::down_cast<ASR::Variable_t>(
                    ASRUtils::symbol_get_past_external(orig_sym));
                bool is_shared = c->variable_accessibility[it.first] == ASR::omp_clauseType::OMPShared && !(var_sym->m_storage == ASR::storage_typeType::Parameter);
                bool is_opt = c->optional_vars.count(it.first) != 0;
                size_t pack_start = nested_lowered_body.size();
                std::vector<ASR::stmt_t*> absent_stmts;

                auto make_data_member = [&](ASR::symbol_t* m_sym) {
                    return ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, data_expr,
                        m_sym, ASRUtils::symbol_type(m_sym), nullptr));
                };

                if (c->passes_struct_address(it.first)) {
                    // data%<sym> = c_loc(<sym>)
                    // In an enclosing region `<sym>` is a pointer already.
                    ASR::expr_t* var = b.Var(orig_sym);
                    if (!ASRUtils::is_pointer(ASRUtils::expr_type(var))) {
                        var = ASRUtils::EXPR(ASR::make_GetPointer_t(al, loc, var,
                            ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                                ASRUtils::type_get_past_allocatable(sym_type))), nullptr));
                    }
                    nested_lowered_body.push_back(b.Assignment(
                        make_data_member(sym),
                        b.PointerToCPtr(var, ASRUtils::symbol_type(sym))));
                    if (is_opt) {
                        absent_stmts.push_back(b.Assignment(make_data_member(sym),
                            ASRUtils::EXPR(ASR::make_PointerNullConstant_t(al, loc, ASRUtils::symbol_type(sym), nullptr))));
                    }
                } else if (c->descriptor_strings.count(it.first)) {
                    ASR::expr_t* str_ref = b.Var(orig_sym);
                    nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_Associate_t(al, loc,
                        make_data_member(sym), str_ref,
                        ASR::pointer_bounds_formType::NoPointerBounds)));
                    if (is_opt) {
                        ASR::expr_t* null_ptr = ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                            al, loc, ASRUtils::symbol_type(sym), make_data_member(sym)));
                        absent_stmts.push_back(ASRUtils::STMT(ASRUtils::make_Associate_t_util(al, loc, make_data_member(sym), null_ptr)));
                    }
                } else if (is_array) {
                    // Handle arrays (existing logic)
                    ASR::expr_t* array_ref = resolve_shared_descriptor_expr(current_scope, it.first, loc);
                    if (c->descriptor_arrays.count(it.first)) {
                        // tdata%<sym> => <sym>
                        nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_Associate_t(al, loc,
                            make_data_member(sym), array_ref, ASR::pointer_bounds_formType::NoPointerBounds)));
                        if (is_opt) {
                            ASR::expr_t* null_ptr = ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                                al, loc, ASRUtils::symbol_type(sym), make_data_member(sym)));
                            absent_stmts.push_back(ASRUtils::STMT(ASRUtils::make_Associate_t_util(al, loc, make_data_member(sym), null_ptr)));
                        }
                    } else {
                        bool is_assumed_size = c->assumed_size_arrays.count(it.first) != 0;
                        ASR::expr_t* array_var = array_ref;
                        ASR::ttype_t* ptr_type = ASR::is_a<ASR::Pointer_t>(*sym_type)
                            ? sym_type : descriptor_pointer_type(sym_type);
                        if (!ASR::is_a<ASR::Pointer_t>(*ASRUtils::expr_type(array_var))) {
                            // non-pointer arrays keep their type in the enclosing scope; take their address
                            array_var = ASRUtils::EXPR(ASR::make_GetPointer_t(al, loc, array_var,
                                ptr_type, nullptr));
                        }
                        std::vector<ASR::stmt_t*> pack_stmts;
                        pack_stmts.push_back(b.Assignment(
                            make_data_member(sym),
                            b.PointerToCPtr(array_var, ASRUtils::symbol_type(sym))
                        ));
                        if (is_opt) {
                            absent_stmts.push_back(b.Assignment(make_data_member(sym),
                                ASRUtils::EXPR(ASR::make_PointerNullConstant_t(al, loc, ASRUtils::symbol_type(sym), nullptr))));
                        }

                        // Add sym, assignment for Ubound and Lbound
                        ASR::Array_t *array_type = ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_allocatable_pointer(sym_type));
                        for (size_t i = 0; i < array_type->n_dims; i++) {
                            if (!c->unit_lower_bounds.count(it.first)) {
                                std::string lbound_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + "lbound_" + it.first + "_" + std::to_string(i);
                                ASR::symbol_t* lbound_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                                    current_scope, s2c(al, lbound_name), thread_data_symtab->resolve_symbol("lbound_" + it.first + "_" + std::to_string(i)), ASRUtils::symbol_name(thread_data_sym), nullptr, 0,
                                    s2c(al, "lbound_" + it.first + "_" + std::to_string(i)), ASR::accessType::Public));
                                current_scope->add_symbol(lbound_name, lbound_sym);
                                pack_stmts.push_back(b.Assignment(
                                    make_data_member(lbound_sym),
                                    b.ArrayLBound(resolve_shared_descriptor_expr(current_scope, it.first, loc), i+1)
                                ));
                                if (is_opt) {
                                    absent_stmts.push_back(b.Assignment(make_data_member(lbound_sym), b.i32(1)));
                                }
                            }

                            if (!(is_assumed_size && i + 1 == array_type->n_dims)) {
                                std::string ubound_name = std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + "ubound_" + it.first + "_" + std::to_string(i);
                                ASR::symbol_t* ubound_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                                    current_scope, s2c(al, ubound_name), thread_data_symtab->resolve_symbol("ubound_" + it.first + "_" + std::to_string(i)), ASRUtils::symbol_name(thread_data_sym), nullptr, 0,
                                    s2c(al, "ubound_" + it.first + "_" + std::to_string(i)), ASR::accessType::Public));
                                current_scope->add_symbol(ubound_name, ubound_sym);
                                pack_stmts.push_back(b.Assignment(
                                    make_data_member(ubound_sym),
                                    b.ArrayUBound(resolve_shared_descriptor_expr(current_scope, it.first, loc), i+1)
                                ));
                                if (is_opt) {
                                    absent_stmts.push_back(b.Assignment(make_data_member(ubound_sym), b.i32(0)));
                                }
                            }
                        }
                        if (ASR::is_a<ASR::Allocatable_t>(*ASRUtils::expr_type(array_ref))) {
                            ASR::stmt_t* set_null = b.Assignment(
                                make_data_member(sym),
                                ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                                    al, loc, ASRUtils::symbol_type(sym), nullptr)));
                            nested_lowered_body.push_back(b.If(make_allocated_check(loc, resolve_shared_descriptor_expr(current_scope, it.first, loc)), pack_stmts, {set_null}));
                        } else {
                            for (ASR::stmt_t* s : pack_stmts) {
                                nested_lowered_body.push_back(s);
                            }
                        }
                        if (c->contiguity_checked_arrays.count(it.first)) {
                            ASR::symbol_t* view_type_decl = outline_type_declaration(
                                var_sym->m_type_declaration, current_scope);
                            check_task_array_view(loc, it.first, resolve_shared_descriptor_expr(current_scope, it.first, loc),
                                make_data_member(sym),
                                ptr_type, view_type_decl);
                        }
                    }
                } else if (is_shared || is_struct_pointer(sym_type)) {
                    // Handle shared non-array variables and derived-type scalar
                    // pointers using pointer approach.
                    // The variable is already a pointer if it is a Fortran pointer
                    // or was outlined as shared by an enclosing OpenMP region.
                    if (!is_shared && is_polymorphic_struct_pointer(sym_type)
                            && c->explicit_private_vars.count(it.first)) {
                        nested_lowered_body.push_back(b.Assignment(
                            make_data_member(sym),
                            ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                                al, loc, ASRUtils::symbol_type(sym), nullptr))));
                    } else if (!is_shared && is_polymorphic_struct_pointer(sym_type)
                            && c->deferred_execution) {
                        // A deferred task may run after the parent thread
                        // re-associates or nullifies the outer polymorphic
                        // pointer. Snapshot its {vptr, data} wrapper into a
                        // fresh heap wrapper owned by the task, then clear the
                        // temporary without freeing so the task frees it once.
                        ASR::symbol_t* snapshot_decl = outline_type_declaration(
                            var_sym->m_type_declaration, current_scope);
                        if (failed()) return;
                        ASR::expr_t* snapshot = b.Variable(current_scope,
                            current_scope->get_unique_name("snapshot_" + it.first),
                            ASRUtils::duplicate_type(al, sym_type),
                            ASR::intentType::Local, snapshot_decl, ASR::abiType::BindC);
                        ASR::symbol_t* snapshot_sym = ASR::down_cast<ASR::Var_t>(snapshot)->m_v;
                        nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_Associate_t(
                            al, loc, b.Var(snapshot_sym), b.Var(orig_sym),
                            ASR::pointer_bounds_formType::NoPointerBounds)));
                        nested_lowered_body.push_back(b.Assignment(
                            make_data_member(sym),
                            b.PointerToCPtr(b.Var(snapshot_sym), ASRUtils::symbol_type(sym))));
                        nested_lowered_body.push_back(b.CPtrToPointer(
                            ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                                al, loc, b.CPtr(), nullptr)),
                            b.Var(snapshot_sym), nullptr));
                    } else {
                        ASR::expr_t* var = b.Var(orig_sym);
                        if (!ASRUtils::is_pointer(ASRUtils::expr_type(var))) {
                            var = ASRUtils::EXPR(ASR::make_GetPointer_t(al, loc, var,
                                ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                                    ASRUtils::type_get_past_allocatable(sym_type))), nullptr));
                        }
                        nested_lowered_body.push_back(b.Assignment(
                            make_data_member(sym),
                            b.PointerToCPtr(var, ASRUtils::symbol_type(sym))
                        ));
                    }
                    if (is_opt) {
                        absent_stmts.push_back(b.Assignment(make_data_member(sym),
                            ASRUtils::EXPR(ASR::make_PointerNullConstant_t(al, loc, ASRUtils::symbol_type(sym), nullptr))));
                    }
                } else {
                    // Handle private variables (direct value assignment)
                    ASR::expr_t* member = make_data_member(sym);
                    ASR::expr_t* orig = b.Var(orig_sym);
                    if (ASRUtils::is_allocatable(sym_type)) {
                        bool copy_data = !c->explicit_private_vars.count(it.first);
                        nested_lowered_body.push_back(copy_allocatable_scalar(
                            member, orig, sym_type, copy_data, loc));
                    } else {
                        nested_lowered_body.push_back(copy_value(member, orig));
                    }
                }

                if (is_opt) {
                    std::vector<ASR::stmt_t*> present_stmts(
                        nested_lowered_body.begin() + pack_start,
                        nested_lowered_body.end());
                    nested_lowered_body.resize(pack_start);
                    nested_lowered_body.push_back(b.If(
                        make_present_expr(loc, orig_sym),
                        present_stmts, absent_stmts));
                }
            }
            
            if (array_variables.size() > 0) {
                std::map<int, std::map<std::string, std::vector<ASR::symbol_t*>>> scoped_array_variable_map;
                std::unordered_map<unsigned int, std::unordered_set<std::string>> visited_scope_vars;
                std::string func_name = "";
                if (current_scope->asr_owner != nullptr && ASR::is_a<ASR::symbol_t>(*current_scope->asr_owner)) {
                    func_name = ASRUtils::symbol_name(ASR::down_cast<ASR::symbol_t>(current_scope->asr_owner));
                    recursive_function_call_resolver(current_scope, array_variables, scoped_array_variable_map, visited_scope_vars, true, func_name);
                }
            }
        }

        // Wrap `inner_stmt` in nested DoLoops over every dimension of `bounds_array`
        // (outermost loop = last dimension for column-major locality), guarded by
        // `associated(bounds_array)` when `bounds_array` is a pointer.
        ASR::stmt_t* wrap_array_reduction_loops(ASR::expr_t* bounds_array,
                const std::vector<ASR::expr_t*>& indices, ASR::stmt_t* inner_stmt,
                const LCompilers::Location &loc) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::stmt_t* stmt = inner_stmt;
            for (size_t d = 0; d < indices.size(); d++) {
                ASR::expr_t* lb = b.ArrayLBound(bounds_array, d + 1);
                ASR::expr_t* ub = b.ArrayUBound(bounds_array, d + 1);
                stmt = b.DoLoop(indices[d], lb, ub, {stmt}, nullptr);
            }
            if (ASRUtils::is_pointer(ASRUtils::expr_type(bounds_array))) {
                ASR::expr_t* is_associated = ASRUtils::EXPR(ASR::make_PointerAssociated_t(al, loc,
                    bounds_array, nullptr, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
                stmt = b.If(is_associated, {stmt}, {});
            }
            return stmt;
        }

        // `target = <identity of op>`
        ASR::stmt_t* reduction_identity_assignment(ASR::reduction_opType op, ASR::expr_t* target, const LCompilers::Location &loc) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t* red_type = ASRUtils::expr_type(target);
            if (ASRUtils::is_array(red_type)) {
                size_t n_dims = ASRUtils::extract_n_dims_from_ttype(red_type);
                ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                std::vector<ASR::expr_t*> indices;
                indices.reserve(n_dims);
                for (size_t d = 0; d < n_dims; d++) {
                    indices.push_back(b.Variable(current_scope,
                        current_scope->get_unique_name("omp_red_idx"), int_type,
                        ASR::intentType::Local, nullptr, ASR::abiType::BindC));
                }
                ASR::expr_t* elem = b.ArrayItem_01(target, indices);
                ASR::stmt_t* init_elem = reduction_identity_assignment(op, elem, loc);
                return wrap_array_reduction_loops(target, indices, init_elem, loc);
            }
            switch (op) {
                case ASR::reduction_opType::ReduceAdd:
                case ASR::reduction_opType::ReduceSub:
                    return b.Assignment(target, b.constant_t(0.0, red_type));
                case ASR::reduction_opType::ReduceMul:
                    return b.Assignment(target, b.constant_t(1.0, red_type));
                case ASR::reduction_opType::ReduceMAX:
                    if (ASRUtils::is_integer(*red_type)) {
                        int kind = ASRUtils::extract_kind_from_ttype_t(red_type);
                        int64_t val = (kind == 8) ? std::numeric_limits<int64_t>::min()
                            : static_cast<int64_t>(INT_MIN);
                        return b.Assignment(target, b.i_t(val, red_type));
                    } else if (ASRUtils::is_real(*red_type)) {
                        int kind = ASRUtils::extract_kind_from_ttype_t(red_type);
                        double val = (kind == 4) ? -static_cast<double>(std::numeric_limits<float>::max())
                            : -std::numeric_limits<double>::max();
                        return b.Assignment(target, b.f_t(val, red_type));
                    }
                    throw LCompilersException("Unsupported type for MAX reduction");
                case ASR::reduction_opType::ReduceMIN:
                    if (ASRUtils::is_integer(*red_type)) {
                        int kind = ASRUtils::extract_kind_from_ttype_t(red_type);
                        int64_t val = (kind == 8) ? std::numeric_limits<int64_t>::max()
                            : static_cast<int64_t>(INT_MAX);
                        return b.Assignment(target, b.i_t(val, red_type));
                    } else if (ASRUtils::is_real(*red_type)) {
                        int kind = ASRUtils::extract_kind_from_ttype_t(red_type);
                        double val = (kind == 4) ? static_cast<double>(std::numeric_limits<float>::max())
                            : std::numeric_limits<double>::max();
                        return b.Assignment(target, b.f_t(val, red_type));
                    }
                    throw LCompilersException("Unsupported type for MIN reduction");
                case ASR::reduction_opType::ReduceAND:
                case ASR::reduction_opType::ReduceEQV:
                    return b.Assignment(target, b.bool_t(true, red_type));
                case ASR::reduction_opType::ReduceOR:
                case ASR::reduction_opType::ReduceNEQV:
                    return b.Assignment(target, b.bool_t(false, red_type));
                case ASR::reduction_opType::ReduceIOR:
                case ASR::reduction_opType::ReduceIEOR:
                    return b.Assignment(target, b.i_t(0, red_type));
                case ASR::reduction_opType::ReduceIAND:
                    return b.Assignment(target, b.i_t(-1, red_type));
                default:
                    throw LCompilersException("Unsupported reduction operation");
            }
        }

        // Combine a thread's partial result `value` into `target`
        ASR::stmt_t* reduction_combine(ASR::reduction_opType op, ASR::expr_t* target, ASR::expr_t* value, const LCompilers::Location &loc) {
            ASRUtils::ASRBuilder b(al, loc);
            if (ASRUtils::is_array(ASRUtils::expr_type(value))) {
                size_t n_dims = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(value));
                ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                std::vector<ASR::expr_t*> indices;
                indices.reserve(n_dims);
                for (size_t d = 0; d < n_dims; d++) {
                    indices.push_back(b.Variable(current_scope,
                        current_scope->get_unique_name("omp_red_idx"), int_type,
                        ASR::intentType::Local, nullptr, ASR::abiType::BindC));
                }
                ASR::expr_t* target_elem = b.ArrayItem_01(target, indices);
                ASR::expr_t* value_elem = b.ArrayItem_01(value, indices);
                ASR::stmt_t* combine_elem = reduction_combine(op, target_elem, value_elem, loc);
                return wrap_array_reduction_loops(value, indices, combine_elem, loc);
            }
            switch (op) {
                case ASR::reduction_opType::ReduceAdd:
                    return b.Assignment(target, b.Add(target, value));
                case ASR::reduction_opType::ReduceSub:
                    return b.Assignment(target, b.Sub(target, value));
                case ASR::reduction_opType::ReduceMul:
                    return b.Assignment(target, b.Mul(target, value));
                case ASR::reduction_opType::ReduceMAX:
                    return b.If(b.Lt(target, value), {b.Assignment(target, value)}, {});
                case ASR::reduction_opType::ReduceMIN:
                    return b.If(b.Gt(target, value), {b.Assignment(target, value)}, {});
                case ASR::reduction_opType::ReduceAND:
                    return b.Assignment(target, b.And(target, value));
                case ASR::reduction_opType::ReduceOR:
                    return b.Assignment(target, b.Or(target, value));
                case ASR::reduction_opType::ReduceEQV:
                    return b.Assignment(target, ASRUtils::EXPR(ASR::make_LogicalBinOp_t(al,
                        loc, target, ASR::logicalbinopType::Eqv, value,
                        ASRUtils::expr_type(target), nullptr)));
                case ASR::reduction_opType::ReduceNEQV:
                    return b.Assignment(target, ASRUtils::EXPR(ASR::make_LogicalBinOp_t(al,
                        loc, target, ASR::logicalbinopType::NEqv, value,
                        ASRUtils::expr_type(target), nullptr)));
                case ASR::reduction_opType::ReduceIAND:
                    return b.Assignment(target, b.And(target, value));
                case ASR::reduction_opType::ReduceIOR:
                    return b.Assignment(target, b.Or(target, value));
                case ASR::reduction_opType::ReduceIEOR:
                    return b.Assignment(target, b.Xor(target, value));
                default:
                    throw LCompilersException("Unsupported reduction operation");
            }
        }

        void init_reduction_vars(Vec<ASR::OMPReduction_t*> reduction_clauses, const LCompilers::Location &loc) {
            nested_lowered_body={};
            for(size_t j=0; j<reduction_clauses.size(); j++) {
                for (size_t i = 0; i < reduction_clauses[j]->n_vars; i++) {
                    ASR::expr_t* red = reduction_clauses[j]->m_vars[i];
                    if (!ASRUtils::is_array(ASRUtils::expr_type(red))) {
                        reduction_variables.push_back(ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(red)->m_v));
                    }
                    nested_lowered_body.push_back(reduction_identity_assignment(reduction_clauses[j]->m_operator, red, loc));
                }
            }
        }

        bool can_use_atomic_sums(const Vec<ASR::OMPReduction_t*> &clauses) {
            if (!pass_options.fast || pass_options.c_pointer_kind != 8) return false;
            for (size_t j = 0; j < clauses.size(); ++j) {
                auto *clause = clauses[j];
                if (clause->m_operator != ASR::reduction_opType::ReduceAdd) return false;
                for (size_t i = 0; i < clause->n_vars; ++i) {
                    auto *type = ASRUtils::expr_type(clause->m_vars[i]);
                    if (!ASR::is_a<ASR::Real_t>(*type) && !ASR::is_a<ASR::Integer_t>(*type)) return false;
                    int kind = ASRUtils::extract_kind_from_ttype_t(type);
                    if (kind != 4 && kind != 8) return false;
                }
            }
            return true;
        }

        void handle_reduction_vars(Vec<ASR::OMPReduction_t*> reduction_clauses, const LCompilers::Location &loc,
                bool parallel = false) {
            nested_lowered_body={};
            if (reduction_clauses.size() > 0) {
                // Workers only publish their partial sums here. The parallel
                // join makes all of them visible before the caller uses them.
                bool atomic = parallel && can_use_atomic_sums(reduction_clauses);
                if (!atomic) {
                    nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                        import_omp_runtime_symbol(loc, "gomp_atomic_start"), nullptr, nullptr, 0, nullptr, false)));
                }
                auto collector_it = involved_symbols_collector_map.find(current_scope);
                for(size_t j=0; j<reduction_clauses.size(); j++) {
                    for (size_t i = 0; i < reduction_clauses[j]->n_vars; i++) {
                        ASR::expr_t* red = reduction_clauses[j]->m_vars[i];
                        std::string red_var_name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(red)->m_v);
                        ASR::expr_t* lhs = nullptr;
                        if (ASRUtils::is_array(ASRUtils::expr_type(red))
                                && collector_it != involved_symbols_collector_map.end()
                                && collector_it->second->reduction_original_arrays.count(red_var_name)) {
                            lhs = collector_it->second->reduction_original_arrays[red_var_name];
                        } else {
                            ASR::symbol_t* red_sym = current_scope->get_symbol(std::string(ASRUtils::symbol_name(thread_data_sym_copy)) + "_" + red_var_name);
                            lhs = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, tdata_expr_copy, red_sym, ASRUtils::symbol_type(red_sym), nullptr));
                        }
                        if (atomic) {
                            nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_AtomicAdd_t(al, loc, lhs, red)));
                        } else {
                            nested_lowered_body.push_back(reduction_combine(reduction_clauses[j]->m_operator, lhs, red, loc));
                        }
                    }
                }
                if (!atomic) {
                    nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                        import_omp_runtime_symbol(loc, "gomp_atomic_end"), nullptr, nullptr, 0, nullptr, false)));
                }
            }
        }

        // Create outlined function for parallel region
        ASR::symbol_t* create_lcompilers_function_for_parallel(const Location &loc, const ASR::OMPRegion_t &x,
                    const std::string &thread_data_module_name,
                    std::vector<ASR::symbol_t*> &module_symbols, InvolvedSymbolsCollector* c) {
            SymbolTable* current_scope_copy = current_scope;
            while (current_scope->parent != nullptr) {
                current_scope = current_scope->parent;
            }
            // Create function scope
            current_scope = al.make_new<SymbolTable>(current_scope);
            involved_symbols_collector_map[current_scope] = c;
            std::map<std::string, std::pair<ASR::ttype_t*, ASR::expr_t*>> &involved_symbols = c->symbols;
            // load modules
            std::string unsupported_sym_name = import_all(ASR::down_cast<ASR::Module_t>(module_symbols[0]));
            LCOMPILERS_ASSERT(unsupported_sym_name == "");
            // Import a reserved omp_lib marker instead of all of omp_lib so
            // outlined bodies are recognized as OpenMP procedures without
            // shadowing user-declared EXTERNAL OpenMP routines.
            import_omp_runtime_symbol(loc, "gomp_parallel");
            ASR::symbol_t* mod_sym = create_module(loc, thread_data_module_name);
            LCOMPILERS_ASSERT(mod_sym != nullptr && ASR::is_a<ASR::Module_t>(*mod_sym));
            unsupported_sym_name = import_all(ASR::down_cast<ASR::Module_t>(mod_sym));
            LCOMPILERS_ASSERT(unsupported_sym_name == "");
            
            // Create data parameter
            ASRUtils::ASRBuilder b(al, loc);
            ASR::symbol_t* thread_data_sym = current_scope->get_symbol("thread_data" + thread_data_module_name.substr(18));

            bool has_source_body = !c->reference_allocatables.empty() || !c->optional_dummy_args.empty();
            ASR::expr_t* tdata_expr = nullptr;
            Vec<ASR::stmt_t*> fn_body; fn_body.reserve(al, x.n_body);
            Vec<ASR::expr_t*> fn_args; fn_args.reserve(al, 1 + c->optional_dummy_args.size());
            if (has_source_body) {
                tdata_expr = b.Variable(current_scope, current_scope->get_unique_name("__lcompilers_omp_tdata"),
                    ASRUtils::make_StructType_t_util(al, loc, thread_data_sym, true),
                    ASR::intentType::In, thread_data_sym, ASR::abiType::Source);
                LCOMPILERS_ASSERT(tdata_expr != nullptr);
                fn_args.push_back(al, tdata_expr);
            } else {
                ASR::expr_t* data_expr = b.Variable(current_scope, current_scope->get_unique_name("__lcompilers_omp_data"),
                    ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified)), ASR::intentType::InOut, nullptr, ASR::abiType::BindC, true);
                // create tdata variable: `type(thread_data), pointer :: tdata`
                tdata_expr = b.Variable(current_scope, current_scope->get_unique_name("__lcompilers_omp_tdata"), ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, ASRUtils::make_StructType_t_util(al, loc, thread_data_sym, true))),
                        ASR::intentType::Local, thread_data_sym, ASR::abiType::BindC);
                LCOMPILERS_ASSERT(tdata_expr != nullptr);
                fn_body.push_back(al, b.CPtrToPointer(data_expr, tdata_expr));
                fn_args.push_back(al, data_expr);
            }
            tdata_expr_copy = tdata_expr;
            thread_data_sym_copy = thread_data_sym;

            // Declare involved variables with correct types
            for (const auto &it : c->fixed_private_arrays) {
                b.Variable(current_scope, it.first, it.second, ASR::intentType::Local,
                    nullptr, ASR::abiType::BindC);
            }
            for (auto it : involved_symbols) {
                if (c->optional_dummy_args.count(it.first)) {
                    fn_args.push_back(al, declare_optional_dummy_arg(
                        loc, current_scope, thread_data_sym, it.first, it.second.second));
                    continue;
                }
                if (c->reference_allocatables.count(it.first)) {
                    declare_host_associated_allocatable(loc, current_scope, thread_data_sym,
                        tdata_expr, it.first, it.second.second);
                    continue;
                }
                bool is_shared = c->variable_accessibility[it.first] == ASR::omp_clauseType::OMPShared
                    || c->passes_struct_address(it.first);
                ASR::ttype_t* var_type = it.second.first;
                if (c->assumed_size_arrays.count(it.first)) {
                    var_type = build_outlined_assumed_size_type(loc, it.first, var_type, c);
                } else if (c->descriptor_strings.count(it.first)) {
                    var_type = descriptor_string_pointer_type(var_type);
                } else if (is_shared && !ASRUtils::is_array(var_type) && !ASRUtils::is_pointer(var_type)) {
                    // Declare as pointer for shared non-array, non-pointer variables
                    var_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                        ASRUtils::type_get_past_allocatable(var_type)));
                }
                ASR::symbol_t* declaration = involved_type_declaration(it.second.second);
                if (failed()) return nullptr;
                declaration = outline_type_declaration(declaration, current_scope);
                ASR::expr_t* var = b.Variable(current_scope, it.first, var_type, ASR::intentType::Local, declaration, ASR::abiType::BindC);
                LCOMPILERS_ASSERT(var != nullptr);
                if (ASRUtils::is_array(var_type) && ASRUtils::is_pointer(var_type)
                        && !is_program_pointer_array(current_scope_copy, it.first)) {
                    pass_pointer_arrays.insert(ASR::down_cast<ASR::Var_t>(var)->m_v);
                    if (is_local_allocatable_array(current_scope_copy, it.first)) {
                        pass_allocatable_arrays.insert(ASR::down_cast<ASR::Var_t>(var)->m_v);
                    }
                } else if (c->descriptor_strings.count(it.first)
                        && !is_program_pointer_string(current_scope_copy, it.first)) {
                    pass_pointer_strings.insert(ASR::down_cast<ASR::Var_t>(var)->m_v);
                }
            }

            declare_named_constants(x.base.base.loc, x, c);
            if (failed()) return nullptr;
            unpack_data_from_thread_data_omp(x.base.base.loc, thread_data_module_name, tdata_expr, fn_body, c);
            if (failed()) return nullptr;

            OutlineScope outline_scope(outline_depth);
            DoConcurrentStatementVisitor stmt_visitor(al, current_scope, program_procedure_copies);
            stmt_visitor.current_expr = nullptr;
            // stmt_visitor.visit_OMPRegion(x);

            Vec<ASR::OMPReduction_t*> reduction_clauses;
            reduction_clauses.reserve(al,0);

            for(size_t i=0; i<x.n_clauses; i++){
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPIf) continue;
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPNumThreads) continue;
                stmt_visitor.visit_omp_clause(*x.m_clauses[i]);
                if (failed()) return nullptr;
                clauses_heirarchial[nesting_lvl].push_back(x.m_clauses[i]);
            }
            for(size_t j=0;j<clauses_heirarchial[nesting_lvl].size();j++) {
                if(clauses_heirarchial[nesting_lvl][j]->type == ASR::omp_clauseType::OMPReduction) {
                    reduction_clauses.push_back(al, ASR::down_cast<ASR::OMPReduction_t>(clauses_heirarchial[nesting_lvl][j]));
                }
            }
            // Init Reduction Variables
            std::vector<ASR::stmt_t*> body_copy = nested_lowered_body;
            init_reduction_vars(reduction_clauses, x.base.base.loc);
            for (size_t i=0; i<nested_lowered_body.size(); i++) {
                fn_body.push_back(al,nested_lowered_body[i]);
            }
            nested_lowered_body = body_copy;
            // Add the original body statements (but process nested OMPRegions recursively)
            if (x.m_region == ASR::omp_region_typeType::ParallelDo) {
                std::vector<ASR::stmt_t*> body_copy = nested_lowered_body;
                visit_OMPDo(x);
                if (failed()) return nullptr;
                for (size_t i=0; i<nested_lowered_body.size(); i++) {
                    fn_body.push_back(al,nested_lowered_body[i]);
                }
                nested_lowered_body = body_copy;
            } else if (x.m_region == ASR::omp_region_typeType::ParallelSections) {
                std::vector<ASR::stmt_t*> body_copy = nested_lowered_body;
                visit_OMPSections(x);
                if (failed()) return nullptr;
                for (size_t i=0; i<nested_lowered_body.size(); i++) {
                    fn_body.push_back(al,nested_lowered_body[i]);
                }
                nested_lowered_body = body_copy;
            } else {
                visit_OMPBody(&x, fn_body);
            }
            if (failed()) return nullptr;
            
            handle_reduction_vars(reduction_clauses, x.base.base.loc, true);
            for (size_t i=0; i<nested_lowered_body.size(); i++) {
                fn_body.push_back(al,nested_lowered_body[i]);
            }
            nested_lowered_body = body_copy;
            deallocate_private_arrays(x.base.base.loc, c, fn_body);
            std::set<std::string> sda_vars;
            for (const auto& name : c->shared_descriptor_arrays) {
                if (!c->optional_dummy_args.count(name)) {
                    sda_vars.insert(name);
                }
            }
            if (!sda_vars.empty()) {
                SharedDescriptorArrayVisitor sda_visitor(
                    al, current_scope, ASRUtils::symbol_name(thread_data_sym),
                    tdata_expr, sda_vars);
                for (size_t i = 0; i < fn_body.size(); i++) {
                    sda_visitor.visit_stmt(*fn_body[i]);
                }
            }
            prepend_frame_bindings(current_scope, fn_body);

            // Create function
            std::string fn_name = current_scope->parent->get_unique_name(
                has_source_body ? "lcompilers_parallel_body" : "lcompilers_parallel_func");
            ASR::symbol_t* function = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Function_t_util(al, loc, current_scope,
                s2c(al, fn_name), nullptr, 0, fn_args.p, fn_args.n,
                fn_body.p, fn_body.n, nullptr,
                has_source_body ? ASR::abiType::Source : ASR::abiType::BindC,
                ASR::accessType::Public, ASR::deftypeType::Implementation,
                nullptr, false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr));
            
            clauses_heirarchial[nesting_lvl].clear();
            current_scope->parent->add_symbol(ASRUtils::symbol_name(function), function);
            if (!c->optional_dummy_args.empty()) {
                function = wrap_optional_dummy_dispatch(loc, "lcompilers_parallel_opt_dispatch",
                    function, thread_data_module_name, "thread_data", c);
            }
            if (has_source_body) {
                function = wrap_with_cptr_entry(loc, "lcompilers_parallel_func", function,
                    thread_data_module_name, "thread_data", module_symbols);
            }
            current_scope = current_scope_copy;
            thread_data_sym_copy = nullptr;
            tdata_expr_copy = nullptr;
            return function;
        }

        void visit_OMPRegion(const ASR::OMPRegion_t &x) {
            nesting_lvl++;
            nested_lowered_body = {};
            switch (x.m_region) {
                case ASR::omp_region_typeType::Parallel:
                visit_OMPParallel(x);
                break;
                
                case ASR::omp_region_typeType::Sections:
                visit_OMPSections(x);
                break;

                case ASR::omp_region_typeType::Section:
                visit_OMPSection(/*x*/);
                break;

                case ASR::omp_region_typeType::Do:
                visit_OMPDo(x);
                break;

                case ASR::omp_region_typeType::ParallelDo:
                visit_OMPParallelDo(x);
                break;

                case ASR::omp_region_typeType::ParallelSections:
                visit_OMPParallelSections(x);
                break;

                case ASR::omp_region_typeType::TeamsDistribute:
                visit_OMPTeamsDistribute(x);
                break;

                case ASR::omp_region_typeType::Single:
                case ASR::omp_region_typeType::Master:
                visit_OMPSingleThread(x);
                break;

                case ASR::omp_region_typeType::Task:
                visit_OMPTask(x);
                break;

                case ASR::omp_region_typeType::Critical:
                visit_OMPCritical(x);
                break;

                case ASR::omp_region_typeType::Ordered:
                visit_OMPOrdered(x);
                break;

                case ASR::omp_region_typeType::Barrier:
                visit_OMPBarrier(x);
                break;

                case ASR::omp_region_typeType::Taskwait:
                visit_OMPTaskwait(x);
                break;

                case ASR::omp_region_typeType::OMPFlush:
                visit_OMPFlush(x);
                break;

                case ASR::omp_region_typeType::Taskloop:
                visit_OMPTaskloop(x);
                break;

                case ASR::omp_region_typeType::Teams:
                visit_OMPTeams(x);
                break;

                case ASR::omp_region_typeType::Distribute:
                visit_OMPDistribute(x);
                break;

                case ASR::omp_region_typeType::DistributeParallelDo:
                // Outside a teams region there are no teams to distribute
                // across, so the region is left unclaimed
                if (teams_depth > 0) {
                    visit_OMPDistributeParallelDo(x);
                }
                break;

                case ASR::omp_region_typeType::Atomic:
                visit_OMPAtomic(x);
                break;

                case ASR::omp_region_typeType::Simd:
                visit_OMPSimd(x);
                break;

                default:
                    // for now give error for constructs which we do not support
                    break;
            }
            nesting_lvl--;
            if (failed()) return;
            if(nesting_lvl==0) {
                pass_result.reserve(al,0);
                for(size_t i=0; i<nested_lowered_body.size(); i++) {
                    pass_result.push_back(al, nested_lowered_body[i]);
                }
            }
        }

        bool is_optional_dummy(SymbolTable* scope, const std::string& name) {
            ASR::symbol_t* s = scope->resolve_symbol(name);
            if (s == nullptr) return false;
            if (outlined_optional_vars.count(s) != 0) return true;
            ASR::symbol_t* target = ASRUtils::symbol_get_past_external(s);
            if (outlined_optional_vars.count(target) != 0) return true;
            if (!ASR::is_a<ASR::Variable_t>(*target)) return false;
            return ASR::down_cast<ASR::Variable_t>(target)->m_presence == ASR::presenceType::Optional;
        }

        ASR::expr_t* make_present_expr(const Location& loc, ASR::symbol_t* var_sym) {
            ASR::symbol_t* target = ASRUtils::symbol_get_past_external(var_sym);
            if (ASR::is_a<ASR::Variable_t>(*target) &&
                    ASR::down_cast<ASR::Variable_t>(target)->m_presence == ASR::presenceType::Optional) {
                Vec<ASR::expr_t*> args;
                args.reserve(al, 1);
                args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, var_sym)));
                return ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(
                    al, loc,
                    static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Present),
                    args.p, args.n, 0,
                    ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)),
                    nullptr));
            }
            if (ASRUtils::is_pointer(ASRUtils::symbol_type(var_sym))) {
                return ASRUtils::EXPR(ASR::make_PointerAssociated_t(
                    al, loc,
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, var_sym)),
                    nullptr,
                    ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)),
                    nullptr));
            }
            return ASRUtils::EXPR(ASR::make_LogicalConstant_t(
                al, loc, true, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4))));
        }

        void emit_reduction_writeback(const Location& loc, ASR::symbol_t* thread_data_sym,
                ASR::expr_t* data_expr, const InvolvedSymbolsCollector &c) {
            ASRUtils::ASRBuilder b(al, loc);
            for (auto it: reduction_variables) {
                ASR::symbol_t* actual_sym = current_scope->resolve_symbol(it);
                ASR::symbol_t* sym = current_scope->get_symbol(
                    std::string(ASRUtils::symbol_name(thread_data_sym)) + "_" + it);
                LCOMPILERS_ASSERT(sym != nullptr);
                ASR::stmt_t* assign = b.Assignment(
                    b.Var(actual_sym),
                    ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc,
                        data_expr, sym, ASRUtils::symbol_type(sym), nullptr))
                );
                if (c.optional_vars.count(it)) {
                    nested_lowered_body.push_back(b.If(make_present_expr(loc, actual_sym), {assign}, {}));
                } else {
                    nested_lowered_body.push_back(assign);
                }
            }
            reduction_variables.clear();
        }

        std::set<std::string> hoist_present_calls(const ASR::OMPRegion_t &x,
                std::vector<ASR::stmt_t*> *target = nullptr,
                SymbolTable *host_scope_override = nullptr) {
            OMPPresentHoisterVisitor hoister(al,
                host_scope_override != nullptr ? host_scope_override : current_scope,
                target != nullptr ? *target : nested_lowered_body);
            for (size_t i = 0; i < x.n_body; i++) {
                hoister.visit_stmt(*x.m_body[i]);
            }
            return hoister.replacer.hoisted_flag_names;
        }

        void mark_optional_and_present_vars(InvolvedSymbolsCollector &c,
                const std::set<std::string> &hoisted_present_flags) {
            for (auto &it : c.symbols) {
                if (hoisted_present_flags.count(it.first)) {
                    c.variable_accessibility[it.first] = ASR::omp_clauseType::OMPPrivate;
                }
                if (is_optional_dummy(current_scope, it.first)) {
                    c.optional_vars.insert(it.first);
                }
            }
        }

        // Small explicit private work arrays need neither a captured address
        // nor dynamic bounds. Keep their fixed shape visible to the optimizer.
        void localize_fixed_private_arrays(InvolvedSymbolsCollector &c) {
            for (const auto &entry : c.private_arrays) {
                if (entry.second != ASR::omp_clauseType::OMPPrivate) continue;
                const std::string &name = entry.first;
                auto *var = ASR::down_cast<ASR::Variable_t>(ASRUtils::symbol_get_past_external(
                    current_scope->resolve_symbol(name)));
                if (var->m_intent != ASR::intentType::Local ||
                        var->m_storage != ASR::storage_typeType::Default ||
                        !ASR::is_a<ASR::Array_t>(*var->m_type)) continue;
                auto *arr = ASR::down_cast<ASR::Array_t>(var->m_type);
                if (arr->m_physical_type != ASR::array_physical_typeType::FixedSizeArray ||
                        arr->n_dims != 1 || !(ASR::is_a<ASR::Integer_t>(*arr->m_type) ||
                        ASR::is_a<ASR::Real_t>(*arr->m_type))) continue;
                const auto &dim = arr->m_dims[0];
                int64_t lower = 0, length = 0;
                if (!dim.m_start || !dim.m_length ||
                        !ASRUtils::extract_value(dim.m_start, lower) || lower != 1 ||
                        !ASRUtils::extract_value(dim.m_length, length) ||
                        length <= 0 || length > 64) continue;
                auto *shape = al.make_new<ASR::dimension_t>(dim);
                shape->m_start = ASRUtils::expr_value(dim.m_start);
                shape->m_length = ASRUtils::expr_value(dim.m_length);
                c.fixed_private_arrays[name] = ASRUtils::TYPE(ASR::make_Array_t(al,
                    arr->base.base.loc, arr->m_type, shape, 1, arr->m_physical_type,
                    arr->m_memory_space));
            }
            for (const auto &entry : c.fixed_private_arrays) {
                c.symbols.erase(entry.first);
                c.private_arrays.erase(entry.first);
            }
        }

        // Collects the names of the variables that lastprivate clauses of
        // worksharing loops name, without looking inside regions that start
        // a data environment of their own for the variables.
        class WorksharingLastPrivateCollector :
            public ASRUtils::BlockBodyWalkVisitor<WorksharingLastPrivateCollector>
        {
        public:
            std::set<std::string> names;

            void collect(const ASR::OMPRegion_t &x) {
                for (size_t i = 0; i < x.n_clauses; i++) {
                    if (x.m_clauses[i]->type != ASR::omp_clauseType::OMPLastPrivate) continue;
                    ASR::OMPLastPrivate_t* c = ASR::down_cast<ASR::OMPLastPrivate_t>(x.m_clauses[i]);
                    for (size_t j = 0; j < c->n_vars; j++) {
                        if (ASR::is_a<ASR::Var_t>(*c->m_vars[j])) {
                            names.insert(ASRUtils::symbol_name(
                                ASR::down_cast<ASR::Var_t>(c->m_vars[j])->m_v));
                        }
                    }
                }
            }

            void visit_OMPRegion(const ASR::OMPRegion_t &x) {
                switch (x.m_region) {
                    case ASR::omp_region_typeType::Do:
                        collect(x);
                        break;
                    case ASR::omp_region_typeType::Parallel:
                    case ASR::omp_region_typeType::ParallelDo:
                    case ASR::omp_region_typeType::ParallelSections:
                    case ASR::omp_region_typeType::Task:
                    case ASR::omp_region_typeType::Taskloop:
                    case ASR::omp_region_typeType::Teams:
                    case ASR::omp_region_typeType::TeamsDistribute:
                    case ASR::omp_region_typeType::DistributeParallelDo:
                    case ASR::omp_region_typeType::Target:
                        return;
                    default:
                        break;
                }
                for (size_t i = 0; i < x.n_body; i++) {
                    visit_stmt(*x.m_body[i]);
                }
            }
        };

        // The variables that lastprivate clauses of the parallel region `x`,
        // a combined parallel do, or of the worksharing loops that bind to
        // it name. The thread that executes the last iteration of such a
        // loop assigns the original, so the region shares it, even when it
        // is the iteration variable of the loop (see
        // make_lastprivate_copies).
        std::set<std::string> worksharing_lastprivate_names(const ASR::OMPRegion_t &x) {
            WorksharingLastPrivateCollector collector;
            if (x.m_region == ASR::omp_region_typeType::ParallelDo) {
                collector.collect(x);
            }
            for (size_t i = 0; i < x.n_body; i++) {
                collector.visit_stmt(*x.m_body[i]);
            }
            return collector.names;
        }

        void visit_OMPParallel(const ASR::OMPRegion_t &x,
                std::vector<ASR::stmt_t*> *hoisted_present_target = nullptr,
                SymbolTable *hoist_scope_override = nullptr) {
            // An enclosing region still needs its own reductions and thread
            // data after this one is lowered.
            std::vector<std::string> outer_reduction_variables = std::move(reduction_variables);
            reduction_variables.clear();
            ASR::expr_t* outer_tdata_expr = tdata_expr_copy;
            ASR::symbol_t* outer_thread_data_sym = thread_data_sym_copy;
            std::set<std::string> hoisted_present_flags = hoist_present_calls(
                x, hoisted_present_target, hoist_scope_override);
            std::map<std::string, std::pair<ASR::ttype_t*, ASR::expr_t*>> involved_symbols;
            InvolvedSymbolsCollector c(al, involved_symbols);
            c.visit_OMPRegion(x);

            for(auto it: involved_symbols) {
                c.variable_accessibility[it.first] = is_shared_or_default_variable(it.first, x) && !(c.variable_accessibility[it.first] == ASR::omp_clauseType::OMPPrivate)?
                    ASR::omp_clauseType::OMPShared :
                    ASR::omp_clauseType::OMPPrivate;
                ASR::symbol_t* actual_sym = current_scope->resolve_symbol(it.first);
                ASR::Variable_t* local_var = ASR::down_cast<ASR::Variable_t>(
                    ASRUtils::symbol_get_past_external(actual_sym));
                if ((local_var->m_intent == ASR::intentType::In
                            && !ASRUtils::is_pointer(local_var->m_type)
                            && !ASRUtils::is_allocatable(local_var->m_type)
                            && local_var->m_presence != ASR::presenceType::Optional)
                        || local_var->m_storage == ASR::storage_typeType::Parameter) {
                    c.variable_accessibility[it.first] = ASR::omp_clauseType::OMPPrivate;
                }
            }
            for (const std::string &name : worksharing_lastprivate_names(x)) {
                if (involved_symbols.count(name)) {
                    c.variable_accessibility[name] = ASR::omp_clauseType::OMPShared;
                }
            }
            mark_optional_and_present_vars(c, hoisted_present_flags);

            collect_private_arrays(x, c);
            if (pass_options.fast) localize_fixed_private_arrays(c);

            // create thread data module
            std::pair<std::string, ASR::symbol_t*> thread_data_module = create_thread_data_module_omp(&c, x.base.base.loc, "thread_data", true, true);
            if (failed()) return;
            std::vector<ASR::symbol_t*> module_symbols = create_modules_for_lcompilers_function(x.base.base.loc);

            // create external symbol for the thread data module
            ASR::symbol_t* thread_data_ext_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, x.base.base.loc,
                current_scope, ASRUtils::symbol_name(thread_data_module.second), thread_data_module.second, s2c(al, thread_data_module.first),
                nullptr, 0, ASRUtils::symbol_name(thread_data_module.second), ASR::accessType::Public));
            current_scope->add_symbol(ASRUtils::symbol_name(thread_data_module.second), thread_data_ext_sym);
            
            ASRUtils::ASRBuilder b(al, x.base.base.loc);
            ASR::expr_t* data_expr = b.Variable(current_scope, current_scope->get_unique_name("data"), ASRUtils::make_StructType_t_util(al, x.base.base.loc, thread_data_ext_sym, true), ASR::intentType::Local, thread_data_ext_sym);
            LCOMPILERS_ASSERT(data_expr != nullptr);

            // now create a tdata (cptr)
            ASR::expr_t* tdata_expr = b.Variable(current_scope, current_scope->get_unique_name("tdata"), ASRUtils::TYPE(ASR::make_CPtr_t(al, x.base.base.loc, ASR::cptr_kindType::CPtrUnspecified)), ASR::intentType::Local);
            LCOMPILERS_ASSERT(tdata_expr != nullptr);

            std::vector<std::string> array_variables;

            pack_data_to_thread_data_omp(x.base.base.loc, current_scope, thread_data_module, data_expr, array_variables, &c);

            // tdata = c_loc(data)
            nested_lowered_body.push_back(b.Assignment(
                tdata_expr,
                ASRUtils::EXPR(ASR::make_PointerToCPtr_t(al, x.base.base.loc,
                    ASRUtils::EXPR(ASR::make_GetPointer_t(al, x.base.base.loc, data_expr, ASRUtils::TYPE(ASR::make_Pointer_t(al, x.base.base.loc, ASRUtils::expr_type(data_expr))), nullptr)),
                    ASRUtils::expr_type(tdata_expr), nullptr))
            ));

            // Create interface function
            ASR::symbol_t* lcompilers_function = create_lcompilers_function_for_parallel(x.base.base.loc, x,
                thread_data_module.first, module_symbols, &c);
            if (failed()) return;
            LCOMPILERS_ASSERT(lcompilers_function != nullptr);
            ASR::Function_t* lcompilers_func = ASR::down_cast<ASR::Function_t>(lcompilers_function);
            ASR::symbol_t* lcompilers_interface = create_interface_lcompilers_function(lcompilers_func);
            ASR::Function_t* lcompilers_interface_func = ASR::down_cast<ASR::Function_t>(lcompilers_interface);
            
            // create: c_funloc(lcompilers_function)
            ASR::expr_t* c_funloc = ASRUtils::EXPR(ASR::make_PointerToCPtr_t(al, x.base.base.loc,
                                    ASRUtils::EXPR(ASR::make_GetPointer_t(al, x.base.base.loc,
                                    b.Var(lcompilers_interface), ASRUtils::TYPE(ASR::make_Pointer_t(al, x.base.base.loc, lcompilers_interface_func->m_function_signature)), nullptr)),
                                    ASRUtils::TYPE(ASR::make_CPtr_t(al, x.base.base.loc, ASR::cptr_kindType::CPtrUnspecified)), nullptr));

            ASR::OMPNumThreads_t *num_threads_clause = nullptr;
            ASR::expr_t *if_cond = nullptr;
            // The flags argument of GOMP_parallel carries the proc_bind
            // policy of the region in its low three bits, numbered like
            // omp_proc_bind_kind (0 when the region has no proc_bind clause).
            int64_t gomp_flags = 0;
            for (size_t i = 0; i < x.n_clauses; i++) {
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPNumThreads) {
                    num_threads_clause = ASR::down_cast<ASR::OMPNumThreads_t>(x.m_clauses[i]);
                } else if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPIf) {
                    if_cond = ASR::down_cast<ASR::OMPIf_t>(x.m_clauses[i])->m_condition;
                } else if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPProcBind) {
                    switch (ASR::down_cast<ASR::OMPProcBind_t>(x.m_clauses[i])->m_kind) {
                        case ASR::proc_bind_kindType::ProcBindPrimary: gomp_flags = 2; break;
                        case ASR::proc_bind_kindType::ProcBindClose: gomp_flags = 3; break;
                        case ASR::proc_bind_kindType::ProcBindSpread: gomp_flags = 4; break;
                    }
                }
            }

            ASR::expr_t* num_threads_expr = nullptr;
            if (num_threads_clause != nullptr) {
                if (outline_depth > 0 && if_cond == nullptr) {
                    // With an if clause, the If statement built below
                    // contains this expression and is visited instead.
                    DoConcurrentStatementVisitor num_threads_visitor(al, current_scope, program_procedure_copies);
                    num_threads_visitor.current_expr = nullptr;
                    num_threads_visitor.visit_omp_clause(num_threads_clause->base);
                    if (failed()) return;
                }
                num_threads_expr = num_threads_clause->m_num_threads;
            }
            if (num_threads_expr == nullptr) {
                num_threads_expr = b.i32(0);
            } else if (ASRUtils::extract_kind_from_ttype_t(
                    ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(num_threads_expr))) != 4) {
                num_threads_expr = b.i2i_t(num_threads_expr,
                    ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, 4)));
            }

            ASR::expr_t *num_threads_arg = num_threads_expr;
            if (if_cond != nullptr) {
                ASR::expr_t *omp_num_threads = b.Variable(
                    current_scope,
                    current_scope->get_unique_name("omp_num_threads"),
                    ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, 4)),
                    ASR::intentType::Local);
                Vec<ASR::stmt_t*> if_body; if_body.reserve(al, 1);
                if_body.push_back(al, b.Assignment(omp_num_threads, num_threads_expr));
                Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 1);
                else_body.push_back(al, b.Assignment(omp_num_threads, b.i32(1)));
                ASR::stmt_t *if_stmt = ASRUtils::STMT(
                    ASR::make_If_t(al, x.base.base.loc, nullptr, if_cond,
                        if_body.p, if_body.n, else_body.p, else_body.n));
                if (outline_depth > 0) {
                    DoConcurrentStatementVisitor stmt_visitor(al, current_scope, program_procedure_copies);
                    stmt_visitor.current_expr = nullptr;
                    stmt_visitor.visit_stmt(*if_stmt);
                    if (failed()) return;
                }
                nested_lowered_body.push_back(if_stmt);
                num_threads_arg = omp_num_threads;
            }

            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 4);
            ASR::call_arg_t arg1; arg1.loc = x.base.base.loc; arg1.m_value = c_funloc;
            ASR::call_arg_t arg2; arg2.loc = x.base.base.loc; arg2.m_value = tdata_expr;
            ASR::call_arg_t arg3; arg3.loc = x.base.base.loc; arg3.m_value = num_threads_arg;
            ASR::call_arg_t arg4; arg4.loc = x.base.base.loc; arg4.m_value = b.i32(gomp_flags);

            call_args.push_back(al, arg1); call_args.push_back(al, arg2);
            call_args.push_back(al, arg3); call_args.push_back(al, arg4);

            nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, x.base.base.loc,
                                import_omp_runtime_symbol(x.base.base.loc, "gomp_parallel"), nullptr,
                                call_args.p, call_args.n, nullptr, false)));
            ASR::symbol_t* thread_data_sym = thread_data_module.second;
            emit_reduction_writeback(x.base.base.loc, thread_data_sym, data_expr, c);
            reduction_variables = std::move(outer_reduction_variables);
            tdata_expr_copy = outer_tdata_expr;
            thread_data_sym_copy = outer_thread_data_sym;

            copy_back_shared_descriptor_arrays(x.base.base.loc, c, thread_data_sym, data_expr);
            deallocate_packed_allocatable_scalars(x.base.base.loc, &c, thread_data_sym,
                data_expr, nested_lowered_body);

            // A shared scalar is the address stored in the thread data. The
            // outlined procedure associates its own pointer with that address
            // and reads and writes the original through it, so there is
            // nothing to copy back. A pointer temporary cloned from a dummy
            // keeps that dummy's intent, which LLVM does not allocate.

            remove_original_statement = true;
        }

        void visit_OMPDo(const ASR::OMPRegion_t &x) {
            nested_lowered_body={};
            Location loc = x.base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);

            if (outline_depth > 0) {
                std::set<std::string> do_reduction_vars;
                int collapse_hint = 1;
                for (size_t i = 0; i < x.n_clauses; i++) {
                    if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPReduction) {
                        ASR::OMPReduction_t* rc = ASR::down_cast<ASR::OMPReduction_t>(x.m_clauses[i]);
                        for (size_t j = 0; j < rc->n_vars; j++) {
                            if (ASR::is_a<ASR::Var_t>(*rc->m_vars[j])) {
                                do_reduction_vars.insert(ASRUtils::symbol_name(
                                    ASR::down_cast<ASR::Var_t>(rc->m_vars[j])->m_v));
                            }
                        }
                    } else if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPCollapse) {
                        int64_t cl = 1;
                        if (ASRUtils::extract_int64_from_constant(
                                ASR::down_cast<ASR::OMPCollapse_t>(x.m_clauses[i])->m_count, cl)) {
                            collapse_hint = static_cast<int>(cl);
                        }
                    }
                }
                DoConcurrentStatementVisitor stmt_visitor(al, current_scope, program_procedure_copies);
                stmt_visitor.current_expr = nullptr;
                stmt_visitor.keep_descriptors_in_nested_regions = true;
                for (size_t i = 0; i < x.n_clauses; i++) {
                    if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPIf) continue;
                    if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPNumThreads) continue;
                    stmt_visitor.visit_omp_clause(*x.m_clauses[i]);
                    if (failed()) return;
                }
                if (!do_reduction_vars.empty() && x.n_body > 0 && ASR::is_a<ASR::DoLoop_t>(*x.m_body[0])) {
                    // Visit loop headers without skipping shared descriptors so
                    // bounds like `do i = 1, size(arr)` resolve to `tdata%arr`,
                    // and skip shared descriptors only in the innermost body
                    // where AssociateVarResolverVisitor substitutes `private_copies`.
                    std::vector<ASR::DoLoop_t*> loops = collapsed_loop_nest(x.m_body[0], collapse_hint);
                    for (ASR::DoLoop_t* lp : loops) {
                        stmt_visitor.visit_do_loop_head(lp->m_head);
                        if (failed()) return;
                    }
                    stmt_visitor.set_skip_shared_descriptors(&do_reduction_vars);
                    ASR::DoLoop_t* inner = loops.back();
                    for (size_t i = 0; i < inner->n_body; i++) {
                        stmt_visitor.visit_stmt(*inner->m_body[i]);
                        if (failed()) return;
                    }
                    for (size_t i = 0; i < inner->n_orelse; i++) {
                        stmt_visitor.visit_stmt(*inner->m_orelse[i]);
                        if (failed()) return;
                    }
                } else {
                    for (size_t i = 0; i < x.n_body; i++) {
                        stmt_visitor.visit_stmt(*x.m_body[i]);
                        if (failed()) return;
                    }
                }
            }

            int collapse_levels=1;
            Vec<ASR::OMPReduction_t*> reduction_clauses;
            reduction_clauses.reserve(al,0);

            // NEW: Add schedule clause handling
            ASR::schedule_typeType schedule_kind = ASR::schedule_typeType::Static; // Default
            ASR::expr_t* chunk_size = nullptr;
            bool has_schedule_clause = false;
            bool has_ordered = false;
            // Step 1: Determine collapse levels from clauses (e.g., collapse(2)) and Reduction clauses too
            if(x.m_region == ASR::omp_region_typeType::Do) {
                for(size_t i=0; i<x.n_clauses; i++){
                    clauses_heirarchial[nesting_lvl].push_back(x.m_clauses[i]);
                }
                for(size_t j=0;j<clauses_heirarchial[nesting_lvl].size();j++) {
                    if(clauses_heirarchial[nesting_lvl][j]->type == ASR::omp_clauseType::OMPReduction) {
                        reduction_clauses.push_back(al, ASR::down_cast<ASR::OMPReduction_t>(clauses_heirarchial[nesting_lvl][j]));
                    } else if(clauses_heirarchial[nesting_lvl][j]->type == ASR::omp_clauseType::OMPCollapse) {
                        int64_t cl = 1;
                        if (ASRUtils::extract_int64_from_constant(
                                ASR::down_cast<ASR::OMPCollapse_t>(clauses_heirarchial[nesting_lvl][j])->m_count, cl)) {
                            collapse_levels = static_cast<int>(cl);
                        }
                    } else if(clauses_heirarchial[nesting_lvl][j]->type == ASR::omp_clauseType::OMPSchedule) {
                        ASR::OMPSchedule_t* schedule_clause = ASR::down_cast<ASR::OMPSchedule_t>(clauses_heirarchial[nesting_lvl][j]);
                        schedule_kind = schedule_clause->m_kind;
                        chunk_size = schedule_clause->m_chunk_size;
                        has_schedule_clause = true;
                    }
                }
            }
            // A combined `parallel do` reaches this point with its clauses already
            // in the hierarchy, so the block above skipped them. Read the collapse
            // count for every region kind, or a `parallel do collapse(n)` would
            // partition only the outermost loop.
            for(size_t j=0;j<clauses_heirarchial[nesting_lvl].size();j++) {
                if(clauses_heirarchial[nesting_lvl][j]->type == ASR::omp_clauseType::OMPSchedule) {
                    ASR::OMPSchedule_t* schedule_clause = ASR::down_cast<ASR::OMPSchedule_t>(clauses_heirarchial[nesting_lvl][j]);
                    schedule_kind = schedule_clause->m_kind;
                    chunk_size = schedule_clause->m_chunk_size;
                    has_schedule_clause = true;
                } else if(clauses_heirarchial[nesting_lvl][j]->type == ASR::omp_clauseType::OMPCollapse) {
                    int64_t cl = 1;
                    if (ASRUtils::extract_int64_from_constant(
                            ASR::down_cast<ASR::OMPCollapse_t>(clauses_heirarchial[nesting_lvl][j])->m_count, cl)) {
                        collapse_levels = static_cast<int>(cl);
                    }
                } else if(clauses_heirarchial[nesting_lvl][j]->type == ASR::omp_clauseType::OMPOrdered) {
                    has_ordered = true;
                }
            }
            // Step 2: A reduction on a worksharing `do` (the enclosing parallel
            // region lowers the clauses of a combined `parallel do`) gives each
            // thread a private copy of the variable that starts from the identity
            // of the operator. The loop body updates the copy, and the copy is
            // combined into the original variable once the thread's iterations are
            // done. The original is either shared by the enclosing region (a
            // pointer in the outlined function) or private to it.
            std::map<ASR::symbol_t*, ASR::expr_t*> private_copies;
            std::vector<ASR::stmt_t*> reduction_combines;
            std::vector<ASR::expr_t*> private_array_copies;
            for (size_t j = 0; j < reduction_clauses.size(); j++) {
                for (size_t i = 0; i < reduction_clauses[j]->n_vars; i++) {
                    std::string red_var_name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(reduction_clauses[j]->m_vars[i])->m_v);
                    ASR::symbol_t* original_sym = current_scope->resolve_symbol(red_var_name);
                    LCOMPILERS_ASSERT(original_sym != nullptr);
                    ASR::ttype_t* original_type = ASRUtils::symbol_type(original_sym);
                    ASR::expr_t* private_copy = nullptr;
                    if (ASRUtils::is_array(original_type)) {
                        private_copy = make_private_array_copy(original_sym, red_var_name,
                            "_reduction", loc, nested_lowered_body);
                        private_array_copies.push_back(private_copy);
                    } else {
                        private_copy = b.Variable(current_scope, current_scope->get_unique_name(red_var_name + "_reduction"),
                            ASRUtils::type_get_past_pointer(original_type), ASR::intentType::Local, nullptr, ASR::abiType::BindC);
                    }
                    private_copies[original_sym] = private_copy;
                    nested_lowered_body.push_back(reduction_identity_assignment(reduction_clauses[j]->m_operator, private_copy, loc));
                    ASR::expr_t* combine_target = ASRUtils::is_array(original_type)
                        ? resolve_shared_descriptor_expr(current_scope, red_var_name, loc)
                        : b.Var(original_sym);
                    reduction_combines.push_back(reduction_combine(reduction_clauses[j]->m_operator, combine_target, private_copy, loc));
                }
            }

            // Step 3: Extract loop heads from nested DoLoop statements
            std::vector<ASR::do_loop_head_t> heads;
            std::vector<ASR::DoLoop_t*> loops = collapsed_loop_nest(
                x.m_body[0], collapse_levels);
            heads.reserve(loops.size());
            for (ASR::DoLoop_t* do_loop : loops) {
                heads.push_back(do_loop->m_head);
            }
            ASR::DoLoop_t* innermost_loop = loops.back();
            // The enclosing parallel region lowers the private clauses of a
            // combined `parallel do`. The iteration variables of the
            // partitioned loops are assigned by name below, and are private
            // to the thread already, unless the region shares them for a
            // lastprivate clause (see make_lastprivate_copies).
            if (x.m_region == ASR::omp_region_typeType::Do) {
                std::set<std::string> loop_variables;
                for (auto &head : heads) {
                    loop_variables.insert(ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(head.m_v)->m_v));
                }
                std::vector<ASR::stmt_t*> copy_in;
                if (!make_private_copies(x, "do", loop_variables, false,
                        private_copies, copy_in, private_array_copies)) {
                    return;
                }
                for (ASR::stmt_t* stmt : copy_in) {
                    nested_lowered_body.push_back(stmt);
                }
            }
            ASR::stmt_t* bounds_block = evaluate_result_bounds_once(heads, loc);
            std::vector<LastPrivateVar> lastprivates;
            ASR::expr_t* last_chunk_flag = nullptr;
            {
                std::vector<ASR::stmt_t*> copy_in;
                bool needs_barrier = false;
                if (!make_lastprivate_copies(x, heads, private_copies, copy_in,
                        needs_barrier, lastprivates)) {
                    return;
                }
                // The parallel region shares the variables that lastprivate
                // clauses of its loops name (see
                // worksharing_lastprivate_names), and one of them may be the
                // iteration variable of this loop without being listed here.
                // The iteration variable of a worksharing loop is private to
                // the loop anyway, so it gets storage of its own.
                for (auto &head : heads) {
                    std::string name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(head.m_v)->m_v);
                    ASR::symbol_t* sym = current_scope->resolve_symbol(name);
                    if (sym == nullptr || private_copies.count(sym)
                            || !is_shared_by_enclosing_region(sym, name)) {
                        continue;
                    }
                    ASR::expr_t* copy = b.Variable(current_scope,
                        current_scope->get_unique_name(name + "_private"),
                        ASRUtils::type_get_past_pointer(ASRUtils::symbol_type(sym)),
                        ASR::intentType::Local);
                    private_copies[sym] = copy;
                    head.m_v = copy;
                }
                for (ASR::stmt_t* stmt : copy_in) {
                    nested_lowered_body.push_back(stmt);
                }
                if (needs_barrier) {
                    nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                        import_omp_runtime_symbol(loc, "gomp_barrier"), nullptr, nullptr, 0, nullptr, false)));
                }
                if (!lastprivates.empty()) {
                    last_chunk_flag = b.Variable(current_scope,
                        current_scope->get_unique_name("omp_last_chunk"),
                        ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)),
                        ASR::intentType::Local);
                    nested_lowered_body.push_back(b.Assignment(last_chunk_flag,
                        b.logical_false()));
                }
            }
            if (!private_copies.empty()) {
                AssociateVarResolverVisitor private_copy_replacer(al, private_copies);
                for (size_t i = 0; i < innermost_loop->n_body; i++) {
                    private_copy_replacer.visit_stmt(*innermost_loop->m_body[i]);
                }
            }

            bool is_scheduled_loop = has_ordered || (has_schedule_clause && schedule_kind != ASR::schedule_typeType::Auto);
            if (is_scheduled_loop) {
                // Instead of manual partitioning, use GOMP loop constructs
                handle_scheduled_loop(heads, schedule_kind, chunk_size, innermost_loop, loc,
                    last_chunk_flag, has_ordered);
            } else {
                // Keep existing manual partitioning logic for default case
                handle_default_loop_partitioning(heads, innermost_loop, loc,
                    last_chunk_flag);
            }
            if (!lastprivates.empty()) {
                // The chunks of a thread follow each other in the order of
                // the iterations, so the thread that executed the last
                // iteration executed no other one after it.
                std::vector<ASR::stmt_t*> assign_last;
                for (const LastPrivateVar &lp : lastprivates) {
                    assign_last.push_back(b.Assignment(b.Var(lp.original),
                        lp.step != nullptr ? b.Add(lp.copy, lp.step) : lp.copy));
                }
                nested_lowered_body.push_back(b.If(last_chunk_flag, assign_last, {}));
            }
            end_result_bounds_scope(bounds_block);

            // Each thread combines its copy before the implicit barrier at the
            // end of the construct, so the value is final once all threads
            // have passed the barrier.
            if (!reduction_combines.empty()) {
                nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                    import_omp_runtime_symbol(loc, "gomp_atomic_start"), nullptr, nullptr, 0, nullptr, false)));
                for (ASR::stmt_t* combine : reduction_combines) {
                    nested_lowered_body.push_back(combine);
                }
                nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                    import_omp_runtime_symbol(loc, "gomp_atomic_end"), nullptr, nullptr, 0, nullptr, false)));
            }
            free_private_array_copies(private_array_copies, loc, nested_lowered_body);

            bool has_nowait = false;
            for (size_t i = 0; i < x.n_clauses; i++) {
                if (ASR::is_a<ASR::OMPNowait_t>(*x.m_clauses[i])) {
                    has_nowait = true;
                    break;
                }
            }

            if (is_scheduled_loop) {
                bool is_static_chunked = !has_ordered
                    && schedule_kind == ASR::schedule_typeType::Static
                    && chunk_size != nullptr;
                if (is_static_chunked) {
                    // schedule(static, chunk) does not start a GOMP loop,
                    // so only emit the implicit barrier when nowait is absent.
                    if (!has_nowait) {
                        nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                            import_omp_runtime_symbol(loc, "gomp_barrier"),
                            nullptr, nullptr, 0, nullptr, false)));
                    }
                } else {
                    // GOMP_loop_end is the implicit barrier of the scheduled loop;
                    // GOMP_loop_end_nowait cleans up without synchronizing.
                    nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                        import_omp_runtime_symbol(loc, has_nowait ? "gomp_loop_end_nowait" : "gomp_loop_end"),
                        nullptr, nullptr, 0, nullptr, false)));
                }
            } else if (x.m_region == ASR::omp_region_typeType::Do && !has_nowait) {
                nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                    import_omp_runtime_symbol(loc, "gomp_barrier"), nullptr, nullptr, 0, nullptr, false)));
            }

            clauses_heirarchial[nesting_lvl].clear();
            remove_original_statement = true;
        }

        struct CollapsedLoopInfo {
            ASR::symbol_t* total_iterations_sym;
            std::vector<ASR::symbol_t*> start_syms;
            std::vector<ASR::symbol_t*> step_syms;
            std::vector<ASR::symbol_t*> length_syms;
        };

        ASR::expr_t* cast_to_integer_type(ASRUtils::ASRBuilder &b,
                ASR::expr_t* expr, ASR::ttype_t* target_type) {
            ASR::ttype_t* expr_t = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(expr));
            int expr_kind = ASRUtils::extract_kind_from_ttype_t(expr_t);
            int target_kind = ASRUtils::extract_kind_from_ttype_t(target_type);
            if (expr_kind == target_kind) {
                return expr;
            }
            return b.i2i_t(expr, target_type);
        }

        CollapsedLoopInfo compute_collapsed_loop_info(
                const std::vector<ASR::do_loop_head_t> &heads,
                const Location &loc) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t* i64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));

            CollapsedLoopInfo info;
            info.total_iterations_sym = nullptr;
            info.start_syms.reserve(heads.size());
            info.step_syms.reserve(heads.size());
            info.length_syms.reserve(heads.size());

            for (size_t i = 0; i < heads.size(); i++) {
                const ASR::do_loop_head_t &head = heads[i];
                ASR::expr_t* start_var = b.Variable(current_scope,
                    current_scope->get_unique_name("omp_loop_start"), i64_type,
                    ASR::intentType::Local, nullptr, ASR::abiType::BindC);
                ASR::symbol_t* start_sym = ASR::down_cast<ASR::Var_t>(start_var)->m_v;
                nested_lowered_body.push_back(b.Assignment(
                    b.Var(start_sym), cast_to_integer_type(b, head.m_start, i64_type)));

                ASR::expr_t* end_var = b.Variable(current_scope,
                    current_scope->get_unique_name("omp_loop_end"), i64_type,
                    ASR::intentType::Local, nullptr, ASR::abiType::BindC);
                ASR::symbol_t* end_sym = ASR::down_cast<ASR::Var_t>(end_var)->m_v;
                nested_lowered_body.push_back(b.Assignment(
                    b.Var(end_sym), cast_to_integer_type(b, head.m_end, i64_type)));

                ASR::symbol_t* step_sym = nullptr;
                ASR::expr_t* raw_length = nullptr;
                if (head.m_increment != nullptr) {
                    ASR::expr_t* step_var = b.Variable(current_scope,
                        current_scope->get_unique_name("omp_loop_step"), i64_type,
                        ASR::intentType::Local, nullptr, ASR::abiType::BindC);
                    step_sym = ASR::down_cast<ASR::Var_t>(step_var)->m_v;
                    nested_lowered_body.push_back(b.Assignment(
                        b.Var(step_sym), cast_to_integer_type(b, head.m_increment, i64_type)));
                    raw_length = b.Div(
                        b.Add(b.Sub(b.Var(end_sym), b.Var(start_sym)), b.Var(step_sym)),
                        b.Var(step_sym));
                } else {
                    raw_length = b.Add(b.Sub(b.Var(end_sym), b.Var(start_sym)), b.i64(1));
                }

                ASR::expr_t* len_var = b.Variable(current_scope,
                    current_scope->get_unique_name("omp_loop_len"), i64_type,
                    ASR::intentType::Local, nullptr, ASR::abiType::BindC);
                ASR::symbol_t* len_sym = ASR::down_cast<ASR::Var_t>(len_var)->m_v;
                nested_lowered_body.push_back(b.Assignment(b.Var(len_sym), raw_length));
                nested_lowered_body.push_back(b.If(
                    b.Lt(b.Var(len_sym), b.i64(0)),
                    {b.Assignment(b.Var(len_sym), b.i64(0))},
                    {}));

                info.start_syms.push_back(start_sym);
                info.step_syms.push_back(step_sym);
                info.length_syms.push_back(len_sym);
            }

            if (heads.size() == 1) {
                info.total_iterations_sym = info.length_syms[0];
            } else {
                ASR::expr_t* total_var = b.Variable(current_scope,
                    current_scope->get_unique_name("omp_total_iters"), i64_type,
                    ASR::intentType::Local, nullptr, ASR::abiType::BindC);
                info.total_iterations_sym = ASR::down_cast<ASR::Var_t>(total_var)->m_v;
                ASR::expr_t* prod = b.Var(info.length_syms[0]);
                for (size_t i = 1; i < info.length_syms.size(); i++) {
                    prod = b.Mul(prod, b.Var(info.length_syms[i]));
                }
                nested_lowered_body.push_back(b.Assignment(
                    b.Var(info.total_iterations_sym), prod));
            }
            return info;
        }

        void emit_unflatten_loop_indices(
                const std::vector<ASR::do_loop_head_t> &heads,
                const CollapsedLoopInfo &info,
                ASR::symbol_t* flat_idx_sym,
                std::vector<ASR::stmt_t*> &loop_body,
                const Location &loc,
                std::vector<ASR::expr_t*> *out_loop_vars = nullptr) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t* i64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));

            for (size_t i = 0; i < heads.size(); i++) {
                const ASR::do_loop_head_t &head = heads[i];
                ASR::expr_t* pos = nullptr;
                if (heads.size() == 1) {
                    pos = b.Var(flat_idx_sym);
                } else if (i == heads.size() - 1) {
                    Vec<ASR::expr_t*> mod_args; mod_args.reserve(al, 2);
                    mod_args.push_back(al, b.Var(flat_idx_sym));
                    mod_args.push_back(al, b.Var(info.length_syms[i]));
                    pos = ASRUtils::EXPR(ASRUtils::make_IntrinsicElementalFunction_t_util(
                        al, loc, 2, mod_args.p, 2, 0, i64_type, nullptr));
                } else {
                    ASR::expr_t* product_of_next_dims = b.Var(info.length_syms[i + 1]);
                    for (size_t j = i + 2; j < heads.size(); j++) {
                        product_of_next_dims = b.Mul(product_of_next_dims,
                            b.Var(info.length_syms[j]));
                    }
                    ASR::expr_t* quot = b.Div(b.Var(flat_idx_sym), product_of_next_dims);
                    if (i == 0) {
                        pos = quot;
                    } else {
                        Vec<ASR::expr_t*> mod_args; mod_args.reserve(al, 2);
                        mod_args.push_back(al, quot);
                        mod_args.push_back(al, b.Var(info.length_syms[i]));
                        pos = ASRUtils::EXPR(ASRUtils::make_IntrinsicElementalFunction_t_util(
                            al, loc, 2, mod_args.p, 2, 0, i64_type, nullptr));
                    }
                }

                ASR::expr_t* computed_i64 = nullptr;
                if (info.step_syms[i] != nullptr) {
                    computed_i64 = b.Add(b.Var(info.start_syms[i]),
                        b.Mul(pos, b.Var(info.step_syms[i])));
                } else {
                    computed_i64 = b.Add(b.Var(info.start_syms[i]), pos);
                }

                ASR::symbol_t* loop_var_sym = current_scope->resolve_symbol(
                    ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(head.m_v)->m_v));
                ASR::ttype_t* loop_var_type = ASRUtils::type_get_past_allocatable_pointer(
                    ASRUtils::symbol_type(loop_var_sym));
                ASR::expr_t* computed_var = cast_to_integer_type(b, computed_i64, loop_var_type);
                loop_body.push_back(b.Assignment(b.Var(loop_var_sym), computed_var));
                if (out_loop_vars != nullptr) {
                    out_loop_vars->push_back(b.Var(loop_var_sym));
                }
            }
        }

        // When `last_chunk_flag` is given, the thread sets it after
        // executing a chunk of iterations that ends with the sequentially
        // last iteration of the loop.
        void handle_scheduled_loop(const std::vector<ASR::do_loop_head_t> &heads, ASR::schedule_typeType schedule_kind, ASR::expr_t* chunk_size,
                ASR::DoLoop_t* innermost_loop, const Location &loc,
                ASR::expr_t* last_chunk_flag, bool has_ordered = false) {
            // This function would handle the scheduled loop using GOMP constructs
            ASRUtils::ASRBuilder b(al, loc);
                ASR::ttype_t* long_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
                
                // Declare loop iteration variables
                ASR::expr_t* start_iter = b.Variable(current_scope, current_scope->get_unique_name("start_iter"), long_type, ASR::intentType::Local);
                ASR::expr_t* end_iter = b.Variable(current_scope, current_scope->get_unique_name("end_iter"), long_type, ASR::intentType::Local);
                ASR::expr_t* while_condition = b.Variable(current_scope, current_scope->get_unique_name("while_condition"), ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 1)), ASR::intentType::Local);
                // Calculate total iterations for collapsed loops
                CollapsedLoopInfo loop_info = compute_collapsed_loop_info(heads, loc);
                
                // Convert chunk_size to long if provided; otherwise use the
                // OpenMP default: 1 for dynamic/guided (libgomp spins forever
                // on chunk_size == 0) and 0 for static (divide evenly).
                ASR::expr_t* chunk_long = nullptr;
                if (chunk_size != nullptr) {
                    ASR::expr_t* chunk_tmp = b.Variable(current_scope,
                        current_scope->get_unique_name("omp_chunk_size"), long_type,
                        ASR::intentType::Local, nullptr, ASR::abiType::BindC);
                    nested_lowered_body.push_back(b.Assignment(
                        chunk_tmp, cast_to_integer_type(b, chunk_size, long_type)));
                    chunk_long = chunk_tmp;
                } else if (schedule_kind == ASR::schedule_typeType::Dynamic ||
                           schedule_kind == ASR::schedule_typeType::Guided) {
                    chunk_long = b.i64(1);
                } else {
                    chunk_long = b.i64(0);
                }
                
                // schedule(static, chunk) deals the chunks to the threads in
                // round-robin order, which GOMP_loop_static_start does not
                // guarantee (libomp ignores its chunk size), so each thread
                // walks its own chunks. Ordered loops must still go through
                // GOMP_loop_ordered_* so GOMP_ordered_start/end can order them.
                bool is_static_chunked = !has_ordered
                    && schedule_kind == ASR::schedule_typeType::Static
                    && chunk_size != nullptr;
                ASR::expr_t* chunk_var = nullptr;
                ASR::expr_t* stride_var = nullptr;
                if (is_static_chunked) {
                    ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                    chunk_var = b.Variable(current_scope, current_scope->get_unique_name("chunk"), long_type, ASR::intentType::Local);
                    stride_var = b.Variable(current_scope, current_scope->get_unique_name("stride"), long_type, ASR::intentType::Local);
                    ASR::symbol_t* num_threads_sym = import_omp_runtime_symbol(loc, "omp_get_num_threads");
                    ASR::symbol_t* thread_num_sym = import_omp_runtime_symbol(loc, "omp_get_thread_num");
                    ASR::expr_t* num_threads = ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc,
                        num_threads_sym, num_threads_sym,
                        nullptr, 0, int_type, nullptr, nullptr));
                    ASR::expr_t* thread_num = ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc,
                        thread_num_sym, thread_num_sym,
                        nullptr, 0, int_type, nullptr, nullptr));
                    nested_lowered_body.push_back(b.Assignment(chunk_var, chunk_long));
                    nested_lowered_body.push_back(b.Assignment(stride_var, b.Mul(chunk_var, b.i2i_t(num_threads, long_type))));
                    nested_lowered_body.push_back(b.Assignment(start_iter, b.Mul(chunk_var, b.i2i_t(thread_num, long_type))));
                }

                // Choose appropriate GOMP function based on schedule type
                std::string gomp_start_func;
                std::string gomp_next_func;
                bool is_runtime = false;
                std::string gomp_prefix = has_ordered ? "gomp_loop_ordered_" : "gomp_loop_";

                if (schedule_kind == ASR::schedule_typeType::Static ||
                        schedule_kind == ASR::schedule_typeType::Auto) {
                    gomp_start_func = gomp_prefix + "static_start";
                    gomp_next_func = gomp_prefix + "static_next";
                } else if (schedule_kind == ASR::schedule_typeType::Dynamic) {
                    gomp_start_func = gomp_prefix + "dynamic_start";
                    gomp_next_func = gomp_prefix + "dynamic_next";
                } else if (schedule_kind == ASR::schedule_typeType::Guided) {
                    gomp_start_func = gomp_prefix + "guided_start";
                    gomp_next_func = gomp_prefix + "guided_next";
                } else if (schedule_kind == ASR::schedule_typeType::Runtime) {
                    gomp_start_func = gomp_prefix + "runtime_start";
                    gomp_next_func = gomp_prefix + "runtime_next";
                    is_runtime = true;
                }
                
                // Create arguments for GOMP_loop_*_start call
                Vec<ASR::call_arg_t> start_args; start_args.reserve(al, 6);
                
                // Arguments: start, end, incr, chunk_size, start_iter, end_iter
                ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = b.i64(0); // start from 0
                ASR::call_arg_t arg2; arg2.loc = loc; arg2.m_value = b.Var(loop_info.total_iterations_sym); // total iterations
                ASR::call_arg_t arg3; arg3.loc = loc; arg3.m_value = b.i64(1); // increment
                ASR::call_arg_t arg4; arg4.loc = loc; arg4.m_value = chunk_long; // chunk size
                ASR::call_arg_t arg5; arg5.loc = loc; arg5.m_value = start_iter; // output: start iteration
                ASR::call_arg_t arg6; arg6.loc = loc; arg6.m_value = end_iter; // output: end iteration
                
                start_args.push_back(al, arg1);
                start_args.push_back(al, arg2);
                start_args.push_back(al, arg3);
                if(!is_runtime) {
                    start_args.push_back(al, arg4);
                }
                start_args.push_back(al, arg5);
                start_args.push_back(al, arg6);
                
                // Call GOMP_loop_*_start
                
                if (!is_static_chunked) {
                    nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_Assignment_t(al, loc, while_condition,
                        ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc,
                            import_omp_runtime_symbol(loc, gomp_start_func), nullptr, start_args.p, start_args.n,
                            ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 1)), nullptr,  nullptr)), nullptr, 0, false, false, false)));
                }
                
                // Create the scheduled loop using GOMP_loop_*_next
                Vec<ASR::stmt_t*> while_body;
                
                // Inside the while loop, convert linear iteration to multi-dimensional indices
                ASR::expr_t* I = b.Variable(current_scope, current_scope->get_unique_name("I"), long_type, ASR::intentType::Local);
                ASR::symbol_t* I_sym = ASR::down_cast<ASR::Var_t>(I)->m_v;
                
                // Create nested loop to iterate from start_iter to end_iter-1
                std::vector<ASR::stmt_t*> iteration_body;
                emit_unflatten_loop_indices(heads, loop_info, I_sym, iteration_body, loc);
                
                // Add the innermost loop's body
                for (size_t i = 0; i < innermost_loop->n_body; i++) {
                    for (ASR::stmt_t* stmt : lower_nested_stmt(innermost_loop->m_body[i])) {
                        iteration_body.push_back(stmt);
                    }
                    if (failed()) return;
                }
                
                // Create the inner loop that processes the assigned chunk
                ASR::stmt_t* inner_loop = b.DoLoop(I, start_iter, b.Sub(end_iter, b.i64(1)),
                    iteration_body, nullptr, innermost_loop->m_name);
                ASR::stmt_t* set_last_chunk_flag = nullptr;
                if (last_chunk_flag != nullptr) {
                    set_last_chunk_flag = b.If(
                        b.Eq(end_iter, b.Var(loop_info.total_iterations_sym)),
                        {b.Assignment(last_chunk_flag, b.logical_true())}, {});
                }
                if (is_static_chunked) {
                    // do while (start_iter < total_iterations)
                    //     end_iter = min(start_iter + chunk, total_iterations)
                    //     <inner_loop>
                    //     start_iter = start_iter + chunk * num_threads
                    while_body.reserve(al, 5);
                    while_body.push_back(al, b.Assignment(end_iter, b.Add(start_iter, chunk_var)));
                    while_body.push_back(al, b.If(b.Gt(end_iter, b.Var(loop_info.total_iterations_sym)),
                        {b.Assignment(end_iter, b.Var(loop_info.total_iterations_sym))}, {}));
                    while_body.push_back(al, inner_loop);
                    if (set_last_chunk_flag != nullptr) {
                        while_body.push_back(al, set_last_chunk_flag);
                    }
                    while_body.push_back(al, b.Assignment(start_iter, b.Add(start_iter, stride_var)));
                    nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_WhileLoop_t(al, loc, nullptr,
                        b.Lt(start_iter, b.Var(loop_info.total_iterations_sym)), while_body.p, while_body.n, nullptr, 0)));
                    return;
                }
                while_body.reserve(al, 3);
                while_body.push_back(al, inner_loop);
                if (set_last_chunk_flag != nullptr) {
                    while_body.push_back(al, set_last_chunk_flag);
                }
                
                // Create arguments for GOMP_loop_*_next call
                Vec<ASR::call_arg_t> next_args; next_args.reserve(al, 2);
                ASR::call_arg_t next_arg1; next_arg1.loc = loc; next_arg1.m_value = start_iter;
                ASR::call_arg_t next_arg2; next_arg2.loc = loc; next_arg2.m_value = end_iter;
                next_args.push_back(al, next_arg1);
                next_args.push_back(al, next_arg2);
                
                // Create the while loop: while (GOMP_loop_*_next(&start_iter, &end_iter))
                ASR::symbol_t* gomp_next_sym = import_omp_runtime_symbol(loc, gomp_next_func);
                ASR::expr_t* loop_condition = ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc,
                    gomp_next_sym, gomp_next_sym,
                    next_args.p, next_args.n, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 1)), nullptr, nullptr));
                while_body.push_back(al, b.Assignment(while_condition, loop_condition));
                ASR::stmt_t* while_stmt = ASRUtils::STMT(ASR::make_WhileLoop_t(al, loc, nullptr, while_condition, 
                    while_body.p, while_body.n, nullptr, 0));
                
                nested_lowered_body.push_back(while_stmt);
        }

        // The partitioning of the iterations uses each bound of the loop
        // several times. A bound that references a function whose result is
        // finalized (F2018 7.5.6.3 p5) is evaluated once, into a variable of
        // the thread, at the start of a BLOCK whose statement is appended to
        // nested_lowered_body and returned (nullptr if there is no such
        // bound). end_result_bounds_scope then moves what the thread does
        // for the loop into the BLOCK, so that the results are finalized
        // after the thread has executed its part of the loop.
        ASR::stmt_t* evaluate_result_bounds_once(
                std::vector<ASR::do_loop_head_t> &heads, const Location &loc) {
            std::vector<ASR::expr_t**> header;
            for (auto &head : heads) {
                for (ASR::expr_t** bound : {&head.m_start, &head.m_end,
                        &head.m_increment}) {
                    if (*bound != nullptr &&
                            references_function_results(*bound)) {
                        header.push_back(bound);
                    }
                }
            }
            ASR::stmt_t* block = make_function_result_header_block(al,
                current_scope, loc, header, {});
            if (block != nullptr) {
                nested_lowered_body.push_back(block);
            }
            return block;
        }

        // Moves the statements of nested_lowered_body that follow `block`,
        // made by evaluate_result_bounds_once, to the end of the BLOCK.
        void end_result_bounds_scope(ASR::stmt_t* block) {
            if (block == nullptr) {
                return;
            }
            auto it = std::find(nested_lowered_body.begin(),
                nested_lowered_body.end(), block);
            LCOMPILERS_ASSERT(it != nested_lowered_body.end());
            ASR::Block_t* b = ASR::down_cast<ASR::Block_t>(
                ASR::down_cast<ASR::BlockCall_t>(block)->m_m);
            Vec<ASR::stmt_t*> body;
            body.reserve(al, b->n_body + (nested_lowered_body.end() - it));
            for (size_t i = 0; i < b->n_body; i++) {
                body.push_back(al, b->m_body[i]);
            }
            for (auto stmt = it + 1; stmt != nested_lowered_body.end(); stmt++) {
                body.push_back(al, *stmt);
            }
            b->m_body = body.p;
            b->n_body = body.size();
            nested_lowered_body.erase(it + 1, nested_lowered_body.end());
        }

        // When `last_chunk_flag` is given, the thread sets it after
        // executing a nonempty chunk of iterations that ends with the
        // sequentially last iteration of the loop.
        void handle_default_loop_partitioning(const std::vector<ASR::do_loop_head_t> &heads, ASR::DoLoop_t* innermost_loop, const Location &loc,
                ASR::expr_t* last_chunk_flag) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t* i32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASR::ttype_t* i64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));

            // Step 4: Calculate total iterations for collapsed loops
            CollapsedLoopInfo loop_info = compute_collapsed_loop_info(heads, loc);

            // Step 5: Declare partitioning variables
            ASR::expr_t* start = b.Variable(current_scope, current_scope->get_unique_name("start"), i64_type, ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            ASR::expr_t* end = b.Variable(current_scope, current_scope->get_unique_name("end"), i64_type, ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            ASR::expr_t* num_threads = b.Variable(current_scope, current_scope->get_unique_name("num_threads"), i64_type, ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            ASR::expr_t* chunk = b.Variable(current_scope, current_scope->get_unique_name("chunk"), i64_type, ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            ASR::expr_t* leftovers = b.Variable(current_scope, current_scope->get_unique_name("leftovers"), i64_type, ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            ASR::expr_t* thread_num = b.Variable(current_scope, current_scope->get_unique_name("thread_num"), i64_type, ASR::intentType::Local, nullptr, ASR::abiType::BindC);


            // Step 6: Add partitioning logic to fn_body
            ASR::symbol_t* num_threads_sym = import_omp_runtime_symbol(loc, "omp_get_num_threads");
            ASR::symbol_t* thread_num_sym = import_omp_runtime_symbol(loc, "omp_get_thread_num");
            nested_lowered_body.push_back(b.Assignment(num_threads,
                cast_to_integer_type(b,
                    ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc, num_threads_sym,
                        num_threads_sym, nullptr, 0, i32_type, nullptr, nullptr)),
                    i64_type)));
            nested_lowered_body.push_back(b.Assignment(chunk, b.Div(b.Var(loop_info.total_iterations_sym), num_threads)));
            Vec<ASR::expr_t*> mod_args; mod_args.reserve(al, 2);
            mod_args.push_back(al, b.Var(loop_info.total_iterations_sym));
            mod_args.push_back(al, num_threads);
            nested_lowered_body.push_back(b.Assignment(leftovers,
                ASRUtils::EXPR(ASRUtils::make_IntrinsicElementalFunction_t_util(al, loc, 2, mod_args.p, 2, 0, i64_type, nullptr))));
            nested_lowered_body.push_back(b.Assignment(thread_num,
                cast_to_integer_type(b,
                    ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc, thread_num_sym,
                        thread_num_sym, nullptr, 0, i32_type, nullptr, nullptr)),
                    i64_type)));
            nested_lowered_body.push_back(b.Assignment(start, b.Mul(chunk, thread_num)));
            nested_lowered_body.push_back(b.If(b.Lt(thread_num, leftovers),
                {b.Assignment(start, b.Add(start, thread_num))},
                {b.Assignment(start, b.Add(start, leftovers))}));
            nested_lowered_body.push_back(b.Assignment(end, b.Add(start, chunk)));
            nested_lowered_body.push_back(b.If(b.Lt(thread_num, leftovers),
                {b.Assignment(end, b.Add(end, b.i64(1)))},
                {}));
            

            // For a positive, unit-stride i32 range the zero-based trip count
            // fits in i32, including the final increment and empty partitions.
            // Narrow the partition once instead of truncating every subscript.
            const auto &head = heads.front();
            int64_t first, step;
            auto is_end_minus_one = [](ASR::expr_t *e) -> bool {
                if (!e || !ASR::is_a<ASR::IntegerBinOp_t>(*e)) return false;
                auto *bop = ASR::down_cast<ASR::IntegerBinOp_t>(e);
                int64_t rhs = 0;
                return bop->m_op == ASR::binopType::Sub &&
                    ASRUtils::extract_value(bop->m_right, rhs) && rhs == 1;
            };
            const bool narrow = pass_options.fast && heads.size() == 1
                && ASRUtils::is_integer(*ASRUtils::expr_type(head.m_v))
                && ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(head.m_v)) == 4
                && ASRUtils::is_integer(*ASRUtils::expr_type(head.m_end))
                && ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(head.m_end)) == 4
                && ASRUtils::extract_value(head.m_start, first)
                && (first > 0 || (first == 0 && is_end_minus_one(head.m_end)))
                && first <= std::numeric_limits<int32_t>::max()
                && (!head.m_increment || (ASRUtils::extract_value(head.m_increment, step) && step == 1));
            ASR::ttype_t *index_type = narrow ? i32_type : i64_type;
            ASR::expr_t* I = b.Variable(current_scope, current_scope->get_unique_name("I"), index_type, ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            std::vector<ASR::stmt_t*> loop_body;
            ASR::expr_t* chunk_start = start;
            ASR::expr_t *last = b.Sub(end, b.i64(1));
            if (narrow) {
                start = cast_to_integer_type(b, start, i32_type);
                last = cast_to_integer_type(b, last, i32_type);
                ASR::symbol_t *index = current_scope->resolve_symbol(
                    ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(head.m_v)->m_v));
                loop_body.push_back(b.Assignment(b.Var(index), b.Add(b.i32(first), I)));
            } else {
                emit_unflatten_loop_indices(heads, loop_info, ASR::down_cast<ASR::Var_t>(I)->m_v, loop_body, loc);
            }

            // Add the innermost loop's body
            for (size_t i = 0; i < innermost_loop->n_body; i++) {
                for (ASR::stmt_t* stmt : lower_nested_stmt(innermost_loop->m_body[i])) {
                    loop_body.push_back(stmt);
                }
                if (failed()) return;
            }

            // Create the DoLoop statement (start to end - 1)
            ASR::stmt_t* do_loop_stmt = b.DoLoop(I, start, last,
                loop_body, nullptr, innermost_loop->m_name);
            nested_lowered_body.push_back(do_loop_stmt);
            if (last_chunk_flag != nullptr) {
                nested_lowered_body.push_back(b.If(
                    b.And(b.Lt(chunk_start, end),
                        b.Eq(end, b.Var(loop_info.total_iterations_sym))),
                    {b.Assignment(last_chunk_flag, b.logical_true())}, {}));
            }
        }

        static constexpr int64_t DO_CONCURRENT_PARALLEL_THRESHOLD = 1024;

        class SerialFastPathCollector :
            public ASRUtils::BlockBodyWalkVisitor<SerialFastPathCollector>
        {
        public:
            SymbolTable* outer_scope;
            std::set<SymbolTable*> block_scopes;
            std::vector<ASR::symbol_t*> vars;
            std::unordered_set<ASR::symbol_t*> seen_vars;
            std::unordered_set<ASR::symbol_t*> modified;
            bool unsupported = false;

            explicit SerialFastPathCollector(SymbolTable* outer_scope_)
                : outer_scope(outer_scope_) {}

            ASR::symbol_t* root_var_symbol(ASR::expr_t* e) const {
                while (e != nullptr) {
                    if (ASR::is_a<ASR::Var_t>(*e)) {
                        return ASR::down_cast<ASR::Var_t>(e)->m_v;
                    } else if (ASR::is_a<ASR::ArrayItem_t>(*e)) {
                        e = ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
                    } else if (ASR::is_a<ASR::ArraySection_t>(*e)) {
                        e = ASR::down_cast<ASR::ArraySection_t>(e)->m_v;
                    } else if (ASR::is_a<ASR::StructInstanceMember_t>(*e)) {
                        e = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v;
                    } else if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*e)) {
                        e = ASR::down_cast<ASR::ArrayPhysicalCast_t>(e)->m_arg;
                    } else if (ASR::is_a<ASR::StringSection_t>(*e)) {
                        e = ASR::down_cast<ASR::StringSection_t>(e)->m_arg;
                    } else if (ASR::is_a<ASR::StringItem_t>(*e)) {
                        e = ASR::down_cast<ASR::StringItem_t>(e)->m_arg;
                    } else {
                        return nullptr;
                    }
                }
                return nullptr;
            }

            void mark_modified_expr(ASR::expr_t* e) {
                if (ASR::symbol_t* sym = root_var_symbol(e)) {
                    modified.insert(sym);
                }
            }

            void visit_BlockCall(const ASR::BlockCall_t &x) {
                ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(x.m_m);
                block_scopes.insert(block->m_symtab);
                ASRUtils::BlockBodyWalkVisitor<SerialFastPathCollector>::visit_BlockCall(x);
                block_scopes.erase(block->m_symtab);
            }

            void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &/*x*/) {
                unsupported = true;
            }

            void visit_OMPRegion(const ASR::OMPRegion_t &/*x*/) {
                unsupported = true;
            }

            void visit_BindReference(const ASR::BindReference_t &/*x*/) {
                unsupported = true;
            }

            void visit_Assignment(const ASR::Assignment_t &x) {
                mark_modified_expr(x.m_target);
                ASRUtils::BlockBodyWalkVisitor<SerialFastPathCollector>::visit_Assignment(x);
            }

            void visit_DoLoop(const ASR::DoLoop_t &x) {
                mark_modified_expr(x.m_head.m_v);
                ASRUtils::BlockBodyWalkVisitor<SerialFastPathCollector>::visit_DoLoop(x);
            }

            void visit_Allocate(const ASR::Allocate_t &x) {
                for (size_t i = 0; i < x.n_args; i++) {
                    mark_modified_expr(x.m_args[i].m_a);
                }
                ASRUtils::BlockBodyWalkVisitor<SerialFastPathCollector>::visit_Allocate(x);
            }

            void visit_ExplicitDeallocate(const ASR::ExplicitDeallocate_t &x) {
                for (size_t i = 0; i < x.n_vars; i++) {
                    mark_modified_expr(x.m_vars[i]);
                }
                ASRUtils::BlockBodyWalkVisitor<SerialFastPathCollector>::visit_ExplicitDeallocate(x);
            }

            void visit_ImplicitDeallocate(const ASR::ImplicitDeallocate_t &x) {
                for (size_t i = 0; i < x.n_vars; i++) {
                    mark_modified_expr(x.m_vars[i]);
                }
                ASRUtils::BlockBodyWalkVisitor<SerialFastPathCollector>::visit_ImplicitDeallocate(x);
            }

            template <typename CallT>
            void mark_call_modified_args(const CallT &x) {
                ASR::symbol_t* target = ASRUtils::symbol_get_past_external(x.m_name);
                ASR::Function_t* fn = ASR::is_a<ASR::Function_t>(*target)
                    ? ASR::down_cast<ASR::Function_t>(target) : nullptr;
                for (size_t i = 0; i < x.n_args; i++) {
                    if (x.m_args[i].m_value == nullptr) continue;
                    bool is_read_only = false;
                    if (fn != nullptr && i < fn->n_args
                            && ASR::is_a<ASR::Var_t>(*fn->m_args[i])) {
                        ASR::symbol_t* dsym = ASR::down_cast<ASR::Var_t>(fn->m_args[i])->m_v;
                        if (ASR::is_a<ASR::Variable_t>(*dsym)
                                && ASR::down_cast<ASR::Variable_t>(dsym)->m_intent
                                    == ASR::intentType::In) {
                            is_read_only = true;
                        }
                    }
                    if (!is_read_only) {
                        mark_modified_expr(x.m_args[i].m_value);
                    }
                }
            }

            template <typename CallT>
            void check_and_mark_call(const CallT &x) {
                ASR::symbol_t* target = ASRUtils::symbol_get_past_external(x.m_name);
                if (target == nullptr) {
                    unsupported = true;
                    return;
                }
                if (ASR::is_a<ASR::Variable_t>(*target)) {
                    unsupported = true;
                    return;
                }
                if (ASR::is_a<ASR::Function_t>(*target)) {
                    ASR::symbol_t* owner = ASRUtils::get_asr_owner(target);
                    if (owner != nullptr && (ASR::is_a<ASR::Function_t>(*owner)
                            || ASR::is_a<ASR::Program_t>(*owner))) {
                        unsupported = true;
                        return;
                    }
                    if (is_dummy_procedure(target)) {
                        unsupported = true;
                        return;
                    }
                }
                mark_call_modified_args(x);
            }

            void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
                check_and_mark_call(x);
                ASRUtils::BlockBodyWalkVisitor<SerialFastPathCollector>::visit_SubroutineCall(x);
            }

            void visit_FunctionCall(const ASR::FunctionCall_t &x) {
                check_and_mark_call(x);
                ASRUtils::BlockBodyWalkVisitor<SerialFastPathCollector>::visit_FunctionCall(x);
            }

            void visit_Var(const ASR::Var_t &x) {
                ASR::symbol_t* v = x.m_v;
                if (v == nullptr) return;
                SymbolTable* sym_parent = ASRUtils::symbol_parent_symtab(v);
                if (block_scopes.count(sym_parent)) return;
                ASR::symbol_t* target = ASRUtils::symbol_get_past_external(v);
                if (!ASR::is_a<ASR::Variable_t>(*target)) return;
                ASR::symbol_t* owner = ASRUtils::get_asr_owner(target);
                if (owner != nullptr && ASR::is_a<ASR::Module_t>(*owner)) return;
                if (sym_parent != outer_scope) {
                    unsupported = true;
                    return;
                }
                if (seen_vars.insert(v).second) {
                    vars.push_back(v);
                }
            }
        };

        // Outlines the serial fast-path DoLoop of a host do concurrent region
        // into an internal Source-ABI helper subroutine with no OpenMP calls,
        // so LLVM can apply Fortran noalias/readonly optimizations to the
        // serial loop even though the enclosing procedure calls GOMP_parallel.
        // Returns nullptr when any referenced variable cannot be cleanly passed
        // as a Fortran dummy argument (falling back to the inline serial loop).
        ASR::stmt_t* try_outline_do_concurrent_serial_helper(
                const Location &loc, const ASR::OMPRegion_t &x,
                ASR::stmt_t* serial_loop,
                const std::vector<ASR::DoLoop_t*> &loops,
                SymbolTable* outer_scope) {
            if (is_block_scope(outer_scope) || outer_scope->parent == nullptr) {
                return nullptr;
            }

            SerialFastPathCollector collector(outer_scope);
            collector.visit_stmt(*serial_loop);
            if (collector.unsupported) return nullptr;

            // Transitively collect outer_scope variables referenced in the
            // declared types (e.g. symbolic array bounds) of captured variables.
            for (size_t i = 0; i < collector.vars.size(); i++) {
                ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(collector.vars[i]);
                collector.visit_ttype(*v->m_type);
                if (collector.unsupported) return nullptr;
            }
            if (collector.vars.empty()) return nullptr;

            std::unordered_set<std::string> private_names;
            for (ASR::DoLoop_t* lp : loops) {
                if (lp->m_head.m_v != nullptr && ASR::is_a<ASR::Var_t>(*lp->m_head.m_v)) {
                    private_names.insert(ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(lp->m_head.m_v)->m_v));
                }
            }
            for (size_t i = 0; i < x.n_clauses; i++) {
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPPrivate) {
                    ASR::OMPPrivate_t* pc = ASR::down_cast<ASR::OMPPrivate_t>(x.m_clauses[i]);
                    for (size_t j = 0; j < pc->n_vars; j++) {
                        if (ASR::is_a<ASR::Var_t>(*pc->m_vars[j])) {
                            private_names.insert(ASRUtils::symbol_name(
                                ASR::down_cast<ASR::Var_t>(pc->m_vars[j])->m_v));
                        }
                    }
                }
            }

            // Variables referenced in any captured variable's type must be
            // passed as dummies (not privatized as locals).
            SerialFastPathCollector type_ref_collector(outer_scope);
            for (ASR::symbol_t* sym : collector.vars) {
                type_ref_collector.visit_ttype(*ASR::down_cast<ASR::Variable_t>(sym)->m_type);
            }

            std::vector<ASR::symbol_t*> param_syms;
            std::vector<ASR::symbol_t*> local_syms;
            std::vector<ASR::symbol_t*> dummy_syms;
            for (ASR::symbol_t* sym : collector.vars) {
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
                if (var->m_presence == ASR::presenceType::Optional
                        || var->m_target_attr || var->m_is_volatile
                        || var->m_is_asynchronous || var->m_common_block != nullptr
                        || ASRUtils::is_host_associated(*var)
                        || var->m_storage == ASR::storage_typeType::Save
                        || ASRUtils::is_pointer(var->m_type)
                        || ASRUtils::is_allocatable(var->m_type)
                        || ASRUtils::is_assumed_size_array(var->m_type)
                        || ASR::is_a<ASR::FunctionType_t>(*var->m_type)
                        || ASRUtils::is_class_type(ASRUtils::extract_type(var->m_type))
                        || ASRUtils::is_character(*var->m_type)) {
                    return nullptr;
                }
                if (var->m_type_declaration != nullptr) {
                    ASR::symbol_t* td_target = ASRUtils::symbol_get_past_external(
                        var->m_type_declaration);
                    ASR::symbol_t* td_owner = ASRUtils::get_asr_owner(td_target);
                    if (td_owner != nullptr && !ASR::is_a<ASR::Module_t>(*td_owner)) {
                        // A procedure-local derived type (including nested-vars
                        // frames) would be copied to a distinct Struct_t symbol
                        // at TU scope and fail call argument type equality.
                        return nullptr;
                    }
                }
                if (var->m_storage == ASR::storage_typeType::Parameter) {
                    if (var->m_value == nullptr || ASRUtils::is_array(var->m_type)
                            || ASRUtils::is_struct(*ASRUtils::extract_type(var->m_type))) {
                        return nullptr;
                    }
                    param_syms.push_back(sym);
                    continue;
                }
                std::string name = ASRUtils::symbol_name(sym);
                if (private_names.count(name) && !type_ref_collector.seen_vars.count(sym)
                        && !ASRUtils::is_array(var->m_type)) {
                    local_syms.push_back(sym);
                } else {
                    dummy_syms.push_back(sym);
                }
            }
            if (dummy_syms.empty()) return nullptr;

            SymbolTable* tu_scope = outer_scope;
            while (tu_scope->parent != nullptr) {
                tu_scope = tu_scope->parent;
            }
            SymbolTable* helper_scope = al.make_new<SymbolTable>(tu_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASRUtils::ExprStmtDuplicator dup(al);

            for (ASR::symbol_t* orig_sym : param_syms) {
                ASR::Variable_t* orig_var = ASR::down_cast<ASR::Variable_t>(orig_sym);
                ASR::ttype_t* dup_type = dup.duplicate_ttype(orig_var->m_type);
                ASR::expr_t* sym_val = dup.duplicate_expr(orig_var->m_value);
                ASR::expr_t* val = dup.duplicate_expr(orig_var->m_value);
                ASR::symbol_t* param = ASR::down_cast<ASR::symbol_t>(
                    ASRUtils::make_Variable_t_util(al, loc, helper_scope,
                        orig_var->m_name, nullptr, 0, ASR::intentType::Local,
                        sym_val, val, ASR::storage_typeType::Parameter,
                        dup_type, nullptr, ASR::abiType::Source,
                        ASR::accessType::Public, ASR::presenceType::Required,
                        false, false, false, nullptr, false, false, false,
                        ASR::pass_attrType::NotMethod, nullptr));
                helper_scope->add_symbol(orig_var->m_name, param);
            }

            auto declare_in_helper = [&](ASR::symbol_t* orig_sym, ASR::intentType intent) -> ASR::expr_t* {
                ASR::Variable_t* orig_var = ASR::down_cast<ASR::Variable_t>(orig_sym);
                ASR::ttype_t* dup_type = dup.duplicate_ttype(orig_var->m_type);
                ASR::symbol_t* decl = nullptr;
                if (orig_var->m_type_declaration != nullptr) {
                    decl = outline_type_declaration(orig_var->m_type_declaration, helper_scope);
                    if (failed()) return nullptr;
                }
                ASR::expr_t* var_expr = b.Variable(helper_scope,
                    std::string(orig_var->m_name), dup_type, intent, decl,
                    ASR::abiType::Source);
                ASR::Variable_t* new_var = ASR::down_cast<ASR::Variable_t>(
                    ASR::down_cast<ASR::Var_t>(var_expr)->m_v);
                new_var->m_contiguous_attr = orig_var->m_contiguous_attr;
                return var_expr;
            };

            for (ASR::symbol_t* orig_sym : local_syms) {
                if (declare_in_helper(orig_sym, ASR::intentType::Local) == nullptr) {
                    return nullptr;
                }
            }

            Vec<ASR::expr_t*> fn_args;
            fn_args.reserve(al, dummy_syms.size());
            std::vector<ASR::Variable_t*> helper_dummies;
            helper_dummies.reserve(dummy_syms.size());
            for (ASR::symbol_t* orig_sym : dummy_syms) {
                ASR::Variable_t* orig_var = ASR::down_cast<ASR::Variable_t>(orig_sym);
                ASR::intentType intent = (orig_var->m_intent == ASR::intentType::In
                        || !collector.modified.count(orig_sym))
                    ? ASR::intentType::In : ASR::intentType::InOut;
                ASR::expr_t* arg_expr = declare_in_helper(orig_sym, intent);
                if (arg_expr == nullptr) return nullptr;
                fn_args.push_back(al, arg_expr);
                helper_dummies.push_back(ASR::down_cast<ASR::Variable_t>(
                    ASR::down_cast<ASR::Var_t>(arg_expr)->m_v));
            }

            ASR::stmt_t* helper_loop = dup.duplicate_stmt(serial_loop);
            DoConcurrentStatementVisitor stmt_visitor(al, helper_scope, program_procedure_copies);
            stmt_visitor.current_expr = nullptr;
            for (ASR::Variable_t* d : helper_dummies) {
                stmt_visitor.visit_ttype(*d->m_type);
                if (failed()) return nullptr;
            }
            stmt_visitor.visit_stmt(*helper_loop);
            if (failed()) return nullptr;

            Vec<ASR::stmt_t*> fn_body;
            fn_body.reserve(al, 1);
            fn_body.push_back(al, helper_loop);

            std::string fn_name = tu_scope->get_unique_name("lcompilers_dc_serial");
            ASR::symbol_t* helper_fn = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Function_t_util(al, loc, helper_scope,
                    s2c(al, fn_name), nullptr, 0, fn_args.p, fn_args.n,
                    fn_body.p, fn_body.n, nullptr, ASR::abiType::Source,
                    ASR::accessType::Private, ASR::deftypeType::Implementation,
                    nullptr, false, false, false, false, false, nullptr, 0,
                    false, false, false, nullptr));
            tu_scope->add_symbol(fn_name, helper_fn);

            Vec<ASR::call_arg_t> call_args;
            call_args.reserve(al, dummy_syms.size());
            for (ASR::symbol_t* orig_sym : dummy_syms) {
                ASR::call_arg_t ca;
                ca.loc = loc;
                ca.m_value = b.Var(orig_sym);
                call_args.push_back(al, ca);
            }
            ASR::stmt_t* call_stmt = ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, helper_fn, helper_fn, call_args.p, call_args.n,
                nullptr, false));
            ASRUtils::rematch_call_args(al, *ASR::down_cast<ASR::SubroutineCall_t>(call_stmt));
            return call_stmt;
        }

        bool is_do_concurrent_host_fastpath_candidate(const ASR::OMPRegion_t &x,
                int &collapse_levels) const {
            if (outline_depth > 0) return false;
            if (x.m_region != ASR::omp_region_typeType::ParallelDo) return false;
            bool has_independent = false;
            collapse_levels = 1;
            for (size_t i = 0; i < x.n_clauses; i++) {
                switch (x.m_clauses[i]->type) {
                    case ASR::omp_clauseType::OMPIndependent:
                        has_independent = true;
                        break;
                    case ASR::omp_clauseType::OMPCollapse: {
                        int64_t cl = 1;
                        if (ASRUtils::extract_int64_from_constant(
                                ASR::down_cast<ASR::OMPCollapse_t>(x.m_clauses[i])->m_count, cl)
                                && cl >= 1) {
                            collapse_levels = static_cast<int>(cl);
                        }
                        break;
                    }
                    case ASR::omp_clauseType::OMPShared:
                    case ASR::omp_clauseType::OMPPrivate:
                    case ASR::omp_clauseType::OMPReduction:
                        break;
                    default:
                        return false;
                }
            }
            if (!has_independent) return false;
            if (x.n_body != 1 || !ASR::is_a<ASR::DoLoop_t>(*x.m_body[0])) {
                return false;
            }
            return true;
        }

        void visit_OMPParallelDo(const ASR::OMPRegion_t &x) {
            int collapse_levels = 1;
            if (!is_do_concurrent_host_fastpath_candidate(x, collapse_levels)) {
                visit_OMPParallel(x);
                return;
            }

            // Duplicate the serial loop nest before visit_OMPParallel mutates
            // x.m_body in place for the outlined parallel function.
            ASRUtils::ExprStmtDuplicator dup(al);
            ASR::stmt_t* serial_loop = dup.duplicate_stmt(x.m_body[0]);
            std::vector<ASR::DoLoop_t*> loops = collapsed_loop_nest(
                serial_loop, collapse_levels);
            std::vector<ASR::do_loop_head_t> check_heads;
            check_heads.reserve(loops.size());
            bool valid_heads = !loops.empty();
            bool bounds_have_call = false;
            auto expr_has_call = [](ASR::expr_t* e) {
                if (e == nullptr) return false;
                PassUtils::FunctionCallFinder finder;
                finder.visit_expr(*e);
                return finder.found;
            };
            for (ASR::DoLoop_t* lp : loops) {
                if (lp->m_head.m_start == nullptr || lp->m_head.m_end == nullptr
                        || lp->n_orelse > 0) {
                    valid_heads = false;
                    break;
                }
                ASR::ttype_t* start_t = ASRUtils::type_get_past_allocatable_pointer(
                    ASRUtils::expr_type(lp->m_head.m_start));
                ASR::ttype_t* end_t = ASRUtils::type_get_past_allocatable_pointer(
                    ASRUtils::expr_type(lp->m_head.m_end));
                if (!ASRUtils::is_integer(*start_t) || !ASRUtils::is_integer(*end_t)) {
                    valid_heads = false;
                    break;
                }
                if (lp->m_head.m_increment != nullptr) {
                    ASR::ttype_t* inc_t = ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(lp->m_head.m_increment));
                    if (!ASRUtils::is_integer(*inc_t)) {
                        valid_heads = false;
                        break;
                    }
                }
                if (expr_has_call(lp->m_head.m_start)
                        || expr_has_call(lp->m_head.m_end)
                        || expr_has_call(lp->m_head.m_increment)) {
                    bounds_have_call = true;
                }
                ASR::do_loop_head_t h = lp->m_head;
                h.m_start = dup.duplicate_expr(lp->m_head.m_start);
                h.m_end = dup.duplicate_expr(lp->m_head.m_end);
                if (lp->m_head.m_increment != nullptr) {
                    h.m_increment = dup.duplicate_expr(lp->m_head.m_increment);
                }
                check_heads.push_back(h);
            }
            if (!valid_heads) {
                visit_OMPParallel(x);
                return;
            }

            const Location &loc = x.base.base.loc;
            SymbolTable* outer_scope = current_scope;

            // Outline the serial fast-path loop into a Source-ABI helper with
            // no OpenMP calls before visit_OMPParallel mutates x.m_body, so
            // LLVM can preserve Fortran noalias/readonly optimizations on the
            // serial path. Falls back to inline serial_loop when not eligible.
            ASR::stmt_t* serial_stmt = try_outline_do_concurrent_serial_helper(
                loc, x, serial_loop, loops, outer_scope);
            if (failed()) return;
            if (serial_stmt == nullptr) {
                serial_stmt = serial_loop;
            }

            // Scope the parallel launch (thread_data struct and its array
            // descriptors) in a Block inside the parallel branch so the
            // serial fast path pays zero allocation/deallocation overhead.
            SymbolTable* parallel_scope = al.make_new<SymbolTable>(outer_scope);
            std::string block_name = outer_scope->get_unique_name(
                "__lcompilers_omp_parallel_block");
            ASR::asr_t* block_asr = ASR::make_Block_t(al, loc, parallel_scope,
                s2c(al, block_name), nullptr, 0);
            parallel_scope->asr_owner = block_asr;
            ASR::symbol_t* parallel_block_sym = ASR::down_cast<ASR::symbol_t>(block_asr);
            ASR::Block_t* parallel_block = ASR::down_cast<ASR::Block_t>(parallel_block_sym);
            outer_scope->add_symbol(block_name, parallel_block_sym);

            std::vector<ASR::stmt_t*> hoisted_present_stmts;
            std::vector<ASR::stmt_t*> saved_body = std::move(nested_lowered_body);
            nested_lowered_body.clear();
            current_scope = parallel_scope;
            visit_OMPParallel(x, &hoisted_present_stmts, outer_scope);
            current_scope = outer_scope;
            if (failed()) return;

            Vec<ASR::stmt_t*> block_body;
            block_body.reserve(al, nested_lowered_body.size());
            for (ASR::stmt_t* stmt : nested_lowered_body) {
                block_body.push_back(al, stmt);
            }
            parallel_block->m_body = block_body.p;
            parallel_block->n_body = block_body.size();
            prepend_frame_bindings(parallel_scope, parallel_block->m_body,
                parallel_block->n_body);
            ASR::stmt_t* parallel_block_call = ASRUtils::STMT(
                ASR::make_BlockCall_t(al, loc, -1, parallel_block_sym));

            ASRUtils::ASRBuilder b(al, loc);
            ASR::symbol_t* omp_in_parallel_sym = import_omp_runtime_symbol(loc, "omp_in_parallel");
            LCOMPILERS_ASSERT(omp_in_parallel_sym != nullptr);

            ASR::ttype_t* logical_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
            ASR::expr_t* run_parallel = b.Variable(current_scope,
                current_scope->get_unique_name("__lcompilers_omp_run_parallel"),
                logical_type, ASR::intentType::Local);

            std::vector<ASR::stmt_t*> outer_stmts = std::move(saved_body);
            for (ASR::stmt_t* stmt : hoisted_present_stmts) {
                outer_stmts.push_back(stmt);
            }
            ASR::expr_t* in_parallel_call = ASRUtils::EXPR(ASR::make_FunctionCall_t(
                al, loc, omp_in_parallel_sym, omp_in_parallel_sym,
                nullptr, 0, logical_type, nullptr, nullptr));
            if (bounds_have_call) {
                // Avoid re-evaluating loop bounds that contain function calls
                // (e.g. finalizable function results or non-trivial calls).
                outer_stmts.push_back(b.Assignment(run_parallel, b.Not(in_parallel_call)));
            } else {
                outer_stmts.push_back(b.Assignment(run_parallel, b.logical_false()));

                nested_lowered_body.clear();
                CollapsedLoopInfo loop_info = compute_collapsed_loop_info(check_heads, loc);
                nested_lowered_body.push_back(b.Assignment(
                    run_parallel,
                    b.GtE(b.Var(loop_info.total_iterations_sym),
                          b.i64(DO_CONCURRENT_PARALLEL_THRESHOLD))));
                std::vector<ASR::stmt_t*> check_body = std::move(nested_lowered_body);

                outer_stmts.push_back(b.If(b.Not(in_parallel_call), check_body, {}));
            }
            outer_stmts.push_back(b.If(run_parallel, {parallel_block_call}, {serial_stmt}));

            nested_lowered_body = std::move(outer_stmts);
            remove_original_statement = true;
        }

        void visit_OMPTask(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            Location loc = x.base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);
            
            // Collect involved symbols for the task
            std::set<std::string> hoisted_present_flags = hoist_present_calls(x);
            std::map<std::string, std::pair<ASR::ttype_t*, ASR::expr_t*>> task_involved_symbols;
            InvolvedSymbolsCollector c(al, task_involved_symbols);
            c.visit_OMPRegion(x);
            
            for(auto it: task_involved_symbols) {
                c.variable_accessibility[it.first] = is_shared_or_default_variable(it.first, x) && !(c.variable_accessibility[it.first] == ASR::omp_clauseType::OMPPrivate)?
                    ASR::omp_clauseType::OMPShared :
                    ASR::omp_clauseType::OMPPrivate;

                for (size_t i = 0; i < x.n_clauses; i++) {
                    if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPFirstPrivate) {
                        ASR::OMPFirstPrivate_t* firstprivate_clause = ASR::down_cast<ASR::OMPFirstPrivate_t>(x.m_clauses[i]);
                        for (size_t j = 0; j < firstprivate_clause->n_vars; j++) {
                            if (ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(firstprivate_clause->m_vars[j])->m_v) == it.first) {
                                c.variable_accessibility[it.first] = ASR::omp_clauseType::OMPFirstPrivate;
                            }
                        }
                    }
                }
            }
            mark_optional_and_present_vars(c, hoisted_present_flags);
            collect_private_arrays(x, c);
            // Create thread data module for task
            std::pair<std::string, ASR::symbol_t*> task_data_module = create_thread_data_module_omp(&c, loc, "task_data_struct", false);
            if (failed()) return;
            // Create required modules (iso_c_binding and omp_lib)
            std::vector<ASR::symbol_t*> module_symbols = create_modules_for_lcompilers_function(loc);

            // Create external symbol for the task data module
            ASR::symbol_t* task_data_ext_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al, loc,
                current_scope, ASRUtils::symbol_name(task_data_module.second), task_data_module.second, 
                s2c(al, task_data_module.first), nullptr, 0, ASRUtils::symbol_name(task_data_module.second), 
                ASR::accessType::Public));
            current_scope->add_symbol(ASRUtils::symbol_name(task_data_module.second), task_data_ext_sym);
            
            // Create task data variable
            ASR::expr_t* task_data_expr = b.Variable(current_scope, current_scope->get_unique_name("task_data"), 
                ASRUtils::make_StructType_t_util(al, loc, task_data_ext_sym, true), ASR::intentType::Local, task_data_ext_sym);
            
            // Create task pointer variable
            ASR::expr_t* task_ptr_expr = b.Variable(current_scope, current_scope->get_unique_name("task_data_ptr"), 
                ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified)), ASR::intentType::Local);
            
            // Pack data
            std::vector<std::string> array_variables;
            pack_data_to_thread_data_omp(loc, current_scope, task_data_module, task_data_expr, array_variables, &c);
            
            // task_ptr = c_loc(task_data)
            nested_lowered_body.push_back(b.Assignment(
                task_ptr_expr,
                ASRUtils::EXPR(ASR::make_PointerToCPtr_t(al, loc,
                    ASRUtils::EXPR(ASR::make_GetPointer_t(al, loc, task_data_expr, 
                        ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, ASRUtils::expr_type(task_data_expr))), nullptr)),
                    ASRUtils::expr_type(task_ptr_expr), nullptr))
            ));
            
            // Create task function
            ASR::symbol_t* task_function = create_lcompilers_function_for_task(loc, x, task_data_module.first, module_symbols,&c);
            if (failed()) return;
            
            // Create interface for task function
            ASR::Function_t* task_func = ASR::down_cast<ASR::Function_t>(task_function);
            ASR::symbol_t* task_interface = create_interface_lcompilers_function(task_func);
            
            // Create c_funloc(task_function)
            ASR::Function_t* task_interface_func = ASR::down_cast<ASR::Function_t>(task_interface);
            ASR::expr_t* c_funloc = ASRUtils::EXPR(ASR::make_PointerToCPtr_t(al, loc,
                                    ASRUtils::EXPR(ASR::make_GetPointer_t(al, loc,
                                    b.Var(task_interface), ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, 
                                    task_interface_func->m_function_signature)), nullptr)),
                                    ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified)), nullptr));
            
            // Constants for GOMP_task call
            // GOMP_task copies arg_size bytes of the task data, so the size
            // must be the struct's size as laid out by the code generator,
            // including the padding between members and at the end.
            ASR::expr_t* data_size = ASRUtils::EXPR(ASR::make_SizeOfType_t(al, loc,
                ASRUtils::expr_type(task_data_expr),
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8)), nullptr));
            // arg_align only aligns libgomp's copy of the data and may be
            // larger than the struct's alignment. No member type the task
            // data holds is aligned to more than 16 bytes.
            ASR::expr_t* data_align = b.i64(16);
            ASR::ttype_t* c_bool_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 1));
            ASR::expr_t* if_cond = nullptr;
            for (size_t i = 0; i < x.n_clauses; i++) {
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPIf) {
                    if_cond = ASR::down_cast<ASR::OMPIf_t>(x.m_clauses[i])->m_condition;
                    break;
                }
            }
            ASR::expr_t* if_clause = b.bool_t(true, c_bool_type); // Always create task (c_bool kind)
            if (if_cond != nullptr) {
                ASR::expr_t* omp_task_if = b.Variable(
                    current_scope,
                    current_scope->get_unique_name("omp_task_if"),
                    c_bool_type, ASR::intentType::Local);
                Vec<ASR::stmt_t*> if_body; if_body.reserve(al, 1);
                if_body.push_back(al, b.Assignment(omp_task_if, b.bool_t(true, c_bool_type)));
                Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 1);
                else_body.push_back(al, b.Assignment(omp_task_if, b.bool_t(false, c_bool_type)));
                ASR::stmt_t* if_stmt = ASRUtils::STMT(
                    ASR::make_If_t(al, loc, nullptr, if_cond,
                        if_body.p, if_body.n, else_body.p, else_body.n));
                if (outline_depth > 0) {
                    DoConcurrentStatementVisitor stmt_visitor(al, current_scope, program_procedure_copies);
                    stmt_visitor.current_expr = nullptr;
                    stmt_visitor.visit_stmt(*if_stmt);
                    if (failed()) return;
                }
                nested_lowered_body.push_back(if_stmt);
                if_clause = omp_task_if;
            }
            ASR::expr_t* flags = b.i32(0);      // No special flags
            Vec<ASR::call_arg_t> task_call_args; 
            task_call_args.reserve(al, 8);
            ASR::ttype_t *type_ = ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified));
            ASR::expr_t *tmp_1 = ASRUtils::EXPR(ASR::make_PointerNullConstant_t(al, loc, type_, nullptr));
            ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = c_funloc;
            ASR::call_arg_t arg2; arg2.loc = loc; arg2.m_value = task_ptr_expr;
            ASR::call_arg_t arg3; arg3.loc = loc; arg3.m_value = tmp_1;
            ASR::call_arg_t arg4; arg4.loc = loc; arg4.m_value = data_size;
            ASR::call_arg_t arg5; arg5.loc = loc; arg5.m_value = data_align;
            ASR::call_arg_t arg6; arg6.loc = loc; arg6.m_value = if_clause;
            ASR::call_arg_t arg7; arg7.loc = loc; arg7.m_value = flags;
            ASR::call_arg_t arg8; arg8.loc = loc; arg8.m_value = tmp_1;
            
            task_call_args.push_back(al, arg1); task_call_args.push_back(al, arg2);
            task_call_args.push_back(al, arg3); task_call_args.push_back(al, arg4);
            task_call_args.push_back(al, arg5); task_call_args.push_back(al, arg6);
            task_call_args.push_back(al, arg7); task_call_args.push_back(al, arg8);
            
            // Generate GOMP_task call
            nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc, 
                import_omp_runtime_symbol(loc, "gomp_task"), nullptr, task_call_args.p, task_call_args.n, nullptr, false)));
            
            clauses_heirarchial[nesting_lvl].clear();
            remove_original_statement = true;
        }

        // Add this helper function to create task functions
        ASR::symbol_t* create_lcompilers_function_for_task(const Location &loc, const ASR::OMPRegion_t &x,
                    const std::string &thread_data_module_name,
                    std::vector<ASR::symbol_t*> &module_symbols, InvolvedSymbolsCollector* c) {
            
            SymbolTable* current_scope_copy = current_scope;
            while (current_scope->parent != nullptr) {
                current_scope = current_scope->parent;
            }
            
            // Create function scope
            current_scope = al.make_new<SymbolTable>(current_scope);
            involved_symbols_collector_map[current_scope] = c;
            std::map<std::string, std::pair<ASR::ttype_t*, ASR::expr_t*>> &involved_symbols = c->symbols;
            
            // Load required modules
            std::string unsupported_sym_name = import_all(ASR::down_cast<ASR::Module_t>(module_symbols[0]));
            LCOMPILERS_ASSERT(unsupported_sym_name == "");
            import_omp_runtime_symbol(loc, "gomp_task");
            ASR::symbol_t* mod_sym = create_module(loc, thread_data_module_name);
            LCOMPILERS_ASSERT(mod_sym != nullptr && ASR::is_a<ASR::Module_t>(*mod_sym));
            unsupported_sym_name = import_all(ASR::down_cast<ASR::Module_t>(mod_sym));
            LCOMPILERS_ASSERT(unsupported_sym_name == "");
            
            ASRUtils::ASRBuilder b(al, loc);
            ASR::symbol_t* thread_data_sym = current_scope->get_symbol("task_data_struct" + thread_data_module_name.substr(23));
            
            // Create data parameter
            ASR::expr_t* data_expr = b.Variable(current_scope, current_scope->get_unique_name("__lcompilers_omp_task_data"), 
                ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified)), ASR::intentType::Unspecified, nullptr, ASR::abiType::BindC, true);
            
            // Create tdata variable: `type(thread_data), pointer :: tdata`
            ASR::expr_t* tdata_expr = b.Variable(current_scope, current_scope->get_unique_name("__lcompilers_omp_task_data_ptr"), 
                ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, ASRUtils::make_StructType_t_util(al, loc, thread_data_sym, true))),
                ASR::intentType::Local, thread_data_sym, ASR::abiType::BindC);
                        
            Vec<ASR::stmt_t*> fn_body; 
            fn_body.reserve(al, x.n_body + 10);
            fn_body.push_back(al, b.CPtrToPointer(data_expr, tdata_expr));
            
            Vec<ASR::expr_t*> fn_args; 
            fn_args.reserve(al, 1);
            fn_args.push_back(al, data_expr);
            

            for (auto it : involved_symbols) {
                bool is_shared = c->variable_accessibility[it.first] == ASR::omp_clauseType::OMPShared;
                ASR::ttype_t* var_type = it.second.first;
                
                // For task constructs, shared variables should use pointer approach similar to parallel
                if (c->assumed_size_arrays.count(it.first)) {
                    var_type = build_outlined_assumed_size_type(loc, it.first, var_type, c);
                } else if (c->descriptor_strings.count(it.first)) {
                    var_type = descriptor_string_pointer_type(var_type);
                } else if (is_shared && !ASRUtils::is_array(var_type) && !ASRUtils::is_pointer(var_type)) {
                    // Declare as pointer for shared non-array, non-pointer variables
                    var_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                        ASRUtils::type_get_past_allocatable(var_type)));
                }
                ASR::symbol_t* declaration = involved_type_declaration(it.second.second);
                if (failed()) return nullptr;
                declaration = outline_type_declaration(declaration, current_scope);
                ASR::expr_t* var = b.Variable(current_scope, it.first, var_type, ASR::intentType::Local, declaration, ASR::abiType::BindC);
                LCOMPILERS_ASSERT(var != nullptr);
                if (ASRUtils::is_array(var_type) && ASRUtils::is_pointer(var_type)
                        && !is_program_pointer_array(current_scope_copy, it.first)) {
                    pass_pointer_arrays.insert(ASR::down_cast<ASR::Var_t>(var)->m_v);
                    if (is_local_allocatable_array(current_scope_copy, it.first)) {
                        pass_allocatable_arrays.insert(ASR::down_cast<ASR::Var_t>(var)->m_v);
                    }
                } else if (c->descriptor_strings.count(it.first)
                        && !is_program_pointer_string(current_scope_copy, it.first)) {
                    pass_pointer_strings.insert(ASR::down_cast<ASR::Var_t>(var)->m_v);
                }
            }
            
            declare_named_constants(loc, x, c);
            if (failed()) return nullptr;
            unpack_data_from_thread_data_omp(loc, thread_data_module_name, tdata_expr, fn_body, c, "task_data_struct");
            if (failed()) return nullptr;

            OutlineScope outline_scope(outline_depth);
            visit_OMPBody(&x, fn_body);
            if (failed()) return nullptr;
            deallocate_private_arrays(loc, c, fn_body);
            deallocate_packed_allocatable_scalars(loc, c, thread_data_sym, tdata_expr, fn_body);
            prepend_frame_bindings(current_scope, fn_body);
            
            // Create function
            std::string fn_name = current_scope->parent->get_unique_name("lcompilers_task_func");
            ASR::symbol_t* function = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Function_t_util(al, loc, current_scope,
                s2c(al, fn_name), nullptr, 0, fn_args.p, fn_args.n,
                fn_body.p, fn_body.n, nullptr, ASR::abiType::BindC,
                ASR::accessType::Public, ASR::deftypeType::Implementation,
                nullptr, false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr));
            
            current_scope->parent->add_symbol(ASRUtils::symbol_name(function), function);
            current_scope = current_scope_copy;
            clauses_heirarchial[nesting_lvl].clear();
            return function;
        }

        void visit_OMPSections(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            Location loc = x.base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);

            DoConcurrentStatementVisitor stmt_visitor(al, current_scope, program_procedure_copies);
            stmt_visitor.current_expr = nullptr;
            
            // Count the number of sections in the body
            size_t num_sections = 0;
            for (size_t i = 0; i < x.n_body; i++) {
                if (ASR::is_a<ASR::OMPRegion_t>(*x.m_body[i])) {
                    ASR::OMPRegion_t* nested_region = ASR::down_cast<ASR::OMPRegion_t>(x.m_body[i]);
                    if (nested_region->m_region == ASR::omp_region_typeType::Section) {
                        num_sections++;
                    }
                }
            }
            
            if (num_sections == 0) {
                throw LCompilersException("OpenMP sections construct must contain at least one section");
            }
            
            // Declare section_id variable for GOMP_sections_start/next
            ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASR::expr_t* section_id = b.Variable(current_scope, current_scope->get_unique_name("section_id"), 
                                                int_type, ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            
            // Call GOMP_sections_start(num_sections) and assign to section_id
            Vec<ASR::call_arg_t> start_args; start_args.reserve(al, 1);
            ASR::call_arg_t start_arg;
            start_arg.loc = loc;
            start_arg.m_value = b.i32(num_sections);
            start_args.push_back(al, start_arg);
            
            nested_lowered_body.push_back(b.Assignment(section_id,
                ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc, 
                    import_omp_runtime_symbol(loc, "gomp_sections_start"),
                    nullptr, 
                    start_args.p, start_args.n, int_type, nullptr, nullptr))));
            
            // Create the while loop body: while (section_id != 0)
            Vec<ASR::stmt_t*> while_body; while_body.reserve(al, num_sections + 2);
            
            // Build switch-like if-else chain for sections
            size_t section_counter = 1;
            
            for (size_t i = 0; i < x.n_body; i++) {
                if (ASR::is_a<ASR::OMPRegion_t>(*x.m_body[i])) {
                    ASR::OMPRegion_t* nested_region = ASR::down_cast<ASR::OMPRegion_t>(x.m_body[i]);
                    if (nested_region->m_region == ASR::omp_region_typeType::Section) {
                        // Create condition for this section: section_id == section_counter
                        ASR::expr_t* case_condition = b.Eq(section_id, b.i32(section_counter));
                        
                        // Create body for this section
                        Vec<ASR::stmt_t*> section_body; section_body.reserve(al, nested_region->n_body);
                        std::vector<ASR::stmt_t*> section_body_s; section_body_s.reserve(nested_region->n_body);
                        visit_OMPBody(nested_region, section_body);
                        if (failed()) return;
                        for(size_t k=0;k<section_body.size();k++) {
                            section_body_s.push_back(section_body[k]);
                        }
                        // Create if statement for this section
                        ASR::stmt_t* section_if = b.If(case_condition, section_body_s, {});
                        while_body.push_back(al, section_if);
                        
                        section_counter++;
                    }
                }
            }
            
            // Call GOMP_sections_next() to get next section
            while_body.push_back(al, b.Assignment(section_id,
                ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc,
                    import_omp_runtime_symbol(loc, "gomp_sections_next"),
                    nullptr,
                    nullptr, 0, int_type, nullptr, nullptr))));
            
            // Create while loop: while (section_id != 0)
            ASR::expr_t* while_condition = b.NotEq(section_id, b.i32(0));
            ASR::stmt_t* while_loop = ASRUtils::STMT(ASR::make_WhileLoop_t(al, loc, nullptr, 
                while_condition, while_body.p, while_body.n, nullptr, 0));
            
            // Each thread that runs sections of the construct has its own
            // copy of the private variables
            std::map<ASR::symbol_t*, ASR::expr_t*> private_copies;
            std::vector<ASR::stmt_t*> copy_in;
            std::vector<ASR::expr_t*> private_array_copies;
            if (!make_private_copies(x, "sections", {}, false,
                    private_copies, copy_in, private_array_copies)) {
                return;
            }
            if (!private_copies.empty()) {
                AssociateVarResolverVisitor private_copy_replacer(al, private_copies);
                private_copy_replacer.visit_stmt(*while_loop);
                nested_lowered_body.insert(nested_lowered_body.begin(),
                    copy_in.begin(), copy_in.end());
            }
            nested_lowered_body.push_back(while_loop);
            free_private_array_copies(private_array_copies, loc, nested_lowered_body);
            
            // Call GOMP_sections_end()
            nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                import_omp_runtime_symbol(loc, "gomp_sections_end"), nullptr, nullptr, 0, nullptr, false)));
            
            clauses_heirarchial[nesting_lvl].clear();
            remove_original_statement = true;
        }

        void visit_OMPSection(/*const ASR::OMPRegion_t &x */) {
            /* This is intentionally being left here
            All the sections are handled inside the visit_OMPSections function, 
            this method is kept for any specific rocessing for any section , if required can be done in future*/
        }

        void visit_OMPParallelSections(const ASR::OMPRegion_t &x) {
            visit_OMPParallel(x);
        }

        void visit_OMPSingleThread(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            Location loc = x.base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);

            // Restrict execution to thread 0
            ASR::symbol_t* thread_num_sym = import_omp_runtime_symbol(loc, "omp_get_thread_num");
            ASR::expr_t* condition = b.Eq(b.i32(0),
                            ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc, thread_num_sym,
                            thread_num_sym, nullptr, 0, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr, nullptr)));
            Vec<ASR::stmt_t*> single_body;
            single_body.reserve(al, x.n_body);
            // Process body, handling nested OMPRegions recursively
            DoConcurrentStatementVisitor stmt_visitor(al, current_scope, program_procedure_copies);
            stmt_visitor.current_expr = nullptr;
            visit_OMPBody(&x, single_body);
            if (failed()) return;
            // The thread that runs the construct has its own copy of the
            // private variables
            std::map<ASR::symbol_t*, ASR::expr_t*> private_copies;
            std::vector<ASR::stmt_t*> single_body_s;
            std::vector<ASR::expr_t*> private_array_copies;
            if (!make_private_copies(x, "single", {}, false,
                    private_copies, single_body_s, private_array_copies)) {
                return;
            }
            if (!private_copies.empty()) {
                AssociateVarResolverVisitor private_copy_replacer(al, private_copies);
                for (size_t i = 0; i < single_body.size(); i++) {
                    private_copy_replacer.visit_stmt(*single_body[i]);
                }
            }
            for(size_t i=0;i<single_body.size();i++){
                single_body_s.push_back(single_body[i]);
            }
            free_private_array_copies(private_array_copies, loc, single_body_s);

            // Create if statement for single region
            nested_lowered_body.push_back(b.If(condition, single_body_s, {}));

            // Single (and workshare lowered to Single) has an implicit barrier
            // at the end unless nowait is specified; master has no barrier.
            if (x.m_region == ASR::omp_region_typeType::Single) {
                bool has_nowait = false;
                for (size_t i = 0; i < x.n_clauses; i++) {
                    if (ASR::is_a<ASR::OMPNowait_t>(*x.m_clauses[i])) {
                        has_nowait = true;
                        break;
                    }
                }
                if (!has_nowait) {
                    Vec<ASR::call_arg_t> barrier_args;
                    barrier_args.reserve(al, 0);
                    nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(
                        al, loc, import_omp_runtime_symbol(loc, "gomp_barrier"),
                        nullptr, barrier_args.p, barrier_args.n, nullptr, false)));
                }
            }

            remove_original_statement = true;
        }

        // Whether `sym`, named `name` in the current scope, is the original
        // shared by the threads of an enclosing region. The region was
        // outlined into a function, whose scope may enclose the current one
        // through BLOCKs. A variable of such a BLOCK is not the shared
        // original.
        bool is_shared_by_enclosing_region(ASR::symbol_t* sym,
                const std::string &name) {
            SymbolTable* region_scope = current_scope;
            bool block_local = false;
            while (is_block_scope(region_scope)) {
                if (ASRUtils::symbol_parent_symtab(sym) == region_scope) {
                    block_local = true;
                }
                region_scope = region_scope->parent;
            }
            auto collector = involved_symbols_collector_map.find(region_scope);
            if (block_local || collector == involved_symbols_collector_map.end()
                    || collector->second == nullptr) {
                return false;
            }
            auto accessibility = collector->second->variable_accessibility.find(name);
            return accessibility != collector->second->variable_accessibility.end()
                && accessibility->second == ASR::omp_clauseType::OMPShared;
        }

        // Whether a construct lowered inline can give the thread a copy of the
        // array `sym`, named `name` in the current scope. A pointer array of
        // the program has no storage to copy, an assumed-size array has no
        // size, and an array whose descriptor the threads share (one that the
        // region allocates or deallocates) was already replaced in the body
        // by a member of the thread data.
        bool can_copy_private_array(ASR::symbol_t* sym, const std::string &name) {
            ASR::ttype_t* type = ASRUtils::symbol_type(ASRUtils::symbol_get_past_external(sym));
            if (!ASRUtils::is_array(type) || is_program_pointer_array(current_scope, name)) {
                return false;
            }
            ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(
                ASRUtils::type_get_past_allocatable_pointer(type));
            if (array_type->m_physical_type
                        == ASR::array_physical_typeType::UnboundedPointerArray
                    || array_type->m_physical_type
                        == ASR::array_physical_typeType::AssumedRankArray) {
                return false;
            }
            if (!(ASR::is_a<ASR::Integer_t>(*array_type->m_type)
                    || ASR::is_a<ASR::Real_t>(*array_type->m_type)
                    || ASR::is_a<ASR::Complex_t>(*array_type->m_type)
                    || ASR::is_a<ASR::Logical_t>(*array_type->m_type))) {
                return false;
            }
            auto members = program_procedure_copies.shared_descriptor_members.find(
                enclosing_non_block_scope(current_scope));
            return members == program_procedure_copies.shared_descriptor_members.end()
                || members->second.count(name) == 0;
        }

        // Declares a copy of the array `original_sym`, named `name` in the
        // current scope, that the thread owns, and adds the statements that
        // allocate it with the bounds of the original to `stmts`:
        //     if (<the original has storage>) then
        //         allocate(copy(lbound(original):ubound(original)))
        //         copy = original    ! with copy_data
        //     else
        //         nullify(copy)
        //     end if
        ASR::expr_t* make_private_array_copy(ASR::symbol_t* original_sym,
                const std::string &name, const std::string &suffix,
                const Location &loc, std::vector<ASR::stmt_t*> &stmts,
                bool copy_data = false) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t* original_type = ASRUtils::symbol_type(original_sym);
            // The body may reallocate its copy of an allocatable array
            bool is_allocatable = ASR::is_a<ASR::Allocatable_t>(*original_type);
            ASR::expr_t* copy = b.Variable(current_scope,
                current_scope->get_unique_name(name + suffix),
                is_allocatable ? original_type : descriptor_pointer_type(original_type),
                ASR::intentType::Local, nullptr,
                is_allocatable ? ASR::abiType::Source : ASR::abiType::BindC);
            ASR::expr_t* original = resolve_shared_descriptor_expr(current_scope, name, loc);
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(original_type);
            Vec<ASR::dimension_t> dims; dims.reserve(al, n_dims);
            ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            for (size_t d = 0; d < n_dims; d++) {
                ASR::dimension_t dim;
                dim.loc = loc;
                dim.m_start = b.ArrayLBound(original, d + 1);
                dim.m_length = b.ArraySize(original, b.i32(d + 1), int_type);
                dims.push_back(al, dim);
            }
            std::vector<ASR::stmt_t*> allocate_copy = {b.Allocate(copy, dims.p, dims.n)};
            if (copy_data) {
                allocate_copy.push_back(b.Assignment(copy, original));
            }
            if (is_allocatable) {
                stmts.push_back(b.If(make_allocated_check(loc, original), allocate_copy, {}));
            } else if (ASRUtils::is_pointer(original_type)) {
                Vec<ASR::expr_t*> copies;
                copies.reserve(al, 1);
                copies.push_back(al, copy);
                stmts.push_back(b.If(make_associated_check(loc, original), allocate_copy,
                    {ASRUtils::STMT(ASR::make_Nullify_t(al, loc, copies.p, copies.n))}));
            } else {
                stmts.insert(stmts.end(), allocate_copy.begin(), allocate_copy.end());
            }
            return copy;
        }

        // Adds to `stmts` the statements that free the copies made by
        // make_private_array_copy at the end of the construct
        void free_private_array_copies(const std::vector<ASR::expr_t*> &copies,
                const Location &loc, std::vector<ASR::stmt_t*> &stmts) {
            ASRUtils::ASRBuilder b(al, loc);
            for (ASR::expr_t* copy : copies) {
                ASR::expr_t* has_storage = ASRUtils::is_allocatable(ASRUtils::expr_type(copy))
                    ? make_allocated_check(loc, copy) : make_associated_check(loc, copy);
                stmts.push_back(b.If(has_storage, {b.Deallocate(copy)}, {}));
            }
        }

        // The private and firstprivate clauses of a construct that the
        // pass lowers inline, in the function the thread runs, give the
        // thread storage of its own for each listed scalar and array (OpenMP
        // 5.2, 5.4.3 and 5.4.4): the thread may share the original with the
        // other threads of an enclosing parallel region, which was outlined
        // into a function. Each copy is added to `private_copies`, for the
        // body to use instead of the original, and a firstprivate copy is
        // initialized from the original by a statement added to `copy_in`.
        // The variables named in `excluded` keep using the original. The
        // copies of arrays are also added to `array_copies`, for
        // free_private_array_copies to free after the construct. A private
        // variable of another type, or an array that the pass cannot copy (see
        // can_copy_private_array), is not copied yet (#13032). When
        // `reject_unsupported` is set, such a variable is rejected when the
        // threads of an enclosing region share it, or when it is static
        // storage (a module variable or a saved variable of a procedure)
        // that threads calling the procedure share; otherwise it keeps
        // using the original. Returns false after reporting an error.
        bool make_private_copies(const ASR::OMPRegion_t &x,
                const std::string &construct,
                const std::set<std::string> &excluded, bool reject_unsupported,
                std::map<ASR::symbol_t*, ASR::expr_t*> &private_copies,
                std::vector<ASR::stmt_t*> &copy_in,
                std::vector<ASR::expr_t*> &array_copies) {
            ASRUtils::ASRBuilder b(al, x.base.base.loc);
            for (size_t i = 0; i < x.n_clauses; i++) {
                ASR::expr_t** vars = nullptr;
                size_t n_vars = 0;
                bool first_private = false;
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPPrivate) {
                    ASR::OMPPrivate_t* c = ASR::down_cast<ASR::OMPPrivate_t>(x.m_clauses[i]);
                    vars = c->m_vars;
                    n_vars = c->n_vars;
                } else if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPFirstPrivate) {
                    ASR::OMPFirstPrivate_t* c = ASR::down_cast<ASR::OMPFirstPrivate_t>(x.m_clauses[i]);
                    vars = c->m_vars;
                    n_vars = c->n_vars;
                    first_private = true;
                }
                for (size_t j = 0; j < n_vars; j++) {
                    if (!ASR::is_a<ASR::Var_t>(*vars[j])) continue;
                    std::string name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(vars[j])->m_v);
                    if (excluded.count(name)) continue;
                    ASR::symbol_t* sym = current_scope->resolve_symbol(name);
                    if (sym == nullptr || private_copies.count(sym)) continue;
                    ASR::symbol_t* target = ASRUtils::symbol_get_past_external(sym);
                    if (!ASR::is_a<ASR::Variable_t>(*target)) continue;
                    ASR::ttype_t* type = ASRUtils::symbol_type(target);
                    if (!reject_unsupported && can_copy_private_array(sym, name)) {
                        ASR::expr_t* copy = make_private_array_copy(sym, name,
                            "_" + construct + "_private", x.base.base.loc, copy_in,
                            first_private);
                        private_copies[sym] = copy;
                        array_copies.push_back(copy);
                        continue;
                    }
                    bool shared = is_shared_by_enclosing_region(sym, name);
                    // In an outlined function, a shared scalar is a pointer
                    // to the original
                    if (shared && ASR::is_a<ASR::Pointer_t>(*type)) {
                        type = ASR::down_cast<ASR::Pointer_t>(type)->m_type;
                    }
                    if (!(ASR::is_a<ASR::Integer_t>(*type) || ASR::is_a<ASR::Real_t>(*type)
                            || ASR::is_a<ASR::Complex_t>(*type)
                            || ASR::is_a<ASR::Logical_t>(*type))) {
                        if (!reject_unsupported) continue;
                        // A variable of a module, or a variable of a procedure
                        // with the save attribute, is one storage that every
                        // thread running the procedure uses, even when the
                        // construct is not inside a parallel region of its own
                        // procedure. A variable of the main program is not: the
                        // main program runs on one thread, except in a parallel
                        // region, which was outlined into a function.
                        ASR::symbol_t* owner = ASRUtils::get_asr_owner(target);
                        while (owner != nullptr && (ASR::is_a<ASR::Block_t>(*owner) ||
                                ASR::is_a<ASR::AssociateBlock_t>(*owner))) {
                            owner = ASRUtils::get_asr_owner(owner);
                        }
                        ASR::storage_typeType storage
                            = ASR::down_cast<ASR::Variable_t>(target)->m_storage;
                        bool module_variable = owner != nullptr
                            && ASR::is_a<ASR::Module_t>(*owner);
                        bool saved_variable = owner != nullptr
                            && ASR::is_a<ASR::Function_t>(*owner)
                            && storage == ASR::storage_typeType::Save;
                        bool static_storage = storage != ASR::storage_typeType::Threadprivate
                            && (module_variable || saved_variable);
                        if (shared || static_storage) {
                            std::string reason = shared ? "inside a parallel region"
                                : module_variable ? "declared in a module"
                                : "with the save attribute";
                            program_procedure_copies.failed = true;
                            program_procedure_copies.diagnostics.message_label(
                                "private variable '" + name + "' of a " + construct
                                + " construct " + reason + " is not supported yet",
                                {vars[j]->base.loc},
                                "only an integer, real, complex or logical scalar is supported here",
                                diag::Level::Error, diag::Stage::ASRPass);
                            return false;
                        }
                        continue;
                    }
                    ASR::expr_t* copy = b.Variable(current_scope,
                        current_scope->get_unique_name(name + "_" + construct + "_private"),
                        type, ASR::intentType::Local);
                    private_copies[sym] = copy;
                    if (first_private) {
                        copy_in.push_back(b.Assignment(copy, b.Var(sym)));
                    }
                }
            }
            return true;
        }

        // A variable that a lastprivate clause of a worksharing loop names.
        // The thread that executes the sequentially last iteration of the
        // loop assigns `copy`, its own storage for the variable, plus `step`
        // when that is not null, to `original` (OpenMP 5.2, 5.4.5).
        struct LastPrivateVar {
            ASR::symbol_t* original;
            ASR::expr_t* copy;
            ASR::expr_t* step;
        };

        // The lastprivate clauses of the worksharing loop `x`, a do or a
        // combined parallel do, give each thread storage of its own for each
        // listed scalar, added to `private_copies` for the loop body to use
        // instead of the original. The enclosing parallel region shares the
        // original (see worksharing_lastprivate_names). A copy that
        // make_private_copies made for a firstprivate clause of a do
        // is reused; for a combined parallel do, the copy of a variable that
        // a firstprivate clause names too is initialized by a statement
        // added to `copy_in`. Either way `needs_barrier` is set: every thread
        // must have read the original before the thread that executes the
        // last iteration assigns it. A sequential loop leaves its iteration
        // variable one step past the value of its last iteration, so the
        // head in `heads` of a partitioned loop whose iteration variable is
        // listed iterates the copy instead, and the step is recorded,
        // evaluated by a statement added to `copy_in` unless it is a
        // constant. Returns false after reporting an error.
        bool make_lastprivate_copies(const ASR::OMPRegion_t &x,
                std::vector<ASR::do_loop_head_t> &heads,
                std::map<ASR::symbol_t*, ASR::expr_t*> &private_copies,
                std::vector<ASR::stmt_t*> &copy_in, bool &needs_barrier,
                std::vector<LastPrivateVar> &lastprivates) {
            const Location &loc = x.base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);
            std::string construct = x.m_region == ASR::omp_region_typeType::Do
                ? "do" : "parallel do";
            std::set<std::string> firstprivate_names;
            for (size_t i = 0; i < x.n_clauses; i++) {
                if (x.m_clauses[i]->type != ASR::omp_clauseType::OMPFirstPrivate) continue;
                ASR::OMPFirstPrivate_t* c = ASR::down_cast<ASR::OMPFirstPrivate_t>(x.m_clauses[i]);
                for (size_t j = 0; j < c->n_vars; j++) {
                    if (ASR::is_a<ASR::Var_t>(*c->m_vars[j])) {
                        firstprivate_names.insert(ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(c->m_vars[j])->m_v));
                    }
                }
            }
            std::set<ASR::symbol_t*> listed;
            for (size_t i = 0; i < x.n_clauses; i++) {
                if (x.m_clauses[i]->type != ASR::omp_clauseType::OMPLastPrivate) continue;
                ASR::OMPLastPrivate_t* c = ASR::down_cast<ASR::OMPLastPrivate_t>(x.m_clauses[i]);
                for (size_t j = 0; j < c->n_vars; j++) {
                    ASR::expr_t* var = c->m_vars[j];
                    ASR::symbol_t* sym = nullptr;
                    ASR::ttype_t* type = nullptr;
                    std::string name;
                    if (ASR::is_a<ASR::Var_t>(*var)) {
                        name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(var)->m_v);
                        sym = current_scope->resolve_symbol(name);
                    }
                    if (sym != nullptr && ASR::is_a<ASR::Variable_t>(
                            *ASRUtils::symbol_get_past_external(sym))) {
                        type = ASRUtils::symbol_type(ASRUtils::symbol_get_past_external(sym));
                        // In an outlined function, a shared scalar is a
                        // pointer to the original
                        if (is_shared_by_enclosing_region(sym, name)
                                && ASR::is_a<ASR::Pointer_t>(*type)) {
                            type = ASR::down_cast<ASR::Pointer_t>(type)->m_type;
                        }
                    }
                    if (type == nullptr || !(ASR::is_a<ASR::Integer_t>(*type)
                            || ASR::is_a<ASR::Real_t>(*type)
                            || ASR::is_a<ASR::Complex_t>(*type)
                            || ASR::is_a<ASR::Logical_t>(*type))) {
                        program_procedure_copies.failed = true;
                        program_procedure_copies.diagnostics.message_label(
                            "lastprivate variable " + (name.empty() ? "" : "'" + name + "' ")
                            + "of a " + construct + " construct is not supported yet",
                            {var->base.loc},
                            "only an integer, real, complex or logical scalar is supported here",
                            diag::Level::Error, diag::Stage::ASRPass);
                        return false;
                    }
                    if (!listed.insert(sym).second) continue;
                    bool first_private = firstprivate_names.count(name) > 0;
                    ASR::expr_t* copy = nullptr;
                    auto existing = private_copies.find(sym);
                    if (existing != private_copies.end()) {
                        copy = existing->second;
                    } else {
                        copy = b.Variable(current_scope,
                            current_scope->get_unique_name(name + "_lastprivate"),
                            type, ASR::intentType::Local);
                        private_copies[sym] = copy;
                        if (first_private) {
                            copy_in.push_back(b.Assignment(copy, b.Var(sym)));
                        }
                    }
                    if (first_private) {
                        needs_barrier = true;
                    }
                    ASR::expr_t* step = nullptr;
                    for (auto &head : heads) {
                        if (ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(
                                head.m_v)->m_v) != name) {
                            continue;
                        }
                        head.m_v = copy;
                        if (head.m_increment == nullptr) {
                            step = b.i_t(1, type);
                        } else if (ASRUtils::expr_value(head.m_increment) != nullptr) {
                            step = cast_to_integer_type(b,
                                ASRUtils::expr_value(head.m_increment), type);
                        } else {
                            step = b.Variable(current_scope,
                                current_scope->get_unique_name(name + "_lastprivate_step"),
                                type, ASR::intentType::Local);
                            copy_in.push_back(b.Assignment(step,
                                cast_to_integer_type(b, head.m_increment, type)));
                        }
                    }
                    lastprivates.push_back({sym, copy, step});
                }
            }
            return true;
        }

        // The iterations of a SIMD loop may run concurrently in SIMD lanes of
        // one thread. Running them one after another, in order, is one way to
        // do that: a reduction then accumulates directly into its variable,
        // and the loop variable ends as a sequential loop leaves it. A
        // private scalar still gets storage of its own (see
        // make_private_copies). A private variable of another type
        // keeps using the original, which is local to the thread, except for
        // a dummy argument of a procedure called from a parallel region: the
        // actual argument may be shared, which the pass cannot see.
        void visit_OMPSimd(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            Vec<ASR::stmt_t*> simd_body;
            simd_body.reserve(al, x.n_body);
            visit_OMPBody(&x, simd_body);
            if (failed()) return;

            std::map<ASR::symbol_t*, ASR::expr_t*> private_copies;
            std::vector<ASR::stmt_t*> copy_in;
            std::vector<ASR::expr_t*> private_array_copies;
            if (!make_private_copies(x, "simd", {}, true,
                    private_copies, copy_in, private_array_copies)) {
                return;
            }
            if (!private_copies.empty()) {
                AssociateVarResolverVisitor private_copy_replacer(al, private_copies);
                for (size_t i = 0; i < simd_body.size(); i++) {
                    private_copy_replacer.visit_stmt(*simd_body[i]);
                }
            }
            for (ASR::stmt_t* stmt : copy_in) {
                nested_lowered_body.push_back(stmt);
            }
            for (size_t i = 0; i < simd_body.size(); i++) {
                nested_lowered_body.push_back(simd_body[i]);
            }
            remove_original_statement = true;
        }

        void visit_OMPCritical(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            Location loc = x.base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);

            // An unnamed critical construct uses the one global lock of the
            // runtime. A named one uses the lock of its name, which the
            // runtime keeps in a zero-initialized pointer-sized variable.
            ASR::expr_t* lock = nullptr;
            for (size_t i = 0; i < x.n_clauses; i++) {
                if (ASR::is_a<ASR::OMPCriticalName_t>(*x.m_clauses[i])) {
                    lock = ASRUtils::EXPR(ASR::make_Var_t(al, loc,
                        PassUtils::omp_critical_name_lock(al, loc, current_scope,
                            ASR::down_cast<ASR::OMPCriticalName_t>(
                                x.m_clauses[i])->m_name)));
                }
            }
            Vec<ASR::call_arg_t> lock_args;
            lock_args.reserve(al, 1);
            if (lock != nullptr) {
                ASR::call_arg_t lock_arg;
                lock_arg.loc = loc;
                lock_arg.m_value = lock;
                lock_args.push_back(al, lock_arg);
            }

            // Generate gomp_critical_start call
            nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                import_omp_runtime_symbol(loc, lock ? "gomp_critical_name_start" : "gomp_critical_start"),
                nullptr, lock_args.p, lock_args.n, nullptr, false)));

            // Process the critical section body
            DoConcurrentStatementVisitor stmt_visitor(al, current_scope, program_procedure_copies);
            stmt_visitor.current_expr = nullptr;
            Vec<ASR::stmt_t*> critical_body;
            critical_body.reserve(al,1);
            visit_OMPBody(&x, critical_body);
            if (failed()) return;

            // Add body statements to nested_lowered_body
            for (size_t i = 0; i < critical_body.size(); i++) {
                nested_lowered_body.push_back(critical_body[i]);
            }

            // Generate gomp_critical_end call
            nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                import_omp_runtime_symbol(loc, lock ? "gomp_critical_name_end" : "gomp_critical_end"),
                nullptr, lock_args.p, lock_args.n, nullptr, false)));

            clauses_heirarchial[nesting_lvl].clear();
            remove_original_statement = true;
        }

        void visit_OMPOrdered(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            Location loc = x.base.base.loc;

            nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                import_omp_runtime_symbol(loc, "gomp_ordered_start"),
                nullptr, nullptr, 0, nullptr, false)));

            Vec<ASR::stmt_t*> ordered_body;
            ordered_body.reserve(al, 1);
            visit_OMPBody(&x, ordered_body);
            if (failed()) return;

            for (size_t i = 0; i < ordered_body.size(); i++) {
                nested_lowered_body.push_back(ordered_body[i]);
            }

            nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                import_omp_runtime_symbol(loc, "gomp_ordered_end"),
                nullptr, nullptr, 0, nullptr, false)));

            clauses_heirarchial[nesting_lvl].clear();
            remove_original_statement = true;
        }

        // Rewrites the statements of the construct for the procedure they end up
        // in. `LowerAtomicRegions` lowers the construct itself afterwards.
        void visit_OMPAtomic(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            Vec<ASR::stmt_t*> atomic_body;
            atomic_body.reserve(al, 1);
            visit_OMPBody(&x, atomic_body);
            if (failed()) return;
            nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_OMPRegion_t(
                al, x.base.base.loc, ASR::omp_region_typeType::Atomic,
                x.m_clauses, x.n_clauses, atomic_body.p, atomic_body.n,
                x.m_exec_target)));
            clauses_heirarchial[nesting_lvl].clear();
            remove_original_statement = true;
        }

        void visit_OMPBarrier(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            Location loc = x.base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);

            // Generate gomp_barrier call
            Vec<ASR::call_arg_t> barrier_args;
            barrier_args.reserve(al, 0);
            nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                import_omp_runtime_symbol(loc, "gomp_barrier"), nullptr, barrier_args.p, barrier_args.n, nullptr, false)));

            clauses_heirarchial[nesting_lvl].clear();
            remove_original_statement = true;
        }

        void visit_OMPTaskwait(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            Location loc = x.base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);

            // Generate gomp_taskwait call
            Vec<ASR::call_arg_t> taskwait_args;
            taskwait_args.reserve(al, 0);
            nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                import_omp_runtime_symbol(loc, "gomp_taskwait"), nullptr, taskwait_args.p, taskwait_args.n, nullptr, false)));

            clauses_heirarchial[nesting_lvl].clear();
            remove_original_statement = true;
        }

        void visit_OMPFlush(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            Location loc = x.base.base.loc;
            nested_lowered_body.push_back(ASRUtils::STMT(
                ASR::make_SyncMemory_t(al, loc, nullptr, nullptr)));
            clauses_heirarchial[nesting_lvl].clear();
            remove_original_statement = true;
        }

        void visit_OMPTaskloop(const ASR::OMPRegion_t &x) {
            Location loc = x.base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);

            ASR::DoLoop_t* taskloop_do = nullptr;
            for (size_t i = 0; i < x.n_body; i++) {
                if (ASR::is_a<ASR::DoLoop_t>(*x.m_body[i])) {
                    taskloop_do = ASR::down_cast<ASR::DoLoop_t>(x.m_body[i]);
                    break;
                }
            }
            
            LCOMPILERS_ASSERT(taskloop_do != nullptr && "Taskloop must contain a DoLoop");
            
            // Create a new OMPRegion for the task
            Vec<ASR::stmt_t*> task_body;
            task_body.reserve(al, taskloop_do->n_body);
            for (size_t i = 0; i < taskloop_do->n_body; i++) {
                task_body.push_back(al, taskloop_do->m_body[i]);
            }

            // Create task clauses (inherit from taskloop)
            Vec<ASR::omp_clause_t*> task_clauses;
            task_clauses.reserve(al, x.n_clauses);
            for (size_t i = 0; i < x.n_clauses; i++) {
                task_clauses.push_back(al, x.m_clauses[i]);
            }
            

            // Create a new OMPRegion_t for the task
            ASR::stmt_t* task_region = ASRUtils::STMT(ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Task, task_clauses.p, task_clauses.n,
                task_body.p, task_body.n, ASR::exec_targetType::ExecAuto));

            // Create DoLoop to wrap the task
            std::vector<ASR::stmt_t*> loop_body={};
            // loop_body.reserve(al, 1);
            loop_body.push_back(task_region);

            ASR::stmt_t* do_loop_stmt = b.DoLoop(taskloop_do->m_head.m_v, taskloop_do->m_head.m_start,
                taskloop_do->m_head.m_end, loop_body, taskloop_do->m_head.m_increment, taskloop_do->m_name);

            // Process the task within the loop
            std::vector<ASR::stmt_t*> body_copy = nested_lowered_body;
            nested_lowered_body = {};
            this->visit_stmt(*do_loop_stmt);
            if (failed()) return;
            for (size_t i = 0; i < nested_lowered_body.size(); i++) {
                body_copy.push_back(nested_lowered_body[i]);
            }
            nested_lowered_body = body_copy;

            clauses_heirarchial[nesting_lvl].clear();
        }


        // Create outlined function for teams region
        ASR::symbol_t* create_lcompilers_function_for_teams(const Location &loc, const ASR::OMPRegion_t &x,
                    const std::string &thread_data_module_name,
                    std::vector<ASR::symbol_t*> &module_symbols, InvolvedSymbolsCollector* c) {
            
            // Similar to create_lcompilers_function_for_parallel but for teams
            SymbolTable* current_scope_copy = current_scope;
            while (current_scope->parent != nullptr) {
                current_scope = current_scope->parent;
            }
            
            // Create function scope
            current_scope = al.make_new<SymbolTable>(current_scope);
            involved_symbols_collector_map[current_scope] = c;
            std::map<std::string, std::pair<ASR::ttype_t*, ASR::expr_t*>> &involved_symbols = c->symbols;
            
            // Load modules
            std::string unsupported_sym_name = import_all(ASR::down_cast<ASR::Module_t>(module_symbols[0]));
            LCOMPILERS_ASSERT(unsupported_sym_name == "");
            import_omp_runtime_symbol(loc, "gomp_teams");
            ASR::symbol_t* mod_sym = create_module(loc, thread_data_module_name);
            LCOMPILERS_ASSERT(mod_sym != nullptr && ASR::is_a<ASR::Module_t>(*mod_sym));
            unsupported_sym_name = import_all(ASR::down_cast<ASR::Module_t>(mod_sym));
            LCOMPILERS_ASSERT(unsupported_sym_name == "");
            
            // Create data parameter
            ASRUtils::ASRBuilder b(al, loc);
            ASR::symbol_t* thread_data_sym = current_scope->get_symbol("teams_thread_data" + thread_data_module_name.substr(24));
            
            bool has_source_body = !c->reference_allocatables.empty() || !c->optional_dummy_args.empty();
            ASR::expr_t* tdata_expr = nullptr;
            Vec<ASR::stmt_t*> fn_body; fn_body.reserve(al, x.n_body);
            Vec<ASR::expr_t*> fn_args; fn_args.reserve(al, 1 + c->optional_dummy_args.size());
            if (has_source_body) {
                tdata_expr = b.Variable(current_scope, current_scope->get_unique_name("__lcompilers_omp_tdata"),
                    ASRUtils::make_StructType_t_util(al, loc, thread_data_sym, true),
                    ASR::intentType::In, thread_data_sym, ASR::abiType::Source);
                LCOMPILERS_ASSERT(tdata_expr != nullptr);
                fn_args.push_back(al, tdata_expr);
            } else {
                ASR::expr_t* data_expr = b.Variable(current_scope, current_scope->get_unique_name("__lcompilers_omp_data"),
                    ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified)), ASR::intentType::InOut, nullptr, ASR::abiType::BindC, true);

                // Create tdata variable
                tdata_expr = b.Variable(current_scope, current_scope->get_unique_name("__lcompilers_omp_tdata"),
                    ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                        ASRUtils::make_StructType_t_util(al, loc, thread_data_sym, true))),
                    ASR::intentType::Local, thread_data_sym, ASR::abiType::BindC);
                LCOMPILERS_ASSERT(tdata_expr != nullptr);
                fn_body.push_back(al, b.CPtrToPointer(data_expr, tdata_expr));
                fn_args.push_back(al, data_expr);
            }
            tdata_expr_copy = tdata_expr;
            thread_data_sym_copy = thread_data_sym;
            
            // Declare involved variables
            for (auto it : involved_symbols) {
                if (c->optional_dummy_args.count(it.first)) {
                    fn_args.push_back(al, declare_optional_dummy_arg(
                        loc, current_scope, thread_data_sym, it.first, it.second.second));
                    continue;
                }
                if (c->reference_allocatables.count(it.first)) {
                    declare_host_associated_allocatable(loc, current_scope, thread_data_sym,
                        tdata_expr, it.first, it.second.second);
                    continue;
                }
                bool is_shared = c->variable_accessibility[it.first] == ASR::omp_clauseType::OMPShared
                    || c->passes_struct_address(it.first);
                ASR::ttype_t* var_type = it.second.first;
                if (c->assumed_size_arrays.count(it.first)) {
                    var_type = build_outlined_assumed_size_type(loc, it.first, var_type, c);
                } else if (c->descriptor_strings.count(it.first)) {
                    var_type = descriptor_string_pointer_type(var_type);
                } else if (is_shared && !ASRUtils::is_array(var_type) && !ASRUtils::is_pointer(var_type)) {
                    var_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                        ASRUtils::type_get_past_allocatable(var_type)));
                }
                ASR::symbol_t* declaration = involved_type_declaration(it.second.second);
                if (failed()) return nullptr;
                declaration = outline_type_declaration(declaration, current_scope);
                ASR::expr_t* var = b.Variable(current_scope, it.first, var_type,
                    ASR::intentType::Local, declaration, ASR::abiType::BindC);
                LCOMPILERS_ASSERT(var != nullptr);
                if (ASRUtils::is_array(var_type) && ASRUtils::is_pointer(var_type)
                        && !is_program_pointer_array(current_scope_copy, it.first)) {
                    pass_pointer_arrays.insert(ASR::down_cast<ASR::Var_t>(var)->m_v);
                    if (is_local_allocatable_array(current_scope_copy, it.first)) {
                        pass_allocatable_arrays.insert(ASR::down_cast<ASR::Var_t>(var)->m_v);
                    }
                } else if (c->descriptor_strings.count(it.first)
                        && !is_program_pointer_string(current_scope_copy, it.first)) {
                    pass_pointer_strings.insert(ASR::down_cast<ASR::Var_t>(var)->m_v);
                }
            }
            
            // Unpack data
            declare_named_constants(x.base.base.loc, x, c);
            if (failed()) return nullptr;
            unpack_data_from_thread_data_omp(x.base.base.loc, thread_data_module_name, tdata_expr, fn_body, c, "teams_thread_data");
            if (failed()) return nullptr;
            
            Vec<ASR::OMPReduction_t*> reduction_clauses;
            reduction_clauses.reserve(al,0);

            OutlineScope outline_scope(outline_depth);
            DoConcurrentStatementVisitor stmt_visitor(al, current_scope, program_procedure_copies);
            stmt_visitor.current_expr = nullptr;
            for(size_t i=0; i<x.n_clauses; i++){
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPIf) continue;
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPNumThreads) continue;
                stmt_visitor.visit_omp_clause(*x.m_clauses[i]);
                if (failed()) return nullptr;
                clauses_heirarchial[nesting_lvl].push_back(x.m_clauses[i]);
            }

            for(size_t j=0;j<x.n_clauses;j++) {
                if(x.m_clauses[j]->type == ASR::omp_clauseType::OMPReduction) {
                    reduction_clauses.push_back(al, ASR::down_cast<ASR::OMPReduction_t>(x.m_clauses[j]));
                }
            }

            std::vector<ASR::stmt_t*> body_copy = nested_lowered_body;
            init_reduction_vars(reduction_clauses, x.base.base.loc);
            std::vector<std::string> reduction_vars_copy=reduction_variables;
            for (size_t i=0; i<nested_lowered_body.size(); i++) {
                fn_body.push_back(al,nested_lowered_body[i]);
            }
            nested_lowered_body = body_copy;
            // Handle nested regions
            teams_depth++;
            if (x.m_region == ASR::omp_region_typeType::TeamsDistribute) {
                std::vector<ASR::stmt_t*> body_copy = nested_lowered_body;
                visit_OMPDistribute(x);
                if (failed()) return nullptr;
                for (size_t i=0; i<nested_lowered_body.size(); i++) {
                    fn_body.push_back(al,nested_lowered_body[i]);
                }
                nested_lowered_body = body_copy;
            } else if(x.m_region == ASR::omp_region_typeType::Teams) {
                visit_OMPBody(&x, fn_body);
            }
            teams_depth--;
            if (failed()) return nullptr;
            thread_data_sym_copy = thread_data_sym;
            tdata_expr_copy = tdata_expr;
            handle_reduction_vars(reduction_clauses, x.base.base.loc);
            for (size_t i=0; i<nested_lowered_body.size(); i++) {
                fn_body.push_back(al,nested_lowered_body[i]);
            }
            nested_lowered_body = body_copy;
            reduction_variables=reduction_vars_copy;
            deallocate_private_arrays(x.base.base.loc, c, fn_body);
            prepend_frame_bindings(current_scope, fn_body);
            // Create function
            std::string fn_name = current_scope->parent->get_unique_name(
                has_source_body ? "lcompilers_teams_body" : "lcompilers_teams_func");
            ASR::symbol_t* function = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Function_t_util(al, loc, current_scope,
                s2c(al, fn_name), nullptr, 0, fn_args.p, fn_args.n,
                fn_body.p, fn_body.n, nullptr,
                has_source_body ? ASR::abiType::Source : ASR::abiType::BindC,
                ASR::accessType::Public, ASR::deftypeType::Implementation,
                nullptr, false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr));
            
            current_scope->parent->add_symbol(ASRUtils::symbol_name(function), function);
            if (!c->optional_dummy_args.empty()) {
                function = wrap_optional_dummy_dispatch(loc, "lcompilers_teams_opt_dispatch",
                    function, thread_data_module_name, "teams_thread_data", c);
            }
            if (has_source_body) {
                function = wrap_with_cptr_entry(loc, "lcompilers_teams_func", function,
                    thread_data_module_name, "teams_thread_data", module_symbols);
            }
            current_scope = current_scope_copy;
            thread_data_sym_copy = nullptr;
            tdata_expr_copy = nullptr;
            return function;
        }

        void visit_OMPTeams(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            ASRUtils::ASRBuilder b(al, x.base.base.loc);
            
            // Extract num_teams and thread_limit from clauses
            ASR::expr_t* num_teams = b.i32(0);  // 0 means runtime default
            ASR::expr_t* thread_limit = b.i32(0);
            
            for (size_t i = 0; i < x.n_clauses; i++) {
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPNumTeams) {
                    ASR::OMPNumTeams_t* nt_clause = ASR::down_cast<ASR::OMPNumTeams_t>(x.m_clauses[i]);
                    num_teams = nt_clause->m_num_teams;
                } else if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPThreadLimit) {
                    ASR::OMPThreadLimit_t* tl_clause = ASR::down_cast<ASR::OMPThreadLimit_t>(x.m_clauses[i]);
                    thread_limit = tl_clause->m_thread_limit;
                }
            }
            
            // Collect involved symbols
            std::set<std::string> hoisted_present_flags = hoist_present_calls(x);
            std::map<std::string, std::pair<ASR::ttype_t*, ASR::expr_t*>> involved_symbols;
            InvolvedSymbolsCollector c(al, involved_symbols);
            c.visit_OMPRegion(x);
            
            // Determine variable accessibility
            for(auto it: involved_symbols) {
                c.variable_accessibility[it.first] = is_shared_or_default_variable(it.first, x) && 
                    !(c.variable_accessibility[it.first] == ASR::omp_clauseType::OMPPrivate) ?
                    ASR::omp_clauseType::OMPShared : ASR::omp_clauseType::OMPPrivate;
                
                ASR::symbol_t* actual_sym = current_scope->resolve_symbol(it.first);
                ASR::Variable_t* local_var = ASR::down_cast<ASR::Variable_t>(
                    ASRUtils::symbol_get_past_external(actual_sym));
                if ((local_var->m_intent == ASR::intentType::In
                            && !ASRUtils::is_pointer(local_var->m_type)
                            && !ASRUtils::is_allocatable(local_var->m_type)
                            && local_var->m_presence != ASR::presenceType::Optional)
                        || local_var->m_storage == ASR::storage_typeType::Parameter) {
                    c.variable_accessibility[it.first] = ASR::omp_clauseType::OMPPrivate;
                }
            }
            mark_optional_and_present_vars(c, hoisted_present_flags);

            collect_private_arrays(x, c);

            // Create thread data module
            std::pair<std::string, ASR::symbol_t*> thread_data_module = 
                create_thread_data_module_omp(&c, x.base.base.loc, "teams_thread_data");
            if (failed()) return;
            std::vector<ASR::symbol_t*> module_symbols = 
                create_modules_for_lcompilers_function(x.base.base.loc);
            
            // Create external symbol for thread data module
            ASR::symbol_t* thread_data_ext_sym = ASR::down_cast<ASR::symbol_t>(
                ASR::make_ExternalSymbol_t(al, x.base.base.loc,
                current_scope, ASRUtils::symbol_name(thread_data_module.second), 
                thread_data_module.second, s2c(al, thread_data_module.first),
                nullptr, 0, ASRUtils::symbol_name(thread_data_module.second), 
                ASR::accessType::Public));
            current_scope->add_symbol(ASRUtils::symbol_name(thread_data_module.second), 
                thread_data_ext_sym);
            // Create data and tdata variables
            ASR::expr_t* data_expr = b.Variable(current_scope, 
                current_scope->get_unique_name("teams_data"), 
                ASRUtils::make_StructType_t_util(al, x.base.base.loc, 
                    thread_data_ext_sym, true), ASR::intentType::Local, thread_data_ext_sym);
            LCOMPILERS_ASSERT(data_expr != nullptr);
            
            ASR::expr_t* tdata_expr = b.Variable(current_scope, 
                current_scope->get_unique_name("teams_tdata"), 
                ASRUtils::TYPE(ASR::make_CPtr_t(al, x.base.base.loc, ASR::cptr_kindType::CPtrUnspecified)),
                ASR::intentType::Local);
            LCOMPILERS_ASSERT(tdata_expr != nullptr);
            
            // Pack data
            std::vector<std::string> array_variables;
            pack_data_to_thread_data_omp(x.base.base.loc, current_scope, 
                thread_data_module, data_expr, array_variables, &c);
            
            // tdata = c_loc(data)
            nested_lowered_body.push_back(b.Assignment(
                tdata_expr,
                ASRUtils::EXPR(ASR::make_PointerToCPtr_t(al, x.base.base.loc,
                    ASRUtils::EXPR(ASR::make_GetPointer_t(al, x.base.base.loc, data_expr, 
                        ASRUtils::TYPE(ASR::make_Pointer_t(al, x.base.base.loc, 
                            ASRUtils::expr_type(data_expr))), nullptr)),
                    ASRUtils::expr_type(tdata_expr), nullptr))
            ));
            
            // Create interface function
            ASR::symbol_t* lcompilers_function = create_lcompilers_function_for_teams(
                x.base.base.loc, x, thread_data_module.first, module_symbols, &c);
            if (failed()) return;
            LCOMPILERS_ASSERT(lcompilers_function != nullptr);
            ASR::Function_t* lcompilers_func = ASR::down_cast<ASR::Function_t>(lcompilers_function);
            ASR::symbol_t* lcompilers_interface = create_interface_lcompilers_function(lcompilers_func);
            ASR::Function_t* lcompilers_interface_func = ASR::down_cast<ASR::Function_t>(lcompilers_interface);
            
            // Create c_funloc
            ASR::expr_t* c_funloc = ASRUtils::EXPR(ASR::make_PointerToCPtr_t(al, x.base.base.loc,
                ASRUtils::EXPR(ASR::make_GetPointer_t(al, x.base.base.loc,
                    b.Var(lcompilers_interface), 
                    ASRUtils::TYPE(ASR::make_Pointer_t(al, x.base.base.loc, 
                        lcompilers_interface_func->m_function_signature)), nullptr)),
                ASRUtils::TYPE(ASR::make_CPtr_t(al, x.base.base.loc, ASR::cptr_kindType::CPtrUnspecified)), nullptr));
            
            // Call gomp_teams
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 4);
            ASR::call_arg_t arg1; arg1.loc = x.base.base.loc; arg1.m_value = c_funloc;
            ASR::call_arg_t arg2; arg2.loc = x.base.base.loc; arg2.m_value = tdata_expr;
            ASR::call_arg_t arg3; arg3.loc = x.base.base.loc; arg3.m_value = num_teams;
            ASR::call_arg_t arg4; arg4.loc = x.base.base.loc; arg4.m_value = thread_limit;
            
            call_args.push_back(al, arg1);
            call_args.push_back(al, arg2);
            call_args.push_back(al, arg3);
            call_args.push_back(al, arg4);
            
            nested_lowered_body.push_back(ASRUtils::STMT(ASR::make_SubroutineCall_t(al, 
                x.base.base.loc, import_omp_runtime_symbol(x.base.base.loc, "gomp_teams"), nullptr,
                call_args.p, call_args.n, nullptr, false)));
            
            // Handle reduction variables if any
            ASR::symbol_t* thread_data_sym = thread_data_module.second;
            emit_reduction_writeback(x.base.base.loc, thread_data_sym, data_expr, c);
            copy_back_shared_descriptor_arrays(x.base.base.loc, c, thread_data_sym, data_expr);
            deallocate_packed_allocatable_scalars(x.base.base.loc, &c, thread_data_sym,
                data_expr, nested_lowered_body);

            // Same as visit_OMPParallel: the outlined procedure already uses
            // the shared scalar through the address in the thread data.

            remove_original_statement = true;
        }

        // Build the loop over the iterations the current team owns. The
        // statements computing the team's range are appended to
        // nested_lowered_body and the loop is returned. The original loop
        // variables, which the loop body assigns, are appended to loop_vars.
        // Unless lower_body is set, nested constructs in the loop body are
        // left for the caller to lower. The caller passes bounds_block to
        // end_result_bounds_scope once it has appended what the team does
        // for the loop.
        ASR::stmt_t* create_distributed_loop(const ASR::OMPRegion_t &x,
                bool lower_body, std::vector<ASR::expr_t*> &loop_vars,
                ASR::stmt_t* &bounds_block) {
            Location loc = x.base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);

            // Get team information
            ASR::symbol_t* team_num_sym = import_omp_runtime_symbol(loc, "omp_get_team_num");
            ASR::expr_t* team_num = ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc, 
                team_num_sym,
                team_num_sym, nullptr, 0, 
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr, nullptr));
            
            ASR::symbol_t* num_teams_sym = import_omp_runtime_symbol(loc, "omp_get_num_teams");
            ASR::expr_t* num_teams = ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc, 
                num_teams_sym,
                num_teams_sym, nullptr, 0, 
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr, nullptr));
            
            // Similar to OMPDo but distribute iterations across teams
            DoConcurrentStatementVisitor stmt_visitor(al, current_scope, program_procedure_copies);
            stmt_visitor.current_expr = nullptr;
            if (lower_body) {
                stmt_visitor.visit_OMPRegion(x);
                if (failed()) return nullptr;
            }

            int collapse_levels = 1;
            // Extract collapse levels and process similar to OMPDo
            for(size_t i = 0; i < x.n_clauses; i++) {
                if(x.m_clauses[i]->type == ASR::omp_clauseType::OMPCollapse) {
                    int64_t cl = 1;
                    if (ASRUtils::extract_int64_from_constant(
                            ASR::down_cast<ASR::OMPCollapse_t>(x.m_clauses[i])->m_count, cl)) {
                        collapse_levels = static_cast<int>(cl);
                    }
                }
            }
            
            // Extract loop heads
            std::vector<ASR::do_loop_head_t> heads;
            std::vector<ASR::DoLoop_t*> loops = collapsed_loop_nest(
                x.m_body[0], collapse_levels);
            heads.reserve(loops.size());
            for (ASR::DoLoop_t* do_loop : loops) {
                if (!lower_body) {
                    // Only the bounds are used in this scope. The body is
                    // rebound by the construct that lowers it.
                    stmt_visitor.visit_do_loop_head(do_loop->m_head);
                    if (failed()) return nullptr;
                }
                heads.push_back(do_loop->m_head);
            }
            ASR::DoLoop_t* innermost_loop = loops.back();
            bounds_block = evaluate_result_bounds_once(heads, loc);
            
            // Calculate total iterations in int64
            ASR::ttype_t* i64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            CollapsedLoopInfo loop_info = compute_collapsed_loop_info(heads, loc);

            // Distribute iterations across teams
            ASR::expr_t* team_num_i64 = b.Variable(current_scope,
                current_scope->get_unique_name("team_num"), i64_type,
                ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            ASR::expr_t* num_teams_i64 = b.Variable(current_scope,
                current_scope->get_unique_name("num_teams"), i64_type,
                ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            ASR::expr_t* chunk_per_team = b.Variable(current_scope, 
                current_scope->get_unique_name("chunk_per_team"), i64_type, 
                ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            ASR::expr_t* team_start = b.Variable(current_scope, 
                current_scope->get_unique_name("team_start"), i64_type, 
                ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            ASR::expr_t* team_end = b.Variable(current_scope, 
                current_scope->get_unique_name("team_end"), i64_type, 
                ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            
            // Calculate team's portion
            nested_lowered_body.push_back(b.Assignment(team_num_i64,
                cast_to_integer_type(b, team_num, i64_type)));
            nested_lowered_body.push_back(b.Assignment(num_teams_i64,
                cast_to_integer_type(b, num_teams, i64_type)));
            nested_lowered_body.push_back(b.Assignment(chunk_per_team, 
                b.Div(b.Var(loop_info.total_iterations_sym), num_teams_i64)));
            nested_lowered_body.push_back(b.Assignment(team_start, 
                b.Mul(chunk_per_team, team_num_i64)));
            nested_lowered_body.push_back(b.Assignment(team_end, 
                b.Add(team_start, chunk_per_team)));
            
            // Handle last team getting remaining iterations
            nested_lowered_body.push_back(b.If(
                b.Eq(team_num_i64, b.Sub(num_teams_i64, b.i64(1))),
                {b.Assignment(team_end, b.Var(loop_info.total_iterations_sym))},
                {}
            ));
            // The 0-based loop runs over team_start .. team_end - 1. Give it
            // plain variable bounds, so that a worksharing construct lowering
            // it finds the variables it needs.
            nested_lowered_body.push_back(b.Assignment(team_end,
                b.Sub(team_end, b.i64(1))));
            
            // Create distributed loop
            ASR::expr_t* I = b.Variable(current_scope, 
                current_scope->get_unique_name("i_dist"), i64_type, 
                ASR::intentType::Local, nullptr, ASR::abiType::BindC);
            ASR::symbol_t* I_sym = ASR::down_cast<ASR::Var_t>(I)->m_v;
            std::vector<ASR::stmt_t*> loop_body;
            emit_unflatten_loop_indices(heads, loop_info, I_sym, loop_body, loc, &loop_vars);

            // Add innermost loop's body
            for (size_t i = 0; i < innermost_loop->n_body; i++) {
                if (!lower_body) {
                    loop_body.push_back(innermost_loop->m_body[i]);
                    continue;
                }
                for (ASR::stmt_t* stmt : lower_nested_stmt(innermost_loop->m_body[i])) {
                    loop_body.push_back(stmt);
                }
                if (failed()) return nullptr;
            }
            
            // Create the distributed DoLoop
            ASR::stmt_t* do_loop_stmt = b.DoLoop(I, team_start, team_end,
                loop_body, nullptr, innermost_loop->m_name);
            return do_loop_stmt;
            
        }

        void visit_OMPDistribute(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            std::vector<ASR::expr_t*> loop_vars;
            ASR::stmt_t* bounds_block = nullptr;
            ASR::stmt_t* team_loop = create_distributed_loop(x, true, loop_vars,
                bounds_block);
            if (failed()) return;
            nested_lowered_body.push_back(team_loop);
            end_result_bounds_scope(bounds_block);
            remove_original_statement = true;
        }

        // Each team takes its part of the iterations, as with distribute, and
        // shares that part among its threads, as with parallel do. The loop
        // over the team's part is already flattened, so collapse no longer
        // applies, and the original loop variables it assigns must be private
        // to each thread.
        void visit_OMPDistributeParallelDo(const ASR::OMPRegion_t &x) {
            nested_lowered_body = {};
            Location loc = x.base.base.loc;
            std::vector<ASR::expr_t*> loop_vars;
            ASR::stmt_t* bounds_block = nullptr;
            ASR::stmt_t* team_loop = create_distributed_loop(x, false, loop_vars,
                bounds_block);
            if (failed()) return;

            Vec<ASR::omp_clause_t*> clauses;
            clauses.reserve(al, x.n_clauses + 1);
            for (size_t i = 0; i < x.n_clauses; i++) {
                if (x.m_clauses[i]->type != ASR::omp_clauseType::OMPCollapse) {
                    clauses.push_back(al, x.m_clauses[i]);
                }
            }
            Vec<ASR::expr_t*> private_vars;
            private_vars.reserve(al, loop_vars.size());
            for (ASR::expr_t* loop_var : loop_vars) {
                private_vars.push_back(al, loop_var);
            }
            clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                ASR::make_OMPPrivate_t(al, loc, private_vars.p, private_vars.n)));

            Vec<ASR::stmt_t*> body;
            body.reserve(al, 1);
            body.push_back(al, team_loop);
            ASR::OMPRegion_t* parallel_do = ASR::down_cast<ASR::OMPRegion_t>(
                ASRUtils::STMT(ASR::make_OMPRegion_t(al, loc,
                    ASR::omp_region_typeType::ParallelDo, clauses.p, clauses.n,
                    body.p, body.n, x.m_exec_target)));
            visit_OMPParallelDo(*parallel_do);
            if (failed()) return;
            end_result_bounds_scope(bounds_block);
        }

        void visit_OMPTeamsDistribute(const ASR::OMPRegion_t &x) {
            visit_OMPTeams(x);
        }

};

// A procedure whose dummy the pass turned into a pointer, so that the region
// can reach it through the thread data, no longer takes what its callers pass.
// Point a pointer at the actual and pass that: both are descriptors, so this
// only says in ASR what the call already does.
class RepointCallArguments: public PassUtils::PassVisitor<RepointCallArguments> {

    private:
        bool skip_bodies_defined_elsewhere;

    public:

        RepointCallArguments(Allocator& al_,
                bool skip_bodies_defined_elsewhere_) :
            PassVisitor(al_, nullptr),
            skip_bodies_defined_elsewhere(skip_bodies_defined_elsewhere_) {
            pass_result.reserve(al, 1);
        }

        void visit_Function(const ASR::Function_t &x) {
            if (skip_bodies_defined_elsewhere
                    && ASRUtils::is_defined_elsewhere(x)) {
                return;
            }
            PassUtils::PassVisitor<RepointCallArguments>::visit_Function(x);
        }

        void repoint(ASR::symbol_t* name, ASR::call_arg_t* args, size_t n_args,
                const Location& loc) {
            ASR::symbol_t* callee = ASRUtils::symbol_get_past_external(name);
            if (callee != nullptr && ASR::is_a<ASR::StructMethodDeclaration_t>(*callee)) {
                callee = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::StructMethodDeclaration_t>(callee)->m_proc);
            }
            if( callee == nullptr || !ASR::is_a<ASR::Function_t>(*callee) ||
                current_scope == nullptr ) {
                return;
            }
            ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(callee);
            if( func->n_args != n_args ) {
                return;
            }
            ASRUtils::ASRBuilder b(al, loc);
            for( size_t i = 0; i < n_args; i++ ) {
                if( args[i].m_value == nullptr ||
                    !ASR::is_a<ASR::Var_t>(*args[i].m_value) ||
                    !ASR::is_a<ASR::Var_t>(*func->m_args[i]) ) {
                    continue;
                }
                ASR::ttype_t* formal = ASRUtils::expr_type(func->m_args[i]);
                ASR::ttype_t* actual = ASRUtils::expr_type(args[i].m_value);
                if( formal == nullptr || actual == nullptr ||
                    !ASRUtils::is_pointer(formal) ||
                    ASRUtils::is_pointer(actual) ||
                    !ASRUtils::is_array(actual) ) {
                    continue;
                }
                std::string name_ = current_scope->get_unique_name(
                    "__libasr_omp_arg_" + std::string(ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(args[i].m_value)->m_v)));
                ASR::expr_t* ptr = b.Variable(current_scope, name_,
                    ASRUtils::duplicate_type(al, formal),
                    ASR::intentType::Local);
                pass_result.push_back(al, ASRUtils::STMT(
                    ASR::make_Associate_t(al, loc, ptr, args[i].m_value, ASR::pointer_bounds_formType::NoPointerBounds)));
                args[i].m_value = ptr;
            }
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
            ASR::SubroutineCall_t& xx =
                const_cast<ASR::SubroutineCall_t&>(x);
            repoint(xx.m_name, xx.m_args, xx.n_args, x.base.base.loc);
            if( pass_result.size() > 0 ) {
                pass_result.push_back(al, ASRUtils::STMT(
                    (ASR::asr_t*) &xx));
                remove_original_stmt = true;
            }
        }
};

// Checks whether an internal procedure (or any internal procedure of the same
// enclosing host(s) that it transitively calls) accesses host variables or
// host named constants, or uses a host-capturing internal procedure as a
// procedure value.
class InternalProcHostUseChecker:
    public ASR::BaseWalkVisitor<InternalProcHostUseChecker> {
public:
    std::set<SymbolTable*> enclosing_hosts;
    std::set<ASR::Function_t*> visited;
    std::vector<std::pair<ASR::Function_t*, Location>> proc_values;
    size_t in_interface = 0;
    bool uses_host_var = false;
    bool uses_host_const = false;

    explicit InternalProcHostUseChecker(ASR::Function_t* root) {
        SymbolTable* s = ASRUtils::symbol_parent_symtab(&root->base);
        while (s != nullptr && s->asr_owner != nullptr &&
                ASR::is_a<ASR::symbol_t>(*s->asr_owner)) {
            ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(s->asr_owner);
            if (!ASR::is_a<ASR::Program_t>(*owner) &&
                    !ASR::is_a<ASR::Function_t>(*owner)) {
                break;
            }
            enclosing_hosts.insert(s);
            s = s->parent;
        }
    }

    void check_function(ASR::Function_t* fn) {
        if (fn == nullptr || !visited.insert(fn).second) return;
        visit_Function(*fn);
    }

    void note_symbol(ASR::symbol_t* sym, const Location &loc, bool is_call_target) {
        if (in_interface > 0 || sym == nullptr) return;
        SymbolTable* parent = ASRUtils::symbol_parent_symtab(sym);
        if (enclosing_hosts.count(parent) == 0) return;
        if (ASR::is_a<ASR::Variable_t>(*sym)) {
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
            if (ASRUtils::is_reached_through_host_frame(*v) &&
                    !ASRUtils::is_frame_slot(*v)) {
                if (v->m_storage == ASR::storage_typeType::Parameter) {
                    uses_host_const = true;
                } else {
                    uses_host_var = true;
                }
            }
        } else if (ASR::is_a<ASR::Function_t>(*sym)) {
            ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(sym);
            if (is_dummy_procedure(sym)) {
                uses_host_var = true;
            } else if (ASRUtils::get_FunctionType(fn)->m_deftype ==
                    ASR::deftypeType::Implementation) {
                if (is_call_target) {
                    check_function(fn);
                } else {
                    proc_values.push_back({fn, loc});
                }
            }
        }
    }

    void visit_Function(const ASR::Function_t &x) {
        bool is_iface = ASRUtils::get_FunctionType(x)->m_deftype !=
            ASR::deftypeType::Implementation;
        in_interface += is_iface;
        ASR::BaseWalkVisitor<InternalProcHostUseChecker>::visit_Function(x);
        in_interface -= is_iface;
    }

    void visit_Template(const ASR::Template_t &/*x*/) {}

    void visit_Var(const ASR::Var_t &x) {
        note_symbol(x.m_v, x.base.base.loc, false);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        note_symbol(x.m_name, x.base.base.loc, true);
        ASR::BaseWalkVisitor<InternalProcHostUseChecker>::visit_FunctionCall(x);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        note_symbol(x.m_name, x.base.base.loc, true);
        ASR::BaseWalkVisitor<InternalProcHostUseChecker>::visit_SubroutineCall(x);
    }

    void visit_dtio_binding(const ASR::dtio_binding_t &x) {
        note_symbol(x.m_callback, x.loc, false);
        ASR::BaseWalkVisitor<InternalProcHostUseChecker>::visit_dtio_binding(x);
    }
};

// Finds top-level hosts (Program_t or non-nested Function_t) whose internal
// procedures are called from OpenMP regions and access host variables/constants.
// Only those hosts are lowered with nested_vars before outlining, preserving
// normal pass-pipeline ordering for unrelated procedures. If an OpenMP region
// passes an internal procedure that accesses host variables as a procedure
// value (which would require host-local thunk frame slots), emits a clear
// located diagnostic instead of crashing in ASR verification.
class OMPInternalProcedureFinder:
    public ASRUtils::BlockBodyWalkVisitor<OMPInternalProcedureFinder> {
public:
    diag::Diagnostics &diagnostics;
    std::set<ASR::symbol_t*> hosts_to_lower;
    bool has_error = false;
    size_t omp_depth = 0;

    explicit OMPInternalProcedureFinder(diag::Diagnostics &diagnostics_) :
        diagnostics(diagnostics_) {}

    static ASR::symbol_t* top_level_host(ASR::symbol_t* sym) {
        ASR::symbol_t* owner = ASRUtils::get_asr_owner(sym);
        if (owner == nullptr || (!ASR::is_a<ASR::Program_t>(*owner) &&
                !ASR::is_a<ASR::Function_t>(*owner))) {
            return nullptr;
        }
        while (true) {
            ASR::symbol_t* next = ASRUtils::get_asr_owner(owner);
            if (next != nullptr && (ASR::is_a<ASR::Program_t>(*next) ||
                    ASR::is_a<ASR::Function_t>(*next))) {
                owner = next;
            } else {
                break;
            }
        }
        return owner;
    }

    void report_unsupported_proc_value(ASR::Function_t* fn, const Location &loc) {
        has_error = true;
        diagnostics.message_label(
            "internal procedure '" + std::string(fn->m_name)
                + "' accessing host variables cannot be used as a procedure value inside an openmp region yet",
            {loc},
            "procedure value of host-associated internal procedure is not supported in openmp regions",
            diag::Level::Error, diag::Stage::ASRPass);
    }

    void check_symbol(ASR::symbol_t* sym, const Location &loc, bool is_call_target) {
        if (omp_depth == 0 || has_error || sym == nullptr) return;
        ASR::symbol_t* target = ASRUtils::symbol_get_past_external(sym);
        if (!ASR::is_a<ASR::Function_t>(*target)) return;
        ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(target);
        if (ASRUtils::get_FunctionType(fn)->m_deftype !=
                ASR::deftypeType::Implementation) {
            return;
        }
        ASR::symbol_t* host = top_level_host(target);
        if (host == nullptr) return;

        InternalProcHostUseChecker checker(fn);
        checker.check_function(fn);

        if (!is_call_target && checker.uses_host_var) {
            report_unsupported_proc_value(fn, loc);
            return;
        }
        for (const auto &pv : checker.proc_values) {
            InternalProcHostUseChecker pv_checker(pv.first);
            pv_checker.check_function(pv.first);
            if (pv_checker.uses_host_var) {
                report_unsupported_proc_value(pv.first, pv.second);
                return;
            }
            if (pv_checker.uses_host_const) {
                hosts_to_lower.insert(host);
            }
        }
        if (checker.uses_host_var || checker.uses_host_const) {
            hosts_to_lower.insert(host);
        }
    }

    void visit_OMPRegion(const ASR::OMPRegion_t &x) {
        if (has_error) return;
        bool outermost = (omp_depth == 0);
        omp_depth++;
        if (outermost) {
            for (size_t i = 0; i < x.n_clauses; i++) {
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPIf) continue;
                if (x.m_clauses[i]->type == ASR::omp_clauseType::OMPNumThreads) continue;
                visit_omp_clause(*x.m_clauses[i]);
                if (has_error) break;
            }
            for (size_t i = 0; i < x.n_body && !has_error; i++) {
                visit_stmt(*x.m_body[i]);
            }
        } else {
            ASRUtils::BlockBodyWalkVisitor<OMPInternalProcedureFinder>::visit_OMPRegion(x);
        }
        omp_depth--;
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        check_symbol(x.m_name, x.base.base.loc, true);
        if (!has_error) {
            ASRUtils::BlockBodyWalkVisitor<OMPInternalProcedureFinder>::visit_FunctionCall(x);
        }
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        check_symbol(x.m_name, x.base.base.loc, true);
        if (!has_error) {
            ASRUtils::BlockBodyWalkVisitor<OMPInternalProcedureFinder>::visit_SubroutineCall(x);
        }
    }

    void visit_Var(const ASR::Var_t &x) {
        check_symbol(x.m_v, x.base.base.loc, false);
    }
};

// Lowers every atomic construct, wherever it is nested. It runs after the
// parallel regions are outlined, so that the temporaries it makes are local to
// each thread. An update that the backend can do with an atomic instruction or a
// compare-exchange loop stays an `Atomic` region with one assignment. Any other
// construct becomes its statements between GOMP_atomic_start and GOMP_atomic_end.
class LowerAtomicRegions: public PassUtils::PassVisitor<LowerAtomicRegions> {
    PassOptions pass_options;

    static bool is_pure_atomic_expr(const ASR::expr_t *e) {
        if (!e) return true;
        switch (e->type) {
            case ASR::exprType::Var:
            case ASR::exprType::IntegerConstant:
            case ASR::exprType::UnsignedIntegerConstant:
            case ASR::exprType::RealConstant:
            case ASR::exprType::LogicalConstant:
                return true;
            case ASR::exprType::IntegerBinOp: {
                auto *b = ASR::down_cast<ASR::IntegerBinOp_t>(e);
                return is_pure_atomic_expr(b->m_left) && is_pure_atomic_expr(b->m_right);
            }
            case ASR::exprType::IntegerUnaryMinus:
                return is_pure_atomic_expr(ASR::down_cast<ASR::IntegerUnaryMinus_t>(e)->m_arg);
            case ASR::exprType::Cast:
                return is_pure_atomic_expr(ASR::down_cast<ASR::Cast_t>(e)->m_arg);
            case ASR::exprType::StructInstanceMember: {
                auto *sm = ASR::down_cast<ASR::StructInstanceMember_t>(e);
                return is_pure_atomic_expr(sm->m_v);
            }
            case ASR::exprType::ArrayItem: {
                auto *ai = ASR::down_cast<ASR::ArrayItem_t>(e);
                if (!is_pure_atomic_expr(ai->m_v)) return false;
                for (size_t i = 0; i < ai->n_args; i++) {
                    if (ai->m_args[i].m_left || ai->m_args[i].m_step) return false;
                    if (!is_pure_atomic_expr(ai->m_args[i].m_right)) return false;
                }
                return true;
            }
            default:
                return false;
        }
    }

    static bool atomic_exprs_equal(const ASR::expr_t *a, const ASR::expr_t *b) {
        if (a == b) return true;
        if (!a || !b || a->type != b->type) return false;
        switch (a->type) {
            case ASR::exprType::Var:
                return ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(a)->m_v) ==
                       ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(b)->m_v);
            case ASR::exprType::IntegerConstant:
                return ASR::down_cast<ASR::IntegerConstant_t>(a)->m_n ==
                       ASR::down_cast<ASR::IntegerConstant_t>(b)->m_n;
            case ASR::exprType::IntegerBinOp: {
                auto *ba = ASR::down_cast<ASR::IntegerBinOp_t>(a);
                auto *bb = ASR::down_cast<ASR::IntegerBinOp_t>(b);
                return ba->m_op == bb->m_op &&
                       atomic_exprs_equal(ba->m_left, bb->m_left) &&
                       atomic_exprs_equal(ba->m_right, bb->m_right);
            }
            case ASR::exprType::IntegerUnaryMinus:
                return atomic_exprs_equal(
                    ASR::down_cast<ASR::IntegerUnaryMinus_t>(a)->m_arg,
                    ASR::down_cast<ASR::IntegerUnaryMinus_t>(b)->m_arg);
            case ASR::exprType::Cast: {
                auto *ca = ASR::down_cast<ASR::Cast_t>(a);
                auto *cb = ASR::down_cast<ASR::Cast_t>(b);
                return ca->m_kind == cb->m_kind && atomic_exprs_equal(ca->m_arg, cb->m_arg);
            }
            case ASR::exprType::StructInstanceMember: {
                auto *sa = ASR::down_cast<ASR::StructInstanceMember_t>(a);
                auto *sb = ASR::down_cast<ASR::StructInstanceMember_t>(b);
                return ASRUtils::symbol_get_past_external(sa->m_m) ==
                       ASRUtils::symbol_get_past_external(sb->m_m) &&
                       atomic_exprs_equal(sa->m_v, sb->m_v);
            }
            case ASR::exprType::ArrayItem: {
                auto *aa = ASR::down_cast<ASR::ArrayItem_t>(a);
                auto *ab = ASR::down_cast<ASR::ArrayItem_t>(b);
                if (aa->n_args != ab->n_args || !atomic_exprs_equal(aa->m_v, ab->m_v)) {
                    return false;
                }
                for (size_t i = 0; i < aa->n_args; i++) {
                    if (!atomic_exprs_equal(aa->m_args[i].m_right, ab->m_args[i].m_right)) {
                        return false;
                    }
                }
                return true;
            }
            default:
                return false;
        }
    }

    static bool is_lockfree_atomic_update(const ASR::OMPRegion_t &x) {
        if (x.n_clauses != 0 || x.n_body != 1) return false;
        if (!ASR::is_a<ASR::Assignment_t>(*x.m_body[0])) return false;
        ASR::Assignment_t *assign = ASR::down_cast<ASR::Assignment_t>(x.m_body[0]);
        if (assign->m_overloaded != nullptr || assign->m_move_allocation) return false;
        ASR::expr_t *tgt = assign->m_target;
        if (!ASR::is_a<ASR::Var_t>(*tgt) &&
            !ASR::is_a<ASR::ArrayItem_t>(*tgt) &&
            !ASR::is_a<ASR::StructInstanceMember_t>(*tgt)) {
            return false;
        }
        if (!is_pure_atomic_expr(tgt)) return false;
        ASR::ttype_t *raw_t = ASRUtils::expr_type(tgt);
        if (ASR::is_a<ASR::Allocatable_t>(*raw_t)) return false;
        ASR::ttype_t *t = ASRUtils::type_get_past_pointer(raw_t);
        if (ASRUtils::is_array(t)) return false;
        if (ASR::is_a<ASR::Integer_t>(*t)) {
            int kind = ASR::down_cast<ASR::Integer_t>(t)->m_kind;
            if (kind != 4 && kind != 8) return false;
            if (!ASR::is_a<ASR::IntegerBinOp_t>(*assign->m_value)) return false;
            auto *bin = ASR::down_cast<ASR::IntegerBinOp_t>(assign->m_value);
            if (bin->m_op != ASR::binopType::Add &&
                bin->m_op != ASR::binopType::Sub &&
                bin->m_op != ASR::binopType::Mul) {
                return false;
            }
            if (atomic_exprs_equal(tgt, bin->m_left)) return true;
            if ((bin->m_op == ASR::binopType::Add || bin->m_op == ASR::binopType::Mul) &&
                atomic_exprs_equal(tgt, bin->m_right)) {
                return true;
            }
            return false;
        }
        if (ASR::is_a<ASR::Real_t>(*t)) {
            int kind = ASR::down_cast<ASR::Real_t>(t)->m_kind;
            if (kind != 4 && kind != 8) return false;
            if (!ASR::is_a<ASR::RealBinOp_t>(*assign->m_value)) return false;
            auto *bin = ASR::down_cast<ASR::RealBinOp_t>(assign->m_value);
            if (bin->m_op != ASR::binopType::Add &&
                bin->m_op != ASR::binopType::Sub &&
                bin->m_op != ASR::binopType::Mul &&
                bin->m_op != ASR::binopType::Div) {
                return false;
            }
            if (atomic_exprs_equal(tgt, bin->m_left)) return true;
            if ((bin->m_op == ASR::binopType::Add || bin->m_op == ASR::binopType::Mul) &&
                atomic_exprs_equal(tgt, bin->m_right)) {
                return true;
            }
            return false;
        }
        return false;
    }

    // An operand that the backend evaluates in place. Later passes can put
    // statements in front of the assignment for any other operand, such as
    // a function reference with an array argument.
    static bool is_atomic_operand_evaluated_in_place(const ASR::expr_t *e) {
        switch (e->type) {
            case ASR::exprType::IntegerBinOp: {
                auto *b = ASR::down_cast<ASR::IntegerBinOp_t>(e);
                return b->m_op != ASR::binopType::Pow &&
                    is_atomic_operand_evaluated_in_place(b->m_left) &&
                    is_atomic_operand_evaluated_in_place(b->m_right);
            }
            case ASR::exprType::RealBinOp: {
                auto *b = ASR::down_cast<ASR::RealBinOp_t>(e);
                return b->m_op != ASR::binopType::Pow &&
                    is_atomic_operand_evaluated_in_place(b->m_left) &&
                    is_atomic_operand_evaluated_in_place(b->m_right);
            }
            case ASR::exprType::IntegerUnaryMinus:
                return is_atomic_operand_evaluated_in_place(
                    ASR::down_cast<ASR::IntegerUnaryMinus_t>(e)->m_arg);
            case ASR::exprType::RealUnaryMinus:
                return is_atomic_operand_evaluated_in_place(
                    ASR::down_cast<ASR::RealUnaryMinus_t>(e)->m_arg);
            case ASR::exprType::Cast:
                return is_atomic_operand_evaluated_in_place(
                    ASR::down_cast<ASR::Cast_t>(e)->m_arg);
            default:
                return is_pure_atomic_expr(e);
        }
    }

    // For the lock-free update `x = x op expr` or `x = expr op x`,
    // evaluates `expr` into a scalar temporary before the atomic region
    // unless the backend can evaluate it in place. Only the read and the
    // write of `x` have to be atomic. The temporary is a local variable of
    // the procedure that holds the region, so each thread has its own.
    void evaluate_atomic_operand(ASR::Assignment_t *assign) {
        ASR::expr_t **left = nullptr, **right = nullptr;
        if (ASR::is_a<ASR::IntegerBinOp_t>(*assign->m_value)) {
            auto *bin = ASR::down_cast<ASR::IntegerBinOp_t>(assign->m_value);
            left = &bin->m_left;
            right = &bin->m_right;
        } else {
            auto *bin = ASR::down_cast<ASR::RealBinOp_t>(assign->m_value);
            left = &bin->m_left;
            right = &bin->m_right;
        }
        ASR::expr_t **operand = atomic_exprs_equal(assign->m_target, *left)
            ? right : left;
        if (is_atomic_operand_evaluated_in_place(*operand)) return;
        Location loc = (*operand)->base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        ASR::expr_t *value = b.Variable(current_scope,
            current_scope->get_unique_name("omp_atomic_operand"),
            ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(*operand)), ASR::intentType::Local);
        pass_result.push_back(al, b.Assignment(value, *operand));
        *operand = value;
    }

    ASR::stmt_t *call_runtime(const Location &loc, const std::string &name) {
        return ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
            import_omp_runtime_symbol(al, pass_options, current_scope, loc, name),
            nullptr, nullptr, 0, nullptr, false));
    }

public:
    LowerAtomicRegions(Allocator &al_, const PassOptions &pass_options_):
        PassVisitor(al_, nullptr), pass_options(pass_options_) {}

    void visit_Function(const ASR::Function_t &x) {
        if (pass_options.skip_bodies_defined_elsewhere
                && ASRUtils::is_defined_elsewhere(x)) {
            return;
        }
        PassVisitor::visit_Function(x);
    }

    void visit_OMPRegion(const ASR::OMPRegion_t &x) {
        if (x.m_region != ASR::omp_region_typeType::Atomic) {
            PassVisitor::visit_OMPRegion(x);
            return;
        }
        Location loc = x.base.base.loc;
        pass_result.reserve(al, x.n_body + 2);
        if (is_lockfree_atomic_update(x)) {
            evaluate_atomic_operand(
                ASR::down_cast<ASR::Assignment_t>(x.m_body[0]));
            retain_original_stmt = true;
            return;
        }
        pass_result.push_back(al, call_runtime(loc, "gomp_atomic_start"));
        for (size_t i = 0; i < x.n_body; i++) {
            pass_result.push_back(al, x.m_body[i]);
        }
        pass_result.push_back(al, call_runtime(loc, "gomp_atomic_end"));
    }
};

// Under --fast, privatize loop-invariant scalar `!$OMP ATOMIC` additive
// updates inside outlined OpenMP parallel region functions:
//   DO i = ...
//     !$OMP ATOMIC
//     x = x + delta
//   END DO
// becomes:
//   __omp_atomic_acc = 0
//   DO i = ...
//     __omp_atomic_acc = __omp_atomic_acc + delta
//   END DO
//   !$OMP ATOMIC
//   x = x + __omp_atomic_acc
// when `x` is a non-volatile scalar Real/Integer not otherwise referenced in
// the loop body and the loop has no synchronization or early return/goto.
class PrivatizeLoopScalarAtomicAdds {
    Allocator &al;
    SymbolTable *current_scope = nullptr;

    struct AtomicTargetKey {
        ASR::symbol_t *base_sym = nullptr;   // Var_t::m_v or StructInstanceMember::m_v's Var_t::m_v
        ASR::symbol_t *member_sym = nullptr; // nullptr for Var_t; StructInstanceMember::m_m otherwise
        bool operator<(const AtomicTargetKey &o) const {
            if (base_sym != o.base_sym) return base_sym < o.base_sym;
            return member_sym < o.member_sym;
        }
        bool operator==(const AtomicTargetKey &o) const {
            return base_sym == o.base_sym && member_sym == o.member_sym;
        }
    };

    static bool extract_scalar_target(ASR::expr_t *tgt, AtomicTargetKey &key,
                                      ASR::ttype_t *&val_ty) {
        if (!tgt) return false;
        ASR::ttype_t *raw_t = ASRUtils::expr_type(tgt);
        if (!raw_t || ASR::is_a<ASR::Allocatable_t>(*raw_t)) return false;
        ASR::ttype_t *t = ASRUtils::type_get_past_pointer(raw_t);
        if (ASRUtils::is_array(t)) return false;
        if (ASR::is_a<ASR::Real_t>(*t)) {
            int k = ASR::down_cast<ASR::Real_t>(t)->m_kind;
            if (k != 4 && k != 8) return false;
        } else if (ASR::is_a<ASR::Integer_t>(*t)) {
            int k = ASR::down_cast<ASR::Integer_t>(t)->m_kind;
            if (k != 4 && k != 8) return false;
        } else {
            return false;
        }
        if (ASR::is_a<ASR::Var_t>(*tgt)) {
            ASR::symbol_t *s = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(tgt)->m_v);
            if (!s || !ASR::is_a<ASR::Variable_t>(*s)) return false;
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(s);
            if (v->m_is_volatile) return false;
            key = {s, nullptr};
            val_ty = t;
            return true;
        }
        if (ASR::is_a<ASR::StructInstanceMember_t>(*tgt)) {
            auto *sim = ASR::down_cast<ASR::StructInstanceMember_t>(tgt);
            if (!ASR::is_a<ASR::Var_t>(*sim->m_v)) return false;
            ASR::symbol_t *base = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(sim->m_v)->m_v);
            ASR::symbol_t *mem = ASRUtils::symbol_get_past_external(sim->m_m);
            if (!base || !mem || !ASR::is_a<ASR::Variable_t>(*mem)) return false;
            if (ASR::down_cast<ASR::Variable_t>(mem)->m_is_volatile) return false;
            key = {base, mem};
            val_ty = t;
            return true;
        }
        return false;
    }

    static bool match_atomic_add_sub(const ASR::OMPRegion_t &x,
                                     AtomicTargetKey &key,
                                     ASR::expr_t *&tgt_out,
                                     ASR::expr_t *&delta_out,
                                     ASR::binopType &op_out,
                                     ASR::ttype_t *&val_ty_out) {
        if (x.m_region != ASR::omp_region_typeType::Atomic ||
                x.n_clauses != 0 || x.n_body != 1) {
            return false;
        }
        if (!ASR::is_a<ASR::Assignment_t>(*x.m_body[0])) return false;
        ASR::Assignment_t *assign = ASR::down_cast<ASR::Assignment_t>(x.m_body[0]);
        if (assign->m_overloaded != nullptr || assign->m_move_allocation) return false;
        AtomicTargetKey k;
        ASR::ttype_t *vt = nullptr;
        if (!extract_scalar_target(assign->m_target, k, vt)) return false;

        auto same_tgt = [&](ASR::expr_t *e) -> bool {
            AtomicTargetKey ek;
            ASR::ttype_t *evt = nullptr;
            return extract_scalar_target(e, ek, evt) && ek == k;
        };

        ASR::expr_t *lhs = nullptr;
        ASR::expr_t *rhs = nullptr;
        ASR::binopType op = ASR::binopType::Add;
        if (ASR::is_a<ASR::RealBinOp_t>(*assign->m_value)) {
            auto *bin = ASR::down_cast<ASR::RealBinOp_t>(assign->m_value);
            if (bin->m_op != ASR::binopType::Add && bin->m_op != ASR::binopType::Sub) return false;
            lhs = bin->m_left; rhs = bin->m_right; op = bin->m_op;
        } else if (ASR::is_a<ASR::IntegerBinOp_t>(*assign->m_value)) {
            auto *bin = ASR::down_cast<ASR::IntegerBinOp_t>(assign->m_value);
            if (bin->m_op != ASR::binopType::Add && bin->m_op != ASR::binopType::Sub) return false;
            lhs = bin->m_left; rhs = bin->m_right; op = bin->m_op;
        } else {
            return false;
        }

        if (same_tgt(lhs)) {
            key = k; tgt_out = assign->m_target; delta_out = rhs;
            op_out = op; val_ty_out = vt;
            return true;
        }
        if (op == ASR::binopType::Add && same_tgt(rhs)) {
            key = k; tgt_out = assign->m_target; delta_out = lhs;
            op_out = ASR::binopType::Add; val_ty_out = vt;
            return true;
        }
        return false;
    }

    struct LoopAnalyzer : public ASR::BaseWalkVisitor<LoopAnalyzer> {
        bool has_unsafe_cf_or_sync = false;
        std::map<AtomicTargetKey, std::pair<ASR::expr_t*, ASR::ttype_t*>> candidates;
        std::set<const ASR::OMPRegion_t*> candidate_stmts;
        std::set<AtomicTargetKey> disqualified;
        std::set<ASR::symbol_t*> modified_bases;

        void visit_Return(const ASR::Return_t &) { has_unsafe_cf_or_sync = true; }
        void visit_GoTo(const ASR::GoTo_t &) { has_unsafe_cf_or_sync = true; }

        void visit_OMPRegion(const ASR::OMPRegion_t &x) {
            if (x.m_region != ASR::omp_region_typeType::Atomic) {
                has_unsafe_cf_or_sync = true;
                return;
            }
            AtomicTargetKey k;
            ASR::expr_t *tgt = nullptr, *delta = nullptr;
            ASR::binopType op = ASR::binopType::Add;
            ASR::ttype_t *vt = nullptr;
            if (match_atomic_add_sub(x, k, tgt, delta, op, vt)) {
                candidate_stmts.insert(&x);
                if (candidates.find(k) == candidates.end()) {
                    candidates[k] = {tgt, vt};
                }
                // Visit only the delta expression to ensure `tgt` is not read in `delta`.
                visit_expr(*delta);
                return;
            }
            ASR::BaseWalkVisitor<LoopAnalyzer>::visit_OMPRegion(x);
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
            if (x.m_name) {
                std::string nm = ASRUtils::symbol_name(ASRUtils::symbol_get_past_external(x.m_name));
                if (nm.rfind("gomp_", 0) == 0 || nm.rfind("omp_set_lock", 0) == 0 ||
                        nm.rfind("omp_unset_lock", 0) == 0) {
                    has_unsafe_cf_or_sync = true;
                }
            }
            ASR::BaseWalkVisitor<LoopAnalyzer>::visit_SubroutineCall(x);
        }

        void visit_Assignment(const ASR::Assignment_t &x) {
            if (ASR::is_a<ASR::Var_t>(*x.m_target)) {
                modified_bases.insert(ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(x.m_target)->m_v));
            }
            ASR::BaseWalkVisitor<LoopAnalyzer>::visit_Assignment(x);
        }

        void visit_Var(const ASR::Var_t &x) {
            ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_v);
            disqualified.insert({s, nullptr});
        }

        void visit_StructInstanceMember(const ASR::StructInstanceMember_t &x) {
            if (ASR::is_a<ASR::Var_t>(*x.m_v)) {
                ASR::symbol_t *base = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(x.m_v)->m_v);
                ASR::symbol_t *mem = ASRUtils::symbol_get_past_external(x.m_m);
                disqualified.insert({base, mem});
            }
            ASR::BaseWalkVisitor<LoopAnalyzer>::visit_StructInstanceMember(x);
        }
    };

    void rewrite_stmts_in_loop(ASR::stmt_t **body, size_t n_body,
                               const std::map<AtomicTargetKey, ASR::expr_t*> &acc_vars) {
        for (size_t i = 0; i < n_body; i++) {
            ASR::stmt_t *s = body[i];
            if (ASR::is_a<ASR::OMPRegion_t>(*s)) {
                auto *omp = ASR::down_cast<ASR::OMPRegion_t>(s);
                AtomicTargetKey k;
                ASR::expr_t *tgt = nullptr, *delta = nullptr;
                ASR::binopType op = ASR::binopType::Add;
                ASR::ttype_t *vt = nullptr;
                if (match_atomic_add_sub(*omp, k, tgt, delta, op, vt)) {
                    auto it = acc_vars.find(k);
                    if (it != acc_vars.end()) {
                        Location loc = omp->base.base.loc;
                        ASR::expr_t *acc = it->second;
                        ASR::expr_t *new_val = nullptr;
                        if (ASR::is_a<ASR::Real_t>(*vt)) {
                            new_val = ASRUtils::EXPR(ASR::make_RealBinOp_t(
                                al, loc, acc, op, delta, vt, nullptr));
                        } else {
                            new_val = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(
                                al, loc, acc, op, delta, vt, nullptr));
                        }
                        body[i] = ASRUtils::STMT(ASR::make_Assignment_t(
                            al, loc, acc, new_val, nullptr, false, false, false, false));
                        continue;
                    }
                }
            } else if (ASR::is_a<ASR::If_t>(*s)) {
                auto *iff = ASR::down_cast<ASR::If_t>(s);
                rewrite_stmts_in_loop(iff->m_body, iff->n_body, acc_vars);
                rewrite_stmts_in_loop(iff->m_orelse, iff->n_orelse, acc_vars);
            } else if (ASR::is_a<ASR::DoLoop_t>(*s)) {
                auto *dl = ASR::down_cast<ASR::DoLoop_t>(s);
                rewrite_stmts_in_loop(dl->m_body, dl->n_body, acc_vars);
                rewrite_stmts_in_loop(dl->m_orelse, dl->n_orelse, acc_vars);
            } else if (ASR::is_a<ASR::WhileLoop_t>(*s)) {
                auto *wl = ASR::down_cast<ASR::WhileLoop_t>(s);
                rewrite_stmts_in_loop(wl->m_body, wl->n_body, acc_vars);
                rewrite_stmts_in_loop(wl->m_orelse, wl->n_orelse, acc_vars);
            } else if (ASR::is_a<ASR::Select_t>(*s)) {
                auto *sel = ASR::down_cast<ASR::Select_t>(s);
                for (size_t j = 0; j < sel->n_body; j++) {
                    if (ASR::is_a<ASR::CaseStmt_Range_t>(*sel->m_body[j])) {
                        auto *range = ASR::down_cast<ASR::CaseStmt_Range_t>(sel->m_body[j]);
                        rewrite_stmts_in_loop(range->m_body, range->n_body, acc_vars);
                        continue;
                    }
                    auto *cb = ASR::down_cast<ASR::CaseStmt_t>(sel->m_body[j]);
                    rewrite_stmts_in_loop(cb->m_body, cb->n_body, acc_vars);
                }
                rewrite_stmts_in_loop(sel->m_default, sel->n_default, acc_vars);
            }
        }
    }

    void transform_stmt_list(ASR::stmt_t **&body, size_t &n_body) {
        Vec<ASR::stmt_t*> out;
        out.reserve(al, n_body);
        bool changed = false;
        for (size_t i = 0; i < n_body; i++) {
            ASR::stmt_t *s = body[i];
            if (ASR::is_a<ASR::DoLoop_t>(*s)) {
                ASR::DoLoop_t *dl = ASR::down_cast<ASR::DoLoop_t>(s);
                LoopAnalyzer analyzer;
                for (size_t j = 0; j < dl->n_body; j++) {
                    analyzer.visit_stmt(*dl->m_body[j]);
                }
                std::map<AtomicTargetKey, std::pair<ASR::expr_t*, ASR::ttype_t*>> eligible;
                if (!analyzer.has_unsafe_cf_or_sync) {
                    for (const auto &kv : analyzer.candidates) {
                        const AtomicTargetKey &k = kv.first;
                        if (analyzer.disqualified.count(k)) continue;
                        if (k.member_sym != nullptr && analyzer.modified_bases.count(k.base_sym)) continue;
                        eligible[k] = kv.second;
                    }
                }
                if (!eligible.empty()) {
                    changed = true;
                    Location loc = dl->base.base.loc;
                    std::map<AtomicTargetKey, ASR::expr_t*> acc_vars;
                    std::vector<std::tuple<ASR::expr_t*, ASR::expr_t*, ASR::ttype_t*>> post_flushes;
                    for (const auto &kv : eligible) {
                        ASR::expr_t *tgt = kv.second.first;
                        ASR::ttype_t *vt = kv.second.second;
                        std::string vname = current_scope->get_unique_name("__omp_atomic_acc");
                        ASR::symbol_t *vsym = ASR::down_cast<ASR::symbol_t>(
                            ASRUtils::make_Variable_t_util(
                                al, loc, current_scope, s2c(al, vname), nullptr, 0,
                                ASR::intentType::Local, nullptr, nullptr,
                                ASR::storage_typeType::Default, vt, nullptr,
                                ASR::abiType::Source, ASR::accessType::Public,
                                ASR::presenceType::Required, false));
                        current_scope->add_symbol(vname, vsym);
                        ASR::expr_t *acc_var = ASRUtils::EXPR(ASR::make_Var_t(al, loc, vsym));
                        acc_vars[kv.first] = acc_var;

                        ASR::expr_t *zero = ASR::is_a<ASR::Real_t>(*vt)
                            ? ASRUtils::EXPR(ASR::make_RealConstant_t(al, loc, 0.0, vt))
                            : ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, vt));
                        out.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(
                            al, loc, acc_var, zero, nullptr, false, false, false, false)));
                        post_flushes.emplace_back(tgt, acc_var, vt);
                    }
                    rewrite_stmts_in_loop(dl->m_body, dl->n_body, acc_vars);
                    out.push_back(al, s);
                    for (const auto &pf : post_flushes) {
                        ASR::expr_t *tgt = std::get<0>(pf);
                        ASR::expr_t *acc_var = std::get<1>(pf);
                        ASR::ttype_t *vt = std::get<2>(pf);
                        ASR::expr_t *sum = ASR::is_a<ASR::Real_t>(*vt)
                            ? ASRUtils::EXPR(ASR::make_RealBinOp_t(
                                al, loc, tgt, ASR::binopType::Add, acc_var, vt, nullptr))
                            : ASRUtils::EXPR(ASR::make_IntegerBinOp_t(
                                al, loc, tgt, ASR::binopType::Add, acc_var, vt, nullptr));
                        Vec<ASR::stmt_t*> abody;
                        abody.reserve(al, 1);
                        abody.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(
                            al, loc, tgt, sum, nullptr, false, false, false, false)));
                        out.push_back(al, ASRUtils::STMT(ASR::make_OMPRegion_t(
                            al, loc, ASR::omp_region_typeType::Atomic,
                            nullptr, 0, abody.p, abody.n, ASR::exec_targetType::ExecHostThreads)));
                    }
                    continue;
                }
                // Recurse into inner loops if outer loop was not transformed.
                transform_stmt_list(dl->m_body, dl->n_body);
                transform_stmt_list(dl->m_orelse, dl->n_orelse);
            } else if (ASR::is_a<ASR::If_t>(*s)) {
                auto *iff = ASR::down_cast<ASR::If_t>(s);
                transform_stmt_list(iff->m_body, iff->n_body);
                transform_stmt_list(iff->m_orelse, iff->n_orelse);
            } else if (ASR::is_a<ASR::WhileLoop_t>(*s)) {
                auto *wl = ASR::down_cast<ASR::WhileLoop_t>(s);
                transform_stmt_list(wl->m_body, wl->n_body);
                transform_stmt_list(wl->m_orelse, wl->n_orelse);
            }
            out.push_back(al, s);
        }
        if (changed) {
            body = out.p;
            n_body = out.n;
        }
    }

public:
    explicit PrivatizeLoopScalarAtomicAdds(Allocator &al_) : al(al_) {}

    void run_on_symtab(SymbolTable *st) {
        for (const auto &kv : st->get_scope()) {
            if (ASR::is_a<ASR::Module_t>(*kv.second)) {
                run_on_symtab(ASR::down_cast<ASR::Module_t>(kv.second)->m_symtab);
                continue;
            }
            if (!ASR::is_a<ASR::Function_t>(*kv.second)) continue;
            ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(kv.second);
            if (!fn->m_name) continue;
            std::string nm(fn->m_name);
            if (nm.rfind("lcompilers_parallel_func", 0) != 0 &&
                    nm.rfind("lcompilers_parallel_body", 0) != 0) {
                continue;
            }
            current_scope = fn->m_symtab;
            transform_stmt_list(fn->m_body, fn->n_body);
        }
    }

    void run(ASR::TranslationUnit_t &unit) {
        run_on_symtab(unit.m_symtab);
    }
};

// A threadprivate variable has static storage, one instance of it for each
// thread, which is a thread-local global. A variable of a module is a global
// already. A saved variable of a procedure, a BLOCK or a main program is moved
// here into the translation unit, under a new name, as a private global. The
// procedures outlined from the parallel regions of its scope are in the
// translation unit too, so they refer to it directly, and each thread then
// uses its own copy there as well. A view of a threadprivate common block of
// such a scope is moved with all of its variables in the same way; its
// storage is the thread-local global of the block either way.
static void make_threadprivate_variables_global(Allocator &al,
        OpenMPOutlineState &copies, SymbolTable* tu_scope, SymbolTable* scope) {
    bool is_global_scope = scope == tu_scope ||
        ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(scope->asr_owner));
    std::vector<ASR::Variable_t*> variables;
    std::vector<ASR::CommonBlock_t*> blocks;
    std::vector<SymbolTable*> nested_scopes;
    for (auto &item : scope->get_scope()) {
        ASR::symbol_t* sym = item.second;
        if (ASR::is_a<ASR::Variable_t>(*sym)) {
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
            if (v->m_storage == ASR::storage_typeType::Threadprivate &&
                    !is_global_scope) {
                variables.push_back(v);
            }
        } else if (ASR::is_a<ASR::CommonBlock_t>(*sym)) {
            ASR::CommonBlock_t* block = ASR::down_cast<ASR::CommonBlock_t>(sym);
            if (block->m_storage == ASR::storage_typeType::Threadprivate &&
                    !is_global_scope) {
                blocks.push_back(block);
                for (size_t i = 0; i < block->n_members; i++) {
                    variables.push_back(ASR::down_cast<ASR::Variable_t>(
                        block->m_members[i]));
                }
                for (size_t i = 0; i < block->n_associations; i++) {
                    variables.push_back(ASR::down_cast<ASR::Variable_t>(
                        block->m_associations[i].m_variable));
                }
            }
        } else if (ASR::is_a<ASR::Module_t>(*sym) ||
                ASR::is_a<ASR::Program_t>(*sym) ||
                ASR::is_a<ASR::Function_t>(*sym) ||
                ASR::is_a<ASR::Block_t>(*sym) ||
                ASR::is_a<ASR::AssociateBlock_t>(*sym)) {
            nested_scopes.push_back(ASRUtils::symbol_symtab(sym));
        }
    }
    for (SymbolTable* nested_scope : nested_scopes) {
        make_threadprivate_variables_global(al, copies, tu_scope, nested_scope);
        if (copies.failed) return;
    }
    for (ASR::Variable_t* v : variables) {
        if (v->m_type_declaration != nullptr) {
            // The global could only have a copy of a type declared outside
            // a module, which is not the type of the scope's other variables.
            ASR::symbol_t* type_owner = ASRUtils::get_asr_owner(
                ASRUtils::symbol_get_past_external(v->m_type_declaration));
            if (type_owner == nullptr || !ASR::is_a<ASR::Module_t>(*type_owner)) {
                copies.failed = true;
                copies.diagnostics.message_label(
                    "threadprivate variable '" + std::string(v->m_name) +
                    "' of a derived type that is not declared in a module "
                    "is not supported yet", {v->base.base.loc}, "not supported yet",
                    diag::Level::Error, diag::Stage::ASRPass);
                return;
            }
        }
        std::string owner = ASRUtils::symbol_name(ASRUtils::get_asr_owner(&v->base));
        std::string name = tu_scope->get_unique_name("__lcompilers_threadprivate_"
            + owner + "_" + std::string(v->m_name), false);
        scope->erase_symbol(v->m_name);
        v->m_name = s2c(al, name);
        v->m_parent_symtab = tu_scope;
        v->m_access = ASR::accessType::Private;
        // A global is initialized with the folded value of its initializer,
        // which refers to nothing out of the scope it is moved from.
        if (v->m_value != nullptr) {
            v->m_symbolic_value = v->m_value;
        }
        tu_scope->add_symbol(name, &v->base);
        if (v->m_type_declaration != nullptr) {
            v->m_type_declaration = import_struct_declaration(al, copies,
                tu_scope, v->m_type_declaration);
        }
    }
    for (ASR::CommonBlock_t* block : blocks) {
        std::string owner = ASRUtils::symbol_name(ASRUtils::get_asr_owner(&block->base));
        std::string name = tu_scope->get_unique_name(std::string(block->m_name)
            + "~" + owner, false);
        scope->erase_symbol(block->m_name);
        block->m_name = s2c(al, name);
        block->m_parent_symtab = tu_scope;
        tu_scope->add_symbol(name, &block->base);
    }
}

void pass_replace_openmp(Allocator &al, ASR::TranslationUnit_t &unit,
                            const PassOptions &pass_options) {
    if (pass_options.openmp) {
        LCOMPILERS_ASSERT(pass_options.diagnostics != nullptr);
        OpenMPOutlineState copies(*pass_options.diagnostics);
        make_threadprivate_variables_global(al, copies, unit.m_symtab, unit.m_symtab);
        if (copies.failed) return;
        OMPInternalProcedureFinder finder(*pass_options.diagnostics);
        finder.visit_TranslationUnit(unit);
        if (finder.has_error) return;
        if (!finder.hosts_to_lower.empty()) {
            pass_nested_vars_for_hosts(al, unit, pass_options, finder.hosts_to_lower);
            if (pass_options.diagnostics->has_error()) return;
        }
        ParallelRegionVisitor v(al, pass_options);
        // The outlined region procedures are reachable only through the
        // function pointers this translation unit passes to the OpenMP
        // runtime, and their names are unique only within it.
        PassUtils::make_new_tu_functions_private(unit, [&]() {
            v.visit_TranslationUnit(unit);
        });
        if (v.failed()) return;
        LowerAtomicRegions atomics(al, pass_options);
        atomics.visit_TranslationUnit(unit);
        if (pass_options.fast) {
            PrivatizeLoopScalarAtomicAdds privatizer(al);
            privatizer.run(unit);
        }
        RepointCallArguments r(al, pass_options.skip_bodies_defined_elsewhere);
        r.visit_TranslationUnit(unit);
        // The outlined procedures call omp_lib (GOMP) functions and call and
        // reference procedures of the code they were moved from.
        PassUtils::UpdateDependenciesVisitor u(al);
        u.visit_TranslationUnit(unit);
    }
    return;
}

} // namespace LCompilers
