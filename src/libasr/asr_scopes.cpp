#include <functional>
#include <iomanip>
#include <sstream>
#include <unordered_set>

#include <libasr/asr_scopes.h>
#include <libasr/asr_utils.h>
#include <libasr/pass/pass_utils.h>

std::string lcompilers_unique_ID_separate_compilation;
std::string lcompilers_commandline_options;

namespace LCompilers  {

namespace {

// Collects every symbol in `target_symtab` transitively referenced by a
// procedure's interface (its dummy arguments, return variable, and signature),
// so local-only variables, nested blocks, and internal helpers can be pruned
// when the procedure's body is stripped.
class InterfaceSymbolCollector : public ASR::BaseWalkVisitor<InterfaceSymbolCollector> {
public:
    SymbolTable *target_symtab;
    std::unordered_set<const ASR::symbol_t*> kept;

    explicit InterfaceSymbolCollector(SymbolTable *symtab) : target_symtab(symtab) {}

    void mark_symbol(const ASR::symbol_t *s) {
        if (!s) return;
        SymbolTable *parent = ASRUtils::symbol_parent_symtab(const_cast<ASR::symbol_t*>(s));
        if (parent != target_symtab) return;
        if (!kept.insert(s).second) return;
        if (ASR::is_a<ASR::Variable_t>(*s)) {
            const ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(s);
            visit_ttype(*v->m_type);
            if (v->m_type_declaration) mark_symbol(v->m_type_declaration);
            if (v->m_symbolic_value) visit_expr(*v->m_symbolic_value);
            if (v->m_value) visit_expr(*v->m_value);
        } else if (ASR::is_a<ASR::Function_t>(*s)) {
            const ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(s);
            visit_ttype(*fn->m_function_signature);
            for (size_t i = 0; i < fn->n_args; i++) visit_expr(*fn->m_args[i]);
            if (fn->m_return_var) visit_expr(*fn->m_return_var);
            // What the procedure declares can refer to this scope too: the
            // interface of a dummy procedure IMPORTs its types from here.
            for (const auto &nested : fn->m_symtab->get_scope()) {
                visit_symbol(*nested.second);
            }
        }
    }

    void visit_Var(const ASR::Var_t &x) {
        mark_symbol(x.m_v);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        mark_symbol(x.m_name);
        if (x.m_original_name) mark_symbol(x.m_original_name);
        ASR::BaseWalkVisitor<InterfaceSymbolCollector>::visit_FunctionCall(x);
    }

    void visit_StructType(const ASR::StructType_t &x) {
        // StructType itself does not store the symbol pointer; Variable::m_type_declaration does.
        ASR::BaseWalkVisitor<InterfaceSymbolCollector>::visit_StructType(x);
    }

    void visit_Variable(const ASR::Variable_t &x) {
        if (x.m_type_declaration) mark_symbol(x.m_type_declaration);
        ASR::BaseWalkVisitor<InterfaceSymbolCollector>::visit_Variable(x);
    }

    void visit_Struct(const ASR::Struct_t &x) {
        if (x.m_parent) mark_symbol(x.m_parent);
        if (x.m_kind_template) mark_symbol(x.m_kind_template);
        for (size_t i = 0; i < x.n_dependencies; i++) {
            if (ASR::symbol_t *dep = target_symtab->get_symbol(x.m_dependencies[i])) {
                mark_symbol(dep);
            }
        }
        ASR::BaseWalkVisitor<InterfaceSymbolCollector>::visit_Struct(x);
    }

    void visit_GenericProcedure(const ASR::GenericProcedure_t &x) {
        for (size_t i = 0; i < x.n_procs; i++) {
            mark_symbol(x.m_procs[i]);
        }
    }

    void visit_StructMethodDeclaration(const ASR::StructMethodDeclaration_t &x) {
        mark_symbol(x.m_proc);
    }
};

// Returns true if `symtab`, or a procedure or block scope nested in it,
// declares a derived type, enum or union. Module-level ExternalSymbols (e.g.
// for components referenced in a procedure body) may point into such types.
bool scope_declares_local_type(SymbolTable *symtab) {
    for (const auto &kv : symtab->get_scope()) {
        ASR::symbol_t *s = kv.second;
        if (ASR::is_a<ASR::Struct_t>(*s)
                || ASR::is_a<ASR::Enum_t>(*s)
                || ASR::is_a<ASR::Union_t>(*s)) {
            return true;
        }
        if ((ASR::is_a<ASR::Function_t>(*s)
                    || ASR::is_a<ASR::Block_t>(*s)
                    || ASR::is_a<ASR::AssociateBlock_t>(*s))
                && scope_declares_local_type(ASRUtils::symbol_symtab(s))) {
            return true;
        }
    }
    return false;
}

void prune_dead_function_locals(ASR::Function_t *fn) {
    SymbolTable *symtab = fn->m_symtab;
    if (!symtab || symtab->get_scope().empty()) return;

    InterfaceSymbolCollector collector(symtab);
    for (size_t i = 0; i < fn->n_args; i++) {
        collector.visit_expr(*fn->m_args[i]);
    }
    if (fn->m_return_var) {
        collector.visit_expr(*fn->m_return_var);
    }
    collector.visit_ttype(*fn->m_function_signature);

    std::function<void(ASR::Block_t*)> strip_block = [&](ASR::Block_t *blk) {
        blk->m_body = nullptr;
        blk->n_body = 0;
        std::vector<std::string> to_erase_in_block;
        for (const auto &bkv : blk->m_symtab->get_scope()) {
            ASR::symbol_t *bs = bkv.second;
            if (ASR::is_a<ASR::Block_t>(*bs)) {
                strip_block(ASR::down_cast<ASR::Block_t>(bs));
            } else if (ASR::is_a<ASR::AssociateBlock_t>(*bs) ||
                    (ASR::is_a<ASR::Variable_t>(*bs) &&
                     ASR::down_cast<ASR::Variable_t>(bs)->m_common_block == nullptr)) {
                to_erase_in_block.push_back(bkv.first);
            }
        }
        for (const std::string &name : to_erase_in_block) {
            blk->m_symtab->erase_symbol(name);
        }
    };

    // Strip block bodies first, and mark any symbols referenced by preserved
    // local declarations (types, generics, method declarations, blocks) so
    // their ExternalSymbols (e.g. Struct::m_parent) are not erased.
    for (const auto &kv : symtab->get_scope()) {
        ASR::symbol_t *s = kv.second;
        if (ASR::is_a<ASR::Block_t>(*s)) {
            ASR::Block_t *blk = ASR::down_cast<ASR::Block_t>(s);
            strip_block(blk);
            collector.visit_Block(*blk);
        } else if (ASR::is_a<ASR::Struct_t>(*s)) {
            collector.visit_Struct(*ASR::down_cast<ASR::Struct_t>(s));
        } else if (ASR::is_a<ASR::Enum_t>(*s)) {
            collector.visit_Enum(*ASR::down_cast<ASR::Enum_t>(s));
        } else if (ASR::is_a<ASR::Union_t>(*s)) {
            collector.visit_Union(*ASR::down_cast<ASR::Union_t>(s));
        } else if (ASR::is_a<ASR::GenericProcedure_t>(*s)) {
            collector.visit_GenericProcedure(*ASR::down_cast<ASR::GenericProcedure_t>(s));
        } else if (ASR::is_a<ASR::StructMethodDeclaration_t>(*s)) {
            collector.visit_StructMethodDeclaration(*ASR::down_cast<ASR::StructMethodDeclaration_t>(s));
        } else if (ASR::is_a<ASR::Function_t>(*s)
                && scope_declares_local_type(ASR::down_cast<ASR::Function_t>(s)->m_symtab)) {
            // Keep an internal procedure that declares local types (its own
            // body is stripped when its scope is processed), together with
            // the host symbols its interface and declarations refer to.
            collector.mark_symbol(s);
        }
    }

    std::vector<std::string> to_erase;
    for (const auto &kv : symtab->get_scope()) {
        const ASR::symbol_t *s = kv.second;
        if (collector.kept.count(s)) continue;
        // Preserve local type declarations, blocks (which may hold local types
        // referenced by module-level ExternalSymbols), and common-block
        // variables.
        if (ASR::is_a<ASR::Block_t>(*s)
                || ASR::is_a<ASR::Struct_t>(*s)
                || ASR::is_a<ASR::Enum_t>(*s)
                || ASR::is_a<ASR::Union_t>(*s)
                || ASR::is_a<ASR::CommonBlock_t>(*s)
                || ASR::is_a<ASR::GenericProcedure_t>(*s)
                || ASR::is_a<ASR::StructMethodDeclaration_t>(*s)) {
            continue;
        }
        if (ASR::is_a<ASR::Variable_t>(*s)) {
            const ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(s);
            if (v->m_common_block != nullptr) continue;
        }
        to_erase.push_back(kv.first);
    }
    for (const std::string &name : to_erase) {
        symtab->erase_symbol(name);
    }
}

} // namespace

template< typename T >
std::string hexify(T i)
{
    std::stringbuf buf;
    std::ostream os(&buf);
    os << std::setfill('0') << std::setw(sizeof(T) * 2) << std::hex << i;
    return buf.str();
}

unsigned int symbol_table_counter = 0;

SymbolTable::SymbolTable(SymbolTable *parent) : parent{parent} {
    symbol_table_counter++;
    counter = symbol_table_counter;
}

SymbolTable* SymbolTable::get_tu_scope() {
    SymbolTable* s = this;
    while (s->parent && !ASRUtils::is_tu_scope(s)) {
        s = s->parent;
    }
    return s;
}

void SymbolTable::reset_global_counter() {
    symbol_table_counter = 0;
}

void SymbolTable::mark_all_variables_external(Allocator &al, bool strip_bodies) {
    for (auto &a : scope) {
        switch (a.second->type) {
            case (ASR::symbolType::Variable) : {
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(a.second);
                // A variable in a common block has no storage of its own to
                // refer to; its block becomes External below.
                if ( v->m_abi == ASR::abiType::BindC ||
                        v->m_common_block != nullptr ) {
                    break;
                }
                v->m_abi = ASR::abiType::ExternalUndefined;
                break;
            }
            case (ASR::symbolType::CommonBlock) : {
                ASR::CommonBlock_t *c = ASR::down_cast<ASR::CommonBlock_t>(a.second);
                c->m_role = ASR::common_block_roleType::External;
                break;
            }
            case (ASR::symbolType::Enum) : {
                ASR::Enum_t *en = ASR::down_cast<ASR::Enum_t>(a.second);
                en->m_abi = ASR::abiType::ExternalUndefined;
                en->m_symtab->mark_all_variables_external(al, strip_bodies);
                break;
            }
            case (ASR::symbolType::Function) : {
                ASR::Function_t *v = ASR::down_cast<ASR::Function_t>(a.second);
                ASR::FunctionType_t* v_func_type = ASR::down_cast<ASR::FunctionType_t>(v->m_function_signature);
                // An ImplicitInterface keeps its deftype: it is an
                // interface-less external whose argument list is unknown, and
                // must not look like a genuine zero-argument interface after
                // a .mod round-trip.
                if (v_func_type->m_abi != ASR::abiType::ExternalUndefined && v_func_type->m_abi != ASR::abiType::BindC) {
                    v_func_type->m_abi = ASR::abiType::ExternalUndefined;
                } else if (v_func_type->m_abi == ASR::abiType::BindC) {
                    v_func_type->m_deftype = ASR::deftypeType::Interface;
                }
                if (strip_bodies &&
                        (v_func_type->m_deftype == ASR::deftypeType::Interface ||
                         (v_func_type->m_abi == ASR::abiType::ExternalUndefined &&
                          v_func_type->m_deftype == ASR::deftypeType::Implementation &&
                          !ASRUtils::is_eligible_for_available_externally_body(*v)))) {
                    v->m_body = nullptr;
                    v->n_body = 0;
                    v->m_dependencies = nullptr;
                    v->n_dependencies = 0;
                    prune_dead_function_locals(v);
                }
                v->m_symtab->mark_all_variables_external(al, strip_bodies);
                break;
            }
            case (ASR::symbolType::Module) : {
                ASR::Module_t *v = ASR::down_cast<ASR::Module_t>(a.second);
                if ( !startswith(v->m_name, "lfortran_intrinsic") ) {
                    v->m_symtab->mark_all_variables_external(al, strip_bodies);
                }
                break;
            }
            // What a program unit declares is referred to, as the code of
            // the unit itself is, only through its views of common blocks.
            case (ASR::symbolType::Program) : {
                ASR::down_cast<ASR::Program_t>(a.second)->m_symtab
                    ->mark_all_variables_external(al, strip_bodies);
                break;
            }
            case (ASR::symbolType::BlockData) : {
                ASR::down_cast<ASR::BlockData_t>(a.second)->m_symtab
                    ->mark_all_variables_external(al, strip_bodies);
                break;
            }
            default : {};
        }
    }
}

ASR::symbol_t *SymbolTable::find_scoped_symbol(const std::string &name,
        size_t n_scope_names, char **m_scope_names) {
    const SymbolTable *s = this;
    for(size_t i=0; i < n_scope_names; i++) {
        std::string scope_name = m_scope_names[i];
        if (s->scope.find(scope_name) != s->scope.end()) {
            ASR::symbol_t *sym = s->scope.at(scope_name);
            s = ASRUtils::symbol_symtab(sym);
            if (s == nullptr) {
                // The m_scope_names[i] found in the appropriate symbol table,
                // but points to a symbol that itself does not have a symbol
                // table
                return nullptr;
            }
        } else {
            // The m_scope_names[i] not found in the appropriate symbol table
            return nullptr;
        }
    }
    if (s->scope.find(name) != s->scope.end()) {
        ASR::symbol_t *sym = s->scope.at(name);
        LCOMPILERS_ASSERT(sym)
        return sym;
    } else {
        // The `name` not found in the appropriate symbol table
        return nullptr;
    }
}

std::string SymbolTable::get_unique_name(const std::string &name, bool use_unique_id) {
    std::string base_name = name;
    if (use_unique_id && !lcompilers_unique_ID_separate_compilation.empty()) {
        base_name += "_" + lcompilers_unique_ID_separate_compilation;
    }
    if (scope.find(base_name) == scope.end()) {
        return base_name;
    }
    // Start from the counter where the previous search for `base_name` stopped,
    // so that creating many symbols with the same name is not quadratic.
    int &counter = unique_name_counter[base_name];
    if (counter == 0) {
        counter = 1;
    }
    std::string unique_name = base_name + std::to_string(counter);
    while (scope.find(unique_name) != scope.end()) {
        counter++;
        unique_name = base_name + std::to_string(counter);
    }
    return unique_name;
}

} // namespace LCompilers
