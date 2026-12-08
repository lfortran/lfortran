#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/unused_functions.h>

#include <cstring>
#include <set>


namespace LCompilers {

// Platform dependent fast unique hash:
uint64_t static get_hash(ASR::asr_t *node)
{
    return (uint64_t)node;
}

class CollectUnusedFunctionsVisitor :
    public ASR::BaseWalkVisitor<CollectUnusedFunctionsVisitor>
{
public:
    std::map<uint64_t, std::string> fn_declarations;
    std::map<uint64_t, std::string> fn_used;

    void mark_global_init_used(const char *global_init, SymbolTable *symtab) {
        if (global_init == nullptr) return;
        mark_procedure_used(symtab->get_symbol(global_init));
    }

    void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
        mark_global_init_used(x.m_global_init, x.m_symtab);
        ASR::BaseWalkVisitor<CollectUnusedFunctionsVisitor>::visit_TranslationUnit(x);
    }

    void visit_Program(const ASR::Program_t &x) {
        mark_global_init_used(x.m_global_init, x.m_symtab);
        ASR::BaseWalkVisitor<CollectUnusedFunctionsVisitor>::visit_Program(x);
    }

    void visit_Module(const ASR::Module_t &x) {
        mark_global_init_used(x.m_global_init, x.m_symtab);
        ASR::BaseWalkVisitor<CollectUnusedFunctionsVisitor>::visit_Module(x);
    }

    void visit_Function(const ASR::Function_t &x) {
        uint64_t h = get_hash((ASR::asr_t*)&x);
        if (ASRUtils::get_FunctionType(x)->m_abi != ASR::abiType::BindC
         && ASRUtils::get_FunctionType(x)->m_abi != ASR::abiType::BindPython) {
            fn_declarations[h] = x.m_name;
        }

        for( size_t i = 0; i < x.n_args; i++ ) {
            ASR::Var_t* arg_var = ASR::down_cast<ASR::Var_t>(x.m_args[i]);
            // Consider a function as argument as used
            if( ASR::is_a<ASR::Function_t>(*arg_var->m_v) ) {
                uint64_t h = get_hash((ASR::asr_t*)arg_var->m_v);
                fn_used[h] = ASR::down_cast<ASR::Function_t>(arg_var->m_v)->m_name;
            } else if( ASR::is_a<ASR::ExternalSymbol_t>(*arg_var->m_v) ) {
                // A use-associated procedure as a dummy argument, e.g. the
                // procedure actual an interface built for a call is declared
                // with.
                ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(
                    arg_var->m_v);
                fn_used[get_hash((ASR::asr_t*)ext)] = ext->m_name;
                if (ext->m_external != nullptr) {
                    fn_used[get_hash((ASR::asr_t*)ext->m_external)] = ext->m_name;
                }
            } else if( ASR::is_a<ASR::Variable_t>(*arg_var->m_v) ){
                ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(arg_var->m_v);
                if(v->m_type_declaration){
                    ASR::symbol_t* func = v->m_type_declaration;
                    if(ASR::is_a<ASR::ExternalSymbol_t>(*func)){
                        uint64_t h = get_hash((ASR::asr_t*)func);
                        fn_used[h] = ASR::down_cast<ASR::ExternalSymbol_t>(func)->m_name;
                        func = ASR::down_cast<ASR::ExternalSymbol_t>(func)->m_external;
                    }
                    if(ASR::is_a<ASR::Function_t>(*func)){
                        uint64_t h = get_hash((ASR::asr_t*)func);
                        fn_used[h] = ASR::down_cast<ASR::Function_t>(func)->m_name;
                    }
                }
            }
        }

        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
        }
        for (size_t i=0; i<x.n_body; i++) {
            visit_stmt(*x.m_body[i]);
        }
        visit_ttype(*x.m_function_signature);
    }

    void visit_GenericProcedure(const ASR::GenericProcedure_t &x) {
        uint64_t h = get_hash((ASR::asr_t*)&x);
        fn_declarations[h] = x.m_name;
    }

    void visit_ExternalSymbol(const ASR::ExternalSymbol_t &x) {
        if (x.m_external != nullptr) {
            // A component of a procedure-local type is named from the module,
            // with a scope path through that procedure. Removing the procedure
            // leaves the external symbol with nowhere to resolve. A symbol of
            // the procedure itself, such as the frame a nested variable pass
            // builds, is not such a use: keeping every procedure that owns
            // one would emit two module procedures of the same name.
            ASR::symbol_t *owner = ASRUtils::symbol_get_past_external(x.m_external);
            SymbolTable *fn_scope = nullptr;
            while (owner != nullptr) {
                owner = ASRUtils::get_asr_owner(owner);
                if (owner != nullptr && ASR::is_a<ASR::Function_t>(*owner)) {
                    fn_scope = ASR::down_cast<ASR::Function_t>(owner)->m_symtab;
                    if (!ASRUtils::is_scope_between(fn_scope, x.m_parent_symtab,
                            nullptr)) {
                        fn_used[get_hash((ASR::asr_t*)owner)] =
                            ASRUtils::symbol_name(owner);
                    }
                }
            }
        }
        if (x.m_external != nullptr && ASR::is_a<ASR::Function_t>(*x.m_external)) {
            uint64_t h = get_hash((ASR::asr_t*)&x);
            fn_declarations[h] = x.m_name;
            h = get_hash((ASR::asr_t*)x.m_external);
            fn_used[h] = x.m_name;
        }
        if (ASR::is_a<ASR::GenericProcedure_t>(*x.m_external)) {
            uint64_t h = get_hash((ASR::asr_t*)&x);
            fn_declarations[h] = x.m_name;
            h = get_hash((ASR::asr_t*)x.m_external);
            fn_used[h] = x.m_name;
        }
    }


    template <typename T>
    void visit_FuncSubCall(const T& x) {
        {
            const ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_name);
            if (ASR::is_a<ASR::Function_t>(*s)) {
                ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
                std::string name = f->m_name;
                uint64_t h = get_hash((ASR::asr_t*)f);
                fn_used[h] = name;
                h = get_hash((ASR::asr_t*)x.m_name);
                fn_used[h] = name;
            }
            if (ASR::is_a<ASR::GenericProcedure_t>(*s)) {
                ASR::GenericProcedure_t *g = ASR::down_cast<ASR::GenericProcedure_t>(s);
                std::string name = g->m_name;
                uint64_t h = get_hash((ASR::asr_t*)g);
                fn_used[h] = name;
                h = get_hash((ASR::asr_t*)x.m_name);
                fn_used[h] = name;
            }
        }
        if (x.m_original_name) {
            const ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_original_name);
            if (ASR::is_a<ASR::Function_t>(*s)) {
                ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
                std::string name = f->m_name;
                uint64_t h = get_hash((ASR::asr_t*)f);
                fn_used[h] = name;
                h = get_hash((ASR::asr_t*)x.m_original_name);
                fn_used[h] = name;
            }
            if (ASR::is_a<ASR::GenericProcedure_t>(*s)) {
                ASR::GenericProcedure_t *g = ASR::down_cast<ASR::GenericProcedure_t>(s);
                std::string name = g->m_name;
                uint64_t h = get_hash((ASR::asr_t*)g);
                fn_used[h] = name;
                h = get_hash((ASR::asr_t*)x.m_original_name);
                fn_used[h] = name;
            }
        }
        for (size_t i=0; i<x.n_args; i++) {
            if( x.m_args[i].m_value ) {
                visit_expr(*(x.m_args[i].m_value));
            }
            if (x.m_args[i].m_value && ASR::is_a<ASR::Var_t>(*x.m_args[i].m_value)) {
                ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(x.m_args[i].m_value);
                if (ASR::is_a<ASR::ExternalSymbol_t>(*var->m_v)) {
                    ASR::ExternalSymbol_t* extsym = ASR::down_cast<ASR::ExternalSymbol_t>(var->m_v);
                    uint64_t h = get_hash((ASR::asr_t*)extsym);
                    fn_used[h] = extsym->m_name;
                }
            }
        }
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        visit_FuncSubCall(x);
        visit_ttype(*x.m_type);
        if (x.m_value)
            visit_expr(*x.m_value);
        if (x.m_dt)
            visit_expr(*x.m_dt);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        visit_FuncSubCall(x);
        if (x.m_dt)
            visit_expr(*x.m_dt);
    }

    void visit_Var(const ASR::Var_t &x) {
        const ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_v);
        if (ASR::is_a<ASR::Function_t>(*s)) {
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            std::string name = f->m_name;
            uint64_t h = get_hash((ASR::asr_t*)f);
            fn_used[h] = name;
            h = get_hash((ASR::asr_t*)x.m_v);
            fn_used[h] = name;
        }
        if (ASR::is_a<ASR::GenericProcedure_t>(*s)) {
            ASR::GenericProcedure_t *g = ASR::down_cast<ASR::GenericProcedure_t>(s);
            std::string name = g->m_name;
            uint64_t h = get_hash((ASR::asr_t*)g);
            fn_used[h] = name;
            h = get_hash((ASR::asr_t*)x.m_v);
            fn_used[h] = name;
        }
    }

    // An array constant of derived type holds its elements as expressions,
    // which can name procedures: a structure constant gives a procedure
    // pointer component its target, as in `[t(f), t(g)]`.
    void visit_ArrayConstant(const ASR::ArrayConstant_t &x) {
        ASR::BaseWalkVisitor<CollectUnusedFunctionsVisitor>::visit_ArrayConstant(x);
        ASR::ttype_t* element_type = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable(x.m_type));
        if (!ASR::is_a<ASR::StructType_t>(*element_type)) {
            return;
        }
        ASR::expr_t** elements = static_cast<ASR::expr_t**>(x.m_data);
        size_t n = (size_t) ASRUtils::get_fixed_size_of_array(x.m_type);
        for (size_t i = 0; i < n; i++) {
            visit_expr(*elements[i]);
        }
    }

    // A cast of a procedure to another interface names that interface, and
    // nothing calls it.
    void visit_FunctionPointerCast(const ASR::FunctionPointerCast_t &x) {
        ASR::BaseWalkVisitor<CollectUnusedFunctionsVisitor>::visit_FunctionPointerCast(x);
        if (x.m_to == nullptr) return;
        ASR::symbol_t *to = x.m_to;
        if (ASR::is_a<ASR::ExternalSymbol_t>(*to)) {
            fn_used[get_hash((ASR::asr_t*)to)] =
                ASR::down_cast<ASR::ExternalSymbol_t>(to)->m_name;
            to = ASR::down_cast<ASR::ExternalSymbol_t>(to)->m_external;
        }
        if (to != nullptr && ASR::is_a<ASR::Function_t>(*to)) {
            fn_used[get_hash((ASR::asr_t*)to)] =
                ASR::down_cast<ASR::Function_t>(to)->m_name;
        }
    }

    // A procedure declaration such as `procedure(iface) :: p` names its
    // interface through the variable's type declaration, and nothing calls
    // that interface. Removing it would leave the variable pointing at a
    // symbol that is no longer in its scope. The dummy arguments of a
    // function are covered above; this covers every other variable, such as
    // the ones the nested-variable pass moves into a synthetic module.
    void visit_Variable(const ASR::Variable_t &x) {
        ASR::BaseWalkVisitor<CollectUnusedFunctionsVisitor>::visit_Variable(x);
        if (x.m_type_declaration == nullptr) return;
        ASR::symbol_t *decl = x.m_type_declaration;
        if (ASR::is_a<ASR::ExternalSymbol_t>(*decl)) {
            fn_used[get_hash((ASR::asr_t*)decl)] =
                ASR::down_cast<ASR::ExternalSymbol_t>(decl)->m_name;
            decl = ASR::down_cast<ASR::ExternalSymbol_t>(decl)->m_external;
        }
        if (decl != nullptr && ASR::is_a<ASR::Function_t>(*decl)) {
            fn_used[get_hash((ASR::asr_t*)decl)] =
                ASR::down_cast<ASR::Function_t>(decl)->m_name;
        }
    }

    // Marks a procedure and the external symbol naming it as used.
    void mark_procedure_used(ASR::symbol_t *sym) {
        if (sym == nullptr) return;
        if (ASR::is_a<ASR::ExternalSymbol_t>(*sym)) {
            fn_used[get_hash((ASR::asr_t*)sym)] =
                ASR::down_cast<ASR::ExternalSymbol_t>(sym)->m_name;
            sym = ASR::down_cast<ASR::ExternalSymbol_t>(sym)->m_external;
        }
        if (sym != nullptr && ASR::is_a<ASR::Function_t>(*sym)) {
            fn_used[get_hash((ASR::asr_t*)sym)] =
                ASR::down_cast<ASR::Function_t>(sym)->m_name;
        }
    }

    // Formatted output that dispatches to a defined output procedure uses
    // that procedure and its callback, although nothing calls them there.
    void visit_dtio_binding(const ASR::dtio_binding_t &x) {
        mark_procedure_used(x.m_procedure);
        mark_procedure_used(x.m_callback);
    }

    void visit_Struct(const ASR::Struct_t &x) {
        // Mark final procedures (stored in member_functions) as used
        for (size_t i = 0; i < x.n_member_functions; i++) {
            ASR::symbol_t* sym = x.m_symtab->parent->get_symbol(x.m_member_functions[i]);
            if (sym) {
                ASR::symbol_t* resolved = ASRUtils::symbol_get_past_external(sym);
                if (ASR::is_a<ASR::Function_t>(*resolved)) {
                    uint64_t h = get_hash((ASR::asr_t*)resolved);
                    fn_used[h] = x.m_member_functions[i];
                    h = get_hash((ASR::asr_t*)sym);
                    fn_used[h] = x.m_member_functions[i];
                }
            }
        }
        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
        }
    }

    void visit_StructMethodDeclaration(const ASR::StructMethodDeclaration_t &x) {
        const ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_proc);
        if (ASR::is_a<ASR::Function_t>(*s)) {
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            std::string name = f->m_name;
            uint64_t h = get_hash((ASR::asr_t*)f);
            fn_used[h] = name;
            h = get_hash((ASR::asr_t*)x.m_proc);
            fn_used[h] = name;
        }
        if (ASR::is_a<ASR::GenericProcedure_t>(*s)) {
            ASR::GenericProcedure_t *g = ASR::down_cast<ASR::GenericProcedure_t>(s);
            std::string name = g->m_name;
            uint64_t h = get_hash((ASR::asr_t*)g);
            fn_used[h] = name;
            h = get_hash((ASR::asr_t*)x.m_proc);
            fn_used[h] = name;
        }
    }

};

// Returns a list of unused functions by their hash.
// The corresponding std::string is not needed, but for now we included
// it for easier debugging.
std::map<uint64_t, std::string> collect_unused_functions(ASR::TranslationUnit_t &unit) {
    CollectUnusedFunctionsVisitor v;
    v.visit_TranslationUnit(unit);
    std::map<uint64_t, std::string> fn_unused;
    for (auto &a : v.fn_declarations) {
        uint64_t h = a.first;
        if (v.fn_used.find(h) == v.fn_used.end()) {
            fn_unused[h] = a.second;
        }
    }
    return fn_unused;
}

class ProgramVisitor :
    public ASR::BaseWalkVisitor<ProgramVisitor> {
public:
    bool program_present=false;

    void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
        for (auto &a : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Program_t>(*a.second)) {
                this->visit_symbol(*a.second);
                break;
            }
        }
    }

    void visit_Program(const ASR::Program_t &/*x*/) {
        program_present = true;
    }
};

// Is the main program present in ASR? (true/false)
bool is_program_present(ASR::TranslationUnit_t &unit) {
    ProgramVisitor v;
    v.visit_TranslationUnit(unit);
    return v.program_present;
}

// A submodule can call any procedure of its ancestors, and, by host
// association, of the modules they use, although its own object file only
// declares them. Unless it is compiled in the same translation unit, its
// calls are not seen here, so nothing of those modules is removed.
std::set<const ASR::Module_t*> collect_modules_used_by_submodules(
        const ASR::TranslationUnit_t &unit) {
    std::set<const ASR::Module_t*> kept;
    std::vector<const ASR::Module_t*> pending;
    for (auto &a : unit.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Module_t>(*a.second)) {
            const ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(a.second);
            if (m->m_has_submodules || m->m_parent_module) {
                pending.push_back(m);
            }
        }
    }
    while (!pending.empty()) {
        const ASR::Module_t *m = pending.back();
        pending.pop_back();
        if (!kept.insert(m).second) continue;
        for (size_t i = 0; i < m->n_dependencies; i++) {
            ASR::symbol_t *dep = unit.m_symtab->get_symbol(m->m_dependencies[i]);
            if (dep && ASR::is_a<ASR::Module_t>(*dep)) {
                pending.push_back(ASR::down_cast<ASR::Module_t>(dep));
            }
        }
    }
    return kept;
}

class UnusedFunctionsVisitor : public ASR::BaseWalkVisitor<UnusedFunctionsVisitor>
{
private:
    Allocator &al;
public:
    std::map<uint64_t, std::string> fn_unused;
    std::set<const ASR::Module_t*> kept_modules;
    // Remove only procedures of the modules this translation unit defines a
    // copy of (Module.weak_definition).
    bool only_weak_copies = false;

    UnusedFunctionsVisitor(Allocator &al) : al{al} { }

    void remove_unused_fn(SymbolTable* symtab) {
        std::vector<std::string> to_be_erased;
        for (auto it = symtab->get_scope().begin(); it != symtab->get_scope().end(); ++it) {
            uint64_t h = get_hash((ASR::asr_t*)it->second);
            if ((symtab->parent || (!symtab->parent && startswith(it->first, "_lcompilers_")))
                    && fn_unused.find(h) != fn_unused.end()) {
                to_be_erased.push_back(it->first);
            } else {
                this->visit_symbol(*it->second);
            }
        }

        for (std::string& sym_name: to_be_erased) {
            symtab->erase_symbol(sym_name);
        }
    }

    void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
        if (only_weak_copies) {
            // The helpers the compiler generated for their procedures, such
            // as the implementations of intrinsic functions, go with them.
            std::vector<std::string> to_be_erased;
            for (auto &item : x.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Module_t>(*item.second)
                        && ASR::down_cast<ASR::Module_t>(item.second)->m_weak_definition) {
                    visit_symbol(*item.second);
                } else if (startswith(item.first, "_lcompilers_") && fn_unused.find(
                        get_hash((ASR::asr_t*)item.second)) != fn_unused.end()) {
                    to_be_erased.push_back(item.first);
                }
            }
            for (std::string &name : to_be_erased) x.m_symtab->erase_symbol(name);
            return;
        }
        remove_unused_fn(x.m_symtab);
    }
    void visit_Program(const ASR::Program_t &x) {
        remove_unused_fn(x.m_symtab);
    }
    void visit_Module(const ASR::Module_t &x) {
        if (kept_modules.find(&x) == kept_modules.end()) {
            remove_unused_fn(x.m_symtab);
        }
    }
    void visit_Function(const ASR::Function_t &x) {
        remove_unused_fn(x.m_symtab);
    }
    void visit_GenericProcedure(const ASR::GenericProcedure_t &x) {
        Vec<ASR::symbol_t*> v;
        v.reserve(al, x.n_procs);
        for (size_t i=0; i<x.n_procs; i++) {
            const ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_procs[i]);
            uint64_t h = get_hash((ASR::asr_t*)s);
            if (fn_unused.find(h) != fn_unused.end()) {
                //std::cout << "GP: erase proc #" << i << " / " << x.n_procs << std::endl;
            } else {
                v.push_back(al, x.m_procs[i]);
            }
        }
        if (v.size() < x.n_procs) {
            // FIXME: this is a hack, we need to pass in a non-const `x`,
            // which requires to generate a TransformVisitor.
            ASR::GenericProcedure_t &xx = const_cast<ASR::GenericProcedure_t&>(x);
            xx.m_procs = v.p;
            xx.n_procs = v.n;
        }
    }

};

// Whether `unit` defines a copy of a module (Module.weak_definition).
static bool weak_copy_present(const ASR::TranslationUnit_t &unit) {
    for (auto &item : unit.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Module_t>(*item.second)
                && ASR::down_cast<ASR::Module_t>(item.second)->m_weak_definition) {
            return true;
        }
    }
    return false;
}

void pass_unused_functions(Allocator &al, ASR::TranslationUnit_t &unit,
                           const LCompilers::PassOptions& pass_options) {
    bool always_run = pass_options.always_run;
    bool program_present = is_program_present(unit);
    if (!program_present && !always_run && weak_copy_present(unit)) {
        // A translation unit without a program keeps every procedure of the
        // modules it defines, which other object files may call. A copy of
        // a module that other object files may define as well only needs
        // what this translation unit calls: each object file that calls a
        // procedure of the module has a copy of it, or the program's object
        // file defines the module.
        std::set<const ASR::Module_t*> kept_modules =
            collect_modules_used_by_submodules(unit);
        for (int i=0; i < 4; i++) {
            UnusedFunctionsVisitor v(al);
            v.fn_unused = collect_unused_functions(unit);
            v.kept_modules = kept_modules;
            v.only_weak_copies = true;
            v.visit_TranslationUnit(unit);
        }
        return;
    }
    if (program_present || always_run) {
        std::set<const ASR::Module_t*> kept_modules =
            collect_modules_used_by_submodules(unit);
        for (int i=0; i < 4; i++)
        {
            std::map<uint64_t, std::string> fn_unused;
            fn_unused = collect_unused_functions(unit);
    /*
            std::cout << "Unused functions:" << std::endl;
            for (auto &a : fn_unused) {
                std::cout << a.second << " ";
            }
            std::cout << std::endl;
    */
            UnusedFunctionsVisitor v(al);
            v.fn_unused = fn_unused;
            v.kept_modules = kept_modules;
            v.visit_TranslationUnit(unit);
        }
    }
}


} // namespace LCompilers
