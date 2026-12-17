#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/unused_functions.h>

#include <cstring>
#include <unordered_set>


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
    std::unordered_set<uint64_t> fn_declarations;
    std::unordered_set<uint64_t> fn_used;
    // The procedures that only this translation unit can refer to, and the
    // external symbols naming them: those of intrinsic modules, which every
    // translation unit that uses them compiles itself, and private
    // translation-unit helpers, which have internal linkage.
    std::unordered_set<uint64_t> fn_local;
    bool skip_external_modules = false;

    static bool is_local_procedure(const ASR::Function_t &x) {
        return ASRUtils::is_intrinsic_symbol(&x.base)
            || (ASRUtils::is_tu_scope(x.m_symtab->parent)
                && x.m_access == ASR::accessType::Private);
    }

    void visit_Function(const ASR::Function_t &x) {
        uint64_t h = get_hash((ASR::asr_t*)&x);
        // Submodule procedures implement interfaces declared in their parent
        // module, so calls target the parent module's symbol rather than the
        // submodule's definition directly.
        ASR::symbol_t *owner = ASRUtils::get_asr_owner(&x.base);
        bool is_submodule_proc = owner != nullptr
            && ASR::is_a<ASR::Module_t>(*owner)
            && ASR::down_cast<ASR::Module_t>(owner)->m_parent_module != nullptr;
        if (!is_submodule_proc
         && ASRUtils::get_FunctionType(x)->m_abi != ASR::abiType::BindC
         && ASRUtils::get_FunctionType(x)->m_abi != ASR::abiType::BindPython) {
            fn_declarations.insert(h);
        }
        if (is_local_procedure(x)) {
            fn_local.insert(h);
        }

        for( size_t i = 0; i < x.n_args; i++ ) {
            ASR::Var_t* arg_var = ASR::down_cast<ASR::Var_t>(x.m_args[i]);
            // Consider a function as argument as used
            if( ASR::is_a<ASR::Function_t>(*arg_var->m_v) ) {
                uint64_t h = get_hash((ASR::asr_t*)arg_var->m_v);
                fn_used.insert(h);
            } else if( ASR::is_a<ASR::ExternalSymbol_t>(*arg_var->m_v) ) {
                // A use-associated procedure as a dummy argument, e.g. the
                // procedure actual an interface built for a call is declared
                // with.
                ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(
                    arg_var->m_v);
                fn_used.insert(get_hash((ASR::asr_t*)ext));
                if (ext->m_external != nullptr) {
                    fn_used.insert(get_hash((ASR::asr_t*)ext->m_external));
                }
            } else if( ASR::is_a<ASR::Variable_t>(*arg_var->m_v) ){
                ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(arg_var->m_v);
                if(v->m_type_declaration){
                    ASR::symbol_t* func = v->m_type_declaration;
                    if(ASR::is_a<ASR::ExternalSymbol_t>(*func)){
                        uint64_t h = get_hash((ASR::asr_t*)func);
                        fn_used.insert(h);
                        func = ASR::down_cast<ASR::ExternalSymbol_t>(func)->m_external;
                    }
                    if(ASR::is_a<ASR::Function_t>(*func)){
                        uint64_t h = get_hash((ASR::asr_t*)func);
                        fn_used.insert(h);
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
        fn_declarations.insert(h);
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
                        fn_used.insert(get_hash((ASR::asr_t*)owner));
                    }
                }
            }
        }
        if (x.m_external != nullptr && ASR::is_a<ASR::Function_t>(*x.m_external)) {
            uint64_t h = get_hash((ASR::asr_t*)&x);
            fn_declarations.insert(h);
            if (is_local_procedure(*ASR::down_cast<ASR::Function_t>(x.m_external))) {
                fn_local.insert(h);
            }
            h = get_hash((ASR::asr_t*)x.m_external);
            fn_used.insert(h);
        }
        if (ASR::is_a<ASR::GenericProcedure_t>(*x.m_external)) {
            uint64_t h = get_hash((ASR::asr_t*)&x);
            fn_declarations.insert(h);
            h = get_hash((ASR::asr_t*)x.m_external);
            fn_used.insert(h);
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
                fn_used.insert(h);
                h = get_hash((ASR::asr_t*)x.m_name);
                fn_used.insert(h);
            }
            if (ASR::is_a<ASR::GenericProcedure_t>(*s)) {
                ASR::GenericProcedure_t *g = ASR::down_cast<ASR::GenericProcedure_t>(s);
                std::string name = g->m_name;
                uint64_t h = get_hash((ASR::asr_t*)g);
                fn_used.insert(h);
                h = get_hash((ASR::asr_t*)x.m_name);
                fn_used.insert(h);
            }
        }
        if (x.m_original_name) {
            const ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_original_name);
            if (ASR::is_a<ASR::Function_t>(*s)) {
                ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
                std::string name = f->m_name;
                uint64_t h = get_hash((ASR::asr_t*)f);
                fn_used.insert(h);
                h = get_hash((ASR::asr_t*)x.m_original_name);
                fn_used.insert(h);
            }
            if (ASR::is_a<ASR::GenericProcedure_t>(*s)) {
                ASR::GenericProcedure_t *g = ASR::down_cast<ASR::GenericProcedure_t>(s);
                std::string name = g->m_name;
                uint64_t h = get_hash((ASR::asr_t*)g);
                fn_used.insert(h);
                h = get_hash((ASR::asr_t*)x.m_original_name);
                fn_used.insert(h);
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
                    fn_used.insert(h);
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
            fn_used.insert(h);
            h = get_hash((ASR::asr_t*)x.m_v);
            fn_used.insert(h);
        }
        if (ASR::is_a<ASR::GenericProcedure_t>(*s)) {
            ASR::GenericProcedure_t *g = ASR::down_cast<ASR::GenericProcedure_t>(s);
            std::string name = g->m_name;
            uint64_t h = get_hash((ASR::asr_t*)g);
            fn_used.insert(h);
            h = get_hash((ASR::asr_t*)x.m_v);
            fn_used.insert(h);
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
            fn_used.insert(get_hash((ASR::asr_t*)to));
            to = ASR::down_cast<ASR::ExternalSymbol_t>(to)->m_external;
        }
        if (to != nullptr && ASR::is_a<ASR::Function_t>(*to)) {
            fn_used.insert(get_hash((ASR::asr_t*)to));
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
            fn_used.insert(get_hash((ASR::asr_t*)decl));
            decl = ASR::down_cast<ASR::ExternalSymbol_t>(decl)->m_external;
        }
        if (decl != nullptr && ASR::is_a<ASR::Function_t>(*decl)) {
            fn_used.insert(get_hash((ASR::asr_t*)decl));
        }
    }

    // Marks a procedure and the external symbol naming it as used.
    void mark_procedure_used(ASR::symbol_t *sym) {
        if (sym == nullptr) return;
        if (ASR::is_a<ASR::ExternalSymbol_t>(*sym)) {
            fn_used.insert(get_hash((ASR::asr_t*)sym));
            sym = ASR::down_cast<ASR::ExternalSymbol_t>(sym)->m_external;
        }
        if (sym != nullptr && ASR::is_a<ASR::Function_t>(*sym)) {
            fn_used.insert(get_hash((ASR::asr_t*)sym));
        }
    }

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
        if (skip_external_modules
                && ASRUtils::is_module_defined_separately(x, true)
                && !ASRUtils::is_header_only_runtime_module(x)) {
            // Do not record external module procedures as removable
            // declarations, but keep any referenced symbols (dependencies,
            // interface expressions, and unstripped bodies) live so we never
            // erase a TU-local helper or external symbol still referenced by
            // this module.
            mark_global_init_used(x.m_global_init, x.m_symtab);
            for (auto &a : x.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::ExternalSymbol_t>(*a.second)) {
                    ASR::ExternalSymbol_t *ext = ASR::down_cast<ASR::ExternalSymbol_t>(a.second);
                    if (ext->m_external) {
                        fn_used.insert(get_hash((ASR::asr_t*)ext->m_external));
                    }
                } else if (ASR::is_a<ASR::Function_t>(*a.second)) {
                    const ASR::Function_t &fn = *ASR::down_cast<ASR::Function_t>(a.second);
                    for (size_t i = 0; i < fn.n_dependencies; i++) {
                        mark_procedure_used(x.m_symtab->resolve_symbol(fn.m_dependencies[i]));
                    }
                    for (auto &b : fn.m_symtab->get_scope()) {
                        if (ASR::is_a<ASR::Variable_t>(*b.second)) {
                            this->visit_Variable(*ASR::down_cast<ASR::Variable_t>(b.second));
                        } else if (ASR::is_a<ASR::ExternalSymbol_t>(*b.second)) {
                            ASR::ExternalSymbol_t *ext = ASR::down_cast<ASR::ExternalSymbol_t>(b.second);
                            if (ext->m_external) {
                                fn_used.insert(get_hash((ASR::asr_t*)ext->m_external));
                            }
                        }
                    }
                    visit_ttype(*fn.m_function_signature);
                    for (size_t i = 0; i < fn.n_body; i++) {
                        this->visit_stmt(*fn.m_body[i]);
                    }
                }
            }
            return;
        }
        mark_global_init_used(x.m_global_init, x.m_symtab);
        ASR::BaseWalkVisitor<CollectUnusedFunctionsVisitor>::visit_Module(x);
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
                    fn_used.insert(h);
                    h = get_hash((ASR::asr_t*)sym);
                    fn_used.insert(h);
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
            fn_used.insert(h);
            h = get_hash((ASR::asr_t*)x.m_proc);
            fn_used.insert(h);
        }
        if (ASR::is_a<ASR::GenericProcedure_t>(*s)) {
            ASR::GenericProcedure_t *g = ASR::down_cast<ASR::GenericProcedure_t>(s);
            std::string name = g->m_name;
            uint64_t h = get_hash((ASR::asr_t*)g);
            fn_used.insert(h);
            h = get_hash((ASR::asr_t*)x.m_proc);
            fn_used.insert(h);
        }
    }

};

// Returns a list of unused functions by their hash.
// The corresponding std::string is not needed, but for now we included
// it for easier debugging.
// With `local_only`, only the procedures that no other translation unit can
// refer to are returned: those of intrinsic modules and private
// translation-unit helpers.
std::unordered_set<uint64_t> collect_unused_functions(ASR::TranslationUnit_t &unit,
        bool local_only=false, bool skip_external_modules=false) {
    CollectUnusedFunctionsVisitor v;
    v.skip_external_modules = skip_external_modules;
    v.visit_TranslationUnit(unit);
    std::unordered_set<uint64_t> fn_unused;
    for (uint64_t h : v.fn_declarations) {
        if (v.fn_used.find(h) == v.fn_used.end()
                && (!local_only || v.fn_local.find(h) != v.fn_local.end())) {
            fn_unused.insert(h);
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

class UnusedFunctionsVisitor : public ASR::BaseWalkVisitor<UnusedFunctionsVisitor>
{
private:
    Allocator &al;
public:
    std::unordered_set<uint64_t> fn_unused;
    size_t n_erased = 0;
    bool skip_external_modules = false;

    UnusedFunctionsVisitor(Allocator &al) : al{al} { }

    void remove_unused_fn(SymbolTable* symtab) {
        std::vector<std::string> to_be_erased;
        bool tu_scope = ASRUtils::is_tu_scope(symtab);
        for (auto it = symtab->get_scope().begin(); it != symtab->get_scope().end(); ++it) {
            uint64_t h = get_hash((ASR::asr_t*)it->second);
            bool can_erase_in_tu = ASR::is_a<ASR::Function_t>(*it->second)
                && ASR::down_cast<ASR::Function_t>(it->second)->m_access
                    == ASR::accessType::Private;
            if ((!tu_scope || can_erase_in_tu)
                    && fn_unused.find(h) != fn_unused.end()) {
                to_be_erased.push_back(it->first);
            } else {
                this->visit_symbol(*it->second);
            }
        }

        for (std::string& sym_name: to_be_erased) {
            symtab->erase_symbol(sym_name);
        }
        n_erased += to_be_erased.size();
    }

    void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
        remove_unused_fn(x.m_symtab);
    }
    void visit_Program(const ASR::Program_t &x) {
        remove_unused_fn(x.m_symtab);
    }
    void visit_Module(const ASR::Module_t &x) {
        if (skip_external_modules
                && ASRUtils::is_module_defined_separately(x, true)
                && !ASRUtils::is_header_only_runtime_module(x)) {
            return;
        }
        remove_unused_fn(x.m_symtab);
    }
    void visit_Function(const ASR::Function_t &x) {
        remove_unused_fn(x.m_symtab);
    }
    void visit_Block(const ASR::Block_t &x) {
        remove_unused_fn(x.m_symtab);
    }
    void visit_AssociateBlock(const ASR::AssociateBlock_t &x) {
        remove_unused_fn(x.m_symtab);
    }
    void visit_BlockData(const ASR::BlockData_t &x) {
        remove_unused_fn(x.m_symtab);
    }
    void visit_GenericProcedure(const ASR::GenericProcedure_t &x) {
        Vec<ASR::symbol_t*> v;
        v.reserve(al, x.n_procs);
        for (size_t i=0; i<x.n_procs; i++) {
            const ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_procs[i]);
            uint64_t h = get_hash((ASR::asr_t*)s);
            if (fn_unused.find(h) != fn_unused.end()
                    || fn_unused.find(get_hash((ASR::asr_t*)x.m_procs[i])) != fn_unused.end()) {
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

void pass_unused_functions(Allocator &al, ASR::TranslationUnit_t &unit,
                           const LCompilers::PassOptions& pass_options) {
    bool always_run = pass_options.always_run;
    bool whole_program = is_program_present(unit) || always_run;
    // Under separate compilation, a translation unit without a program can
    // define procedures that other translation units call, so only the
    // unused procedures that no other unit can call are removed. Every unit
    // that calls a procedure of an intrinsic module defines its own copy.
    if (whole_program || pass_options.separate_compilation) {
        // Each round removes what nothing refers to any more, so a chain of
        // unused calls takes a round per call. Without a program, the rounds
        // continue until nothing is removed: every unused procedure of an
        // intrinsic module left would be compiled into the object file.
        bool skip_ext = !whole_program && pass_options.separate_compilation;
        for (int i=0; !whole_program || i < 4; i++)
        {
            std::unordered_set<uint64_t> fn_unused =
                collect_unused_functions(unit, !whole_program, skip_ext);
            if (fn_unused.empty()) {
                break;
            }
            UnusedFunctionsVisitor v(al);
            v.fn_unused = std::move(fn_unused);
            v.skip_external_modules = skip_ext;
            v.visit_TranslationUnit(unit);
            if (!whole_program && v.n_erased == 0) {
                break;
            }
        }
    }
}


} // namespace LCompilers
