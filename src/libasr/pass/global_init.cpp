#include <libasr/asr.h>
#include <libasr/asr_builder.h>
#include <libasr/asr_utils.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/pass/global_init.h>
#include <libasr/pass/intrinsic_subroutine_registry.h>
#include <libasr/pass/pass_utils.h>

#include <map>
#include <set>
#include <string>
#include <utility>
#include <vector>

namespace LCompilers {

namespace ASRUtils {

namespace {

    const std::string global_init_prefix = "__lfortran_global_init_";
    const std::string global_init_guard_name = "__lfortran_global_init_done";

    // The scope the initializer of `owner` lives in, and the name it gets.
    // A module keeps its initializer among its own symbols so that separate
    // compilation exports it with the module, a program keeps its own, and an
    // initializer that belongs to no program unit lives in the global scope.
    SymbolTable* owner_symtab(ASR::TranslationUnit_t &unit, ASR::asr_t *owner) {
        if (owner == (ASR::asr_t*)&unit) {
            return unit.m_symtab;
        }
        ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>(owner);
        return ASRUtils::symbol_symtab(sym);
    }

    // A module and a program are named once in a whole program, so naming
    // their initializers after them is enough to keep them apart at link
    // time. The translation unit is not: an initializer owned by one needs a
    // name no other object file can produce, which is why the coarray pass
    // builds its own out of the names of the coarrays it allocates instead of
    // asking for one here.
    std::string owner_name([[maybe_unused]] ASR::TranslationUnit_t &unit,
            ASR::asr_t *owner) {
        LCOMPILERS_ASSERT(owner != (ASR::asr_t*)&unit);
        return ASRUtils::symbol_name(ASR::down_cast<ASR::symbol_t>(owner));
    }

    char** owner_global_init(ASR::TranslationUnit_t &unit, ASR::asr_t *owner) {
        if (owner == (ASR::asr_t*)&unit) {
            return &unit.m_global_init;
        }
        ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>(owner);
        switch (sym->type) {
            case ASR::symbolType::Module:
                return &ASR::down_cast<ASR::Module_t>(sym)->m_global_init;
            case ASR::symbolType::Program:
                return &ASR::down_cast<ASR::Program_t>(sym)->m_global_init;
            default:
                throw LCompilersException(
                    "Only a module, a program or the translation unit can own "
                    "a global initializer");
        }
    }

    // A saved logical of `scope`, false until the initialization it guards
    // has run. It is created together with what it guards, so it can never
    // clash with a user symbol of that scope.
    ASR::expr_t* make_run_once_guard(Allocator &al, SymbolTable *scope,
            const Location &loc, const std::string &name) {
        ASRUtils::ASRBuilder b(al, loc);
        ASR::ttype_t *logical_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
        ASR::symbol_t *guard_sym = ASR::down_cast<ASR::symbol_t>(
            ASRUtils::make_Variable_t_util(al, loc, scope, s2c(al, name),
                nullptr, 0, ASR::intentType::Local, b.bool_t(false, logical_type),
                b.bool_t(false, logical_type), ASR::storage_typeType::Save,
                logical_type, nullptr, ASR::abiType::Source, ASR::accessType::Private,
                ASR::presenceType::Required, false));
        scope->add_symbol(name, guard_sym);
        return ASRUtils::EXPR(ASR::make_Var_t(al, loc, guard_sym));
    }

    // Mark the guard as taken, so whatever follows it inside the guarded
    // block runs exactly once.
    ASR::stmt_t* mark_run_stmt(Allocator &al, ASR::expr_t *guard,
            const Location &loc) {
        ASRUtils::ASRBuilder b(al, loc);
        return ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, loc, guard,
            b.bool_t(true, ASRUtils::expr_type(guard)), nullptr, false, false));
    }

    // The run-once guard of the initializer `fn`, or nullptr if it has none.
    ASR::symbol_t* run_once_guard_of(ASR::Function_t *fn) {
        if (fn->n_body != 1 || !ASR::is_a<ASR::If_t>(*fn->m_body[0])) return nullptr;
        ASR::expr_t *test = ASR::down_cast<ASR::If_t>(fn->m_body[0])->m_test;
        if (!ASR::is_a<ASR::LogicalNot_t>(*test)) return nullptr;
        ASR::expr_t *arg = ASR::down_cast<ASR::LogicalNot_t>(test)->m_arg;
        if (!ASR::is_a<ASR::Var_t>(*arg)) return nullptr;
        ASR::symbol_t *guard = ASR::down_cast<ASR::Var_t>(arg)->m_v;
        return startswith(ASRUtils::symbol_name(guard), global_init_guard_name)
            ? guard : nullptr;
    }

    // The guard `if` is the only statement of the body, so it is where every
    // later statement is added.
    ASR::If_t* guard_of(ASR::Function_t *fn) {
        LCOMPILERS_ASSERT(fn->n_body == 1 && ASR::is_a<ASR::If_t>(*fn->m_body[0]));
        return ASR::down_cast<ASR::If_t>(fn->m_body[0]);
    }

    // An initializer in `scope` that holds only its run-once guard `guard_name`.
    ASR::Function_t* make_init_function(Allocator &al, const Location &loc,
            SymbolTable *scope, const std::string &name,
            const std::string &guard_name, bool in_module,
            bool defined_elsewhere) {
        ASRUtils::ASRBuilder b(al, loc);
        std::string fn_name = scope->get_unique_name(name, false);
        SymbolTable *fn_symtab = al.make_new<SymbolTable>(scope);

        Vec<ASR::stmt_t*> body; body.reserve(al, 1);
        if (!defined_elsewhere) {
            // The guard of a module is one of its variables. Two libraries can
            // contain the same module, and the system can then use one copy of
            // its variables for both. The guard has to belong to the same copy
            // as the variables whose initialization it records. Any other guard
            // is a saved local of the initializer.
            ASR::expr_t *guard = make_run_once_guard(al,
                in_module ? scope : fn_symtab, loc,
                in_module ? scope->get_unique_name(guard_name, false)
                    : guard_name);
            body.push_back(al, b.If(b.Not(guard),
                {mark_run_stmt(al, guard, loc)}, {}));
        }

        // A module procedure, when a module owns it: that is what gives the
        // declaration of one defined in another object file the same link name
        // as the definition there.
        ASR::asr_t *fn = ASRUtils::make_Function_t_util(al, loc, fn_symtab,
            s2c(al, fn_name), nullptr, 0, nullptr, 0,
            body.p, body.n, nullptr,
            defined_elsewhere ? ASR::abiType::ExternalUndefined : ASR::abiType::Source,
            ASR::accessType::Public,
            defined_elsewhere ? ASR::deftypeType::Interface
                              : ASR::deftypeType::Implementation, nullptr,
            false, false, in_module, false, false, nullptr, 0,
            false, false, false, nullptr);
        scope->add_symbol(fn_name, ASR::down_cast<ASR::symbol_t>(fn));
        return ASR::down_cast<ASR::Function_t>(ASR::down_cast<ASR::symbol_t>(fn));
    }

} // anonymous namespace

ASR::Function_t* get_or_create_global_init(Allocator &al,
        ASR::TranslationUnit_t &unit, ASR::asr_t *owner,
        bool defined_elsewhere) {
    SymbolTable *scope = owner_symtab(unit, owner);
    char **global_init = owner_global_init(unit, owner);
    if (*global_init != nullptr) {
        ASR::symbol_t *sym = scope->get_symbol(*global_init);
        LCOMPILERS_ASSERT(sym && ASR::is_a<ASR::Function_t>(*sym));
        return ASR::down_cast<ASR::Function_t>(sym);
    }

    bool in_module = owner != (ASR::asr_t*)&unit
        && ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(owner));
    std::string name = owner_name(unit, owner);
    ASR::Function_t *fn = make_init_function(al, unit.base.base.loc, scope,
        global_init_prefix + name,
        global_init_guard_name + (in_module ? "_" + name : ""), in_module,
        defined_elsewhere);
    *global_init = fn->m_name;
    return fn;
}

ASR::Function_t* create_procedure_coarrays_init(Allocator &al,
        ASR::TranslationUnit_t &unit, ASR::Module_t *m) {
    std::string name = m->m_name;
    return make_init_function(al, unit.base.base.loc, m->m_symtab,
        "__lfortran_coarray_init_" + name,
        "__lfortran_coarray_init_done_" + name, true, false);
}

ASR::stmt_t* register_init_stmt(Allocator &al, const Location &loc,
        ASR::symbol_t *init) {
    Vec<ASR::expr_t*> args;
    args.reserve(al, 1);
    args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, init)));
    return ASRUtils::STMT(ASR::make_IntrinsicImpureSubroutine_t(al, loc,
        static_cast<int64_t>(
            IntrinsicImpureSubroutines::RegisterStartupInitializer),
        args.p, args.n, 0));
}

bool initializes_modules_at_startup(const ASR::TranslationUnit_t &unit,
        const PassOptions &options) {
    if (options.separate_compilation) return true;
    if (!options.startup_initializers) return false;
    for (auto &item : unit.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Program_t>(*item.second)) return false;
    }
    return true;
}

void global_init_append_stmt(Allocator &al, ASR::Function_t *fn,
        ASR::stmt_t *stmt) {
    ASR::If_t *guard = guard_of(fn);
    Vec<ASR::stmt_t*> body;
    body.from_pointer_n_copy(al, guard->m_body, guard->n_body);
    body.push_back(al, stmt);
    guard->m_body = body.p;
    guard->n_body = body.size();
}

void global_init_prepend_stmts(Allocator &al, ASR::Function_t *fn,
        const std::vector<ASR::stmt_t*> &stmts) {
    if (stmts.empty()) return;
    ASR::If_t *guard = guard_of(fn);
    Vec<ASR::stmt_t*> body;
    body.reserve(al, guard->n_body + stmts.size());
    // The statement marking the initializer as run stays first, so a cycle in
    // the dependency calls added after it terminates.
    LCOMPILERS_ASSERT(guard->n_body >= 1);
    body.push_back(al, guard->m_body[0]);
    for (ASR::stmt_t *s : stmts) body.push_back(al, s);
    for (size_t i = 1; i < guard->n_body; i++) body.push_back(al, guard->m_body[i]);
    guard->m_body = body.p;
    guard->n_body = body.size();
}

} // namespace ASRUtils

namespace {

// The initializer `sym` names, or nullptr if it needs none.
ASR::Function_t* global_init_of(ASR::symbol_t *sym) {
    char *name = nullptr;
    SymbolTable *scope = nullptr;
    if (ASR::is_a<ASR::Module_t>(*sym)) {
        ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(sym);
        name = m->m_global_init;
        scope = m->m_symtab;
    } else if (ASR::is_a<ASR::Program_t>(*sym)) {
        ASR::Program_t *p = ASR::down_cast<ASR::Program_t>(sym);
        name = p->m_global_init;
        scope = p->m_symtab;
    }
    if (name == nullptr) return nullptr;
    ASR::symbol_t *fn = scope->get_symbol(name);
    if (fn == nullptr || !ASR::is_a<ASR::Function_t>(*fn)) return nullptr;
    return ASR::down_cast<ASR::Function_t>(fn);
}

// Writes the components of a structure constructor, and of the constructors
// nested in it, straight into `result_var`, appending the statements to
// `stmts`.
class StructInitializer: public ASR::BaseExprReplacer<StructInitializer> {

    public:

    Allocator &al;
    SymbolTable *current_scope;
    ASR::expr_t *result_var;
    Vec<ASR::stmt_t*> &stmts;

    StructInitializer(Allocator &al_, SymbolTable *current_scope_,
            ASR::expr_t *result_var_, Vec<ASR::stmt_t*> &stmts_):
        al(al_), current_scope(current_scope_), result_var(result_var_),
        stmts(stmts_) {}

    void replace_StructConstructor(ASR::StructConstructor_t *x) {
        bool remove_original_statement = false;
        PassUtils::ReplacerUtils::replace_StructConstructor(x, this, true,
            remove_original_statement, &stmts);
    }
};

class GlobalInitVisitor {

    private:

        Allocator &al;
        ASR::TranslationUnit_t &unit;
        // Each module is compiled into an object file of its own, so a module
        // read back from a `.mod` file is initialized by that object file and
        // not here.
        bool separate_compilation;

    public:

        GlobalInitVisitor(Allocator &al_, ASR::TranslationUnit_t &unit_,
                bool separate_compilation_):
            al(al_), unit(unit_), separate_compilation(separate_compilation_) {}

        // A declaration initializer that no target can lay out as static data
        // and that therefore has to be assigned by executable statements.
        // Everything a backend can still emit as a constant — an integer
        // array constant, a character array constant — is deliberately left
        // alone, so this only grows as cases are found that need it.
        // `local` is set for a variable of a procedure or a block.
        bool needs_runtime_init(const ASR::Variable_t &v, bool local) {
            if (v.m_symbolic_value == nullptr) return false;
            if (v.m_storage == ASR::storage_typeType::Parameter) return false;
            // The initial value of a variable in a common block is the
            // initial value of the block's static storage, and the
            // symbolic_value of a HostAssociated variable designates the
            // host variable it stands for.
            if (!ASRUtils::has_own_storage(v)) return false;
            ASR::expr_t *init = v.m_symbolic_value;
            // A pointer association whose target has a link-time address is
            // laid out by the backend as the variable's own initializer, so
            // it needs no statement here. Everything else about an
            // association -- an array pointer's descriptor above all -- is
            // built from the target rather than being its address, and stays
            // a statement.
            if (is_pointer_initializer(v)) {
                return !ASRUtils::is_static_pointer_association(v);
            }
            if (ASR::is_a<ASR::Cast_t>(*init)) {
                init = ASR::down_cast<ASR::Cast_t>(init)->m_arg;
            }
            // An array constructor that has not folded to an array constant,
            // such as one of complex(10) elements, which an array constant
            // cannot hold, is built by executable code, and so is a reshape
            // of one, however deeply nested. A procedure builds it in its own
            // body; a module variable has no body to build it in.
            ASR::expr_t *constructor = init;
            while (ASR::is_a<ASR::ArrayReshape_t>(*constructor)) {
                constructor = ASR::down_cast<ASR::ArrayReshape_t>(
                    constructor)->m_array;
            }
            if (!local && ASR::is_a<ASR::ArrayConstructor_t>(*constructor) &&
                    ASRUtils::expr_value(constructor) == nullptr &&
                    ASRUtils::expr_value(v.m_symbolic_value) == nullptr &&
                    (v.m_value == nullptr ||
                        ASRUtils::expr_value(v.m_value) == nullptr) &&
                    v.m_parent_symtab->asr_owner &&
                    ASR::is_a<ASR::symbol_t>(*v.m_parent_symtab->asr_owner) &&
                    ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(
                        v.m_parent_symtab->asr_owner))) {
                return true;
            }
            // A saved structure local whose initializer is not a constant
            // the backend can lay out, such as `t(f)` with a procedure
            // target, is assigned once, the first time control reaches it.
            if (local && v.m_storage == ASR::storage_typeType::Save &&
                    ASR::is_a<ASR::StructType_t>(*v.m_type)) {
                ASR::expr_t *value = v.m_value ? v.m_value
                    : ASRUtils::expr_value(init);
                return !ASR::is_a<ASR::StructConstant_t>(*init) &&
                    !(value && ASR::is_a<ASR::StructConstant_t>(*value));
            }
            if (!ASR::is_a<ASR::ArrayBroadcast_t>(*init)) return false;
            ASR::ttype_t *type = ASRUtils::expr_type(init);
            if (!ASRUtils::is_array(type)) return false;
            if (!ASR::is_a<ASR::StructType_t>(
                    *ASRUtils::type_get_past_array(type))) {
                // BIND(C) globals must be laid out statically so C callers
                // observe their initial values without a Fortran main running
                // global initializers. So must threadprivate variables: every
                // thread has its own copy, and the initializer runs only in
                // the initial thread.
                if (v.m_abi == ASR::abiType::BindC || v.m_storage
                        == ASR::storage_typeType::Threadprivate) return false;
                // An intrinsic-type ArrayBroadcast without a folded constant
                // value (a large scalar-broadcast declaration initializer) is
                // assigned at run time instead of materialized into static
                // data.
                return ASR::down_cast<ASR::ArrayBroadcast_t>(init)->m_value == nullptr;
            }
            // An element a backend can describe with static data is left on
            // the declaration for it to lay out. That is what lets a
            // specification expression of a later variable read the value:
            // bounds are evaluated while the variable is laid out, before any
            // statement of the body runs. Only an element that needs
            // executable code of its own — a string, array or class member —
            // becomes a statement here.
            return ASRUtils::needs_struct_array_member_init(
                v.m_type_declaration, v.m_type);
        }

        // The variables of `scope` that need executable initialization, in
        // declaration order so that an initializer reading another variable
        // of the same scope sees it already set.
        std::vector<ASR::Variable_t*> runtime_init_vars(SymbolTable *scope,
                bool local=false) {
            std::vector<ASR::Variable_t*> vars;
            for (auto &name : ASRUtils::determine_variable_declaration_order(scope)) {
                ASR::symbol_t *sym = scope->get_symbol(name);
                if (sym == nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) continue;
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
                if (needs_runtime_init(*v, local)) vars.push_back(v);
            }
            return vars;
        }

        // `p => tgt` in a declaration: an association rather than a value,
        // which is why no target can lay it out as static data. `=> null()`
        // is a value and is deliberately not one of these.
        static bool is_pointer_initializer(const ASR::Variable_t &v) {
            return ASRUtils::is_pointer(v.m_type)
                && ASRUtils::is_pointer_association_initializer(
                    v.m_symbolic_value);
        }

        // Take the declaration initializer off `v` and append the statements
        // that replace it to `stmts`.
        void take_initializer(ASR::Variable_t *v, Vec<ASR::stmt_t*> &stmts) {
            const Location &loc = v->base.base.loc;
            ASR::expr_t *target = ASRUtils::EXPR(ASR::make_Var_t(
                al, loc, &v->base));
            if (is_pointer_initializer(*v)) {
                stmts.push_back(al, ASRUtils::STMT(ASRUtils::make_Associate_t_util(
                    al, loc, target, v->m_symbolic_value)));
            } else if (ASR::is_a<ASR::StructConstructor_t>(*v->m_symbolic_value)) {
                // Initialization is not intrinsic assignment (F2018
                // 7.5.6.3), so the variable must not be finalized. Define
                // its components in place, recursing into nested
                // constructors, as the init_expr pass does for a local that
                // is not saved, instead of assigning the whole variable.
                StructInitializer replacer(al, v->m_parent_symtab, target, stmts);
                ASR::expr_t *init = v->m_symbolic_value;
                replacer.current_expr = &init;
                replacer.replace_expr(init);
            } else {
                stmts.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                    al, loc, target, v->m_symbolic_value, nullptr, false, false)));
            }
            v->m_symbolic_value = nullptr;
            v->m_value = nullptr;
        }

        // Whether `m` has a target with components whose storage the backend
        // sets up at startup. A pointer of another module can have the address
        // of such a component as its initial value, so it needs `m` to be
        // initialized first.
        bool has_target_set_up_at_startup(const ASR::Module_t &m) {
            for (auto &item : m.m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
                if (!v->m_target_attr || ASRUtils::is_pointer(v->m_type)
                        || ASRUtils::is_allocatable(v->m_type)
                        || !ASR::is_a<ASR::StructType_t>(
                            *ASRUtils::type_get_past_array(v->m_type))) {
                    continue;
                }
                ASR::symbol_t *type = ASRUtils::symbol_get_past_external(
                    v->m_type_declaration);
                std::set<ASR::Struct_t*> visited;
                if (type != nullptr && ASR::is_a<ASR::Struct_t>(*type)
                        && ASRUtils::struct_needs_member_init(
                            ASR::down_cast<ASR::Struct_t>(type), visited)) {
                    return true;
                }
            }
            return false;
        }

        // A module compiled into an object file of its own initializes itself
        // there. Give it the same initializer name this pass would have given
        // it in that object file, as a declaration, so a call from here
        // resolves to the one definition at link time.
        void name_external_global_init(ASR::Module_t *m) {
            std::vector<ASR::Variable_t*> vars = runtime_init_vars(m->m_symtab);
            if (vars.empty() && !has_target_set_up_at_startup(*m)) return;
            ASRUtils::get_or_create_global_init(al, unit, (ASR::asr_t*)&m->base,
                true);
            // Drop the initializers here as well. This translation unit only
            // declares these variables; the object file that defines them is
            // the one that initializes them, through the initializer just
            // named. Leaving them on would tell this unit that the variables
            // are initialized where they are declared, which is what decides
            // whether a backend sets an element's members up at start up: it
            // would then leave that to an initializer that is not in this
            // unit and is not emitted by the unit that is.
            for (ASR::Variable_t *v : vars) {
                v->m_symbolic_value = nullptr;
                v->m_value = nullptr;
            }
        }

        // Move every declaration initializer of `owner`'s scope that needs
        // executable code into `owner`'s initializer.
        void lower_scope(ASR::asr_t *owner, SymbolTable *scope) {
            ASR::Function_t *fn = nullptr;
            for (ASR::Variable_t *v : runtime_init_vars(scope)) {
                if (fn == nullptr) {
                    fn = ASRUtils::get_or_create_global_init(al, unit, owner);
                }
                Vec<ASR::stmt_t*> stmts;
                stmts.reserve(al, 1);
                take_initializer(v, stmts);
                for (ASR::stmt_t *stmt : stmts) {
                    ASRUtils::global_init_append_stmt(al, fn, stmt);
                }
            }
        }

        // A procedure or a block initializes its own variables at the top of
        // its own body instead of through an initializer procedure: nothing
        // outside it can observe them, so there is nobody to call one. The
        // variables are saved — Fortran gives every initialized local the
        // save attribute — so the block runs once, the first time control
        // reaches it.
        template <typename T>
        void lower_local_scope(T *owner) {
            std::vector<ASR::Variable_t*> vars = runtime_init_vars(owner->m_symtab, true);
            if (vars.empty()) return;
            const Location &loc = owner->base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);
            ASR::expr_t *guard = ASRUtils::make_run_once_guard(al, owner->m_symtab,
                loc, owner->m_symtab->get_unique_name(
                    ASRUtils::global_init_guard_name, false));
            std::vector<ASR::stmt_t*> guarded;
            guarded.push_back(ASRUtils::mark_run_stmt(al, guard, loc));
            Vec<ASR::stmt_t*> stmts;
            stmts.reserve(al, vars.size());
            for (ASR::Variable_t *v : vars) take_initializer(v, stmts);
            for (ASR::stmt_t *stmt : stmts) guarded.push_back(stmt);
            Vec<ASR::stmt_t*> body;
            body.reserve(al, owner->n_body + 1);
            size_t i = 0;
            for (; i < owner->n_body; i++) {
                if (ASR::is_a<ASR::CPtrToPointer_t>(*owner->m_body[i])) {
                    body.push_back(al, owner->m_body[i]);
                } else {
                    break;
                }
            }
            body.push_back(al, b.If(b.Not(guard), guarded, {}));
            for (; i < owner->n_body; i++) {
                body.push_back(al, owner->m_body[i]);
            }
            owner->m_body = body.p;
            owner->n_body = body.size();
        }

        // Every procedure and block of `scope`, however deeply nested.
        void lower_local_scopes(SymbolTable *scope) {
            std::vector<ASR::symbol_t*> syms;
            for (auto &item : scope->get_scope()) syms.push_back(item.second);
            for (ASR::symbol_t *sym : syms) {
                if (ASR::is_a<ASR::Function_t>(*sym)) {
                    ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(sym);
                    if (ASRUtils::get_FunctionType(f)->m_deftype
                            != ASR::deftypeType::Implementation) continue;
                    lower_local_scope(f);
                    lower_local_scopes(f->m_symtab);
                } else if (ASR::is_a<ASR::Block_t>(*sym)) {
                    ASR::Block_t *bl = ASR::down_cast<ASR::Block_t>(sym);
                    lower_local_scope(bl);
                    lower_local_scopes(bl->m_symtab);
                } else if (ASR::is_a<ASR::AssociateBlock_t>(*sym)) {
                    ASR::AssociateBlock_t *ab =
                        ASR::down_cast<ASR::AssociateBlock_t>(sym);
                    lower_local_scope(ab);
                    lower_local_scopes(ab->m_symtab);
                }
            }
        }

        void visit_TranslationUnit() {
            // Dependency order, computed from ASR and therefore the same on
            // every image and in every link order.
            std::vector<std::string> module_order =
                ASRUtils::determine_module_dependencies(unit);

            std::vector<ASR::symbol_t*> programs;
            for (auto &item : unit.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Program_t>(*item.second)) {
                    programs.push_back(item.second);
                }
            }

            for (auto &name : module_order) {
                ASR::symbol_t *sym = unit.m_symtab->get_symbol(name);
                if (sym == nullptr || !ASR::is_a<ASR::Module_t>(*sym)) continue;
                ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(sym);
                if (ASRUtils::is_module_defined_separately(*m, separate_compilation)) {
                    // The module's own object file initializes it. Name the
                    // initializer so it can be called from here, but leave
                    // the one definition where it is.
                    name_external_global_init(m);
                    continue;
                }
                // Otherwise the module's variables are emitted into every
                // translation unit that uses it, so the initializer has to be
                // defined in each of them as well.
                lower_scope((ASR::asr_t*)sym, m->m_symtab);
                if ((separate_compilation || programs.empty())
                        && has_target_set_up_at_startup(*m)) {
                    // Other object files and the users of a library call it,
                    // even if it has no statements: the backend sets the
                    // components up in it.
                    ASRUtils::get_or_create_global_init(al, unit,
                        (ASR::asr_t*)sym);
                }
            }

            for (ASR::symbol_t *sym : programs) {
                lower_scope((ASR::asr_t*)sym, ASR::down_cast<ASR::Program_t>(
                    sym)->m_symtab);
            }

            // Procedures and blocks come last: the initializers created above
            // own nothing that needs initializing, so walking into them now
            // costs nothing and the walk sees a settled symbol table.
            lower_local_scopes(unit.m_symtab);
            for (auto &item : unit.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Module_t>(*item.second)) {
                    lower_local_scopes(ASR::down_cast<ASR::Module_t>(
                        item.second)->m_symtab);
                } else if (ASR::is_a<ASR::Program_t>(*item.second)) {
                    lower_local_scopes(ASR::down_cast<ASR::Program_t>(
                        item.second)->m_symtab);
                }
            }
        }

};


// Connecting the initializers is a pass of its own, run after everything that
// can create one. The `coarray` pass creates initializers too, and an
// initializer nothing calls would never run.
class GlobalInitWireVisitor {

    private:

        Allocator &al;
        ASR::TranslationUnit_t &unit;
        bool separate_compilation;
        bool startup_initializers;
        bool initializes_at_startup;
        // One import per (scope, initializer): a scope that calls the same
        // initializer twice must not gain two external symbols for it.
        std::map<std::pair<SymbolTable*, ASR::Function_t*>, ASR::symbol_t*> imports;

    public:

        GlobalInitWireVisitor(Allocator &al_, ASR::TranslationUnit_t &unit_,
                const PassOptions &options):
            al(al_), unit(unit_),
            separate_compilation(options.separate_compilation),
            startup_initializers(options.startup_initializers),
            initializes_at_startup(ASRUtils::initializes_modules_at_startup(
                unit_, options)) {}

        // The symbol that names `callee` in `scope`, importing it if it belongs
        // to another module.
        ASR::symbol_t* symbol_of(SymbolTable *scope, ASR::Function_t *callee,
                                 const Location &loc) {
            ASR::symbol_t *sym = &callee->base;
            SymbolTable *decl_scope = callee->m_symtab->parent;
            if (decl_scope != scope && decl_scope->asr_owner &&
                    ASR::is_a<ASR::symbol_t>(*decl_scope->asr_owner) &&
                    ASR::is_a<ASR::Module_t>(
                        *ASR::down_cast<ASR::symbol_t>(decl_scope->asr_owner))) {
                std::string mod_name = ASRUtils::symbol_name(
                    ASR::down_cast<ASR::symbol_t>(decl_scope->asr_owner));
                std::string sym_name = ASRUtils::symbol_name(sym);
                auto imported = imports.find({scope, callee});
                if (imported != imports.end()) {
                    sym = imported->second;
                } else {
                    std::string local = scope->get_unique_name(sym_name, false);
                    sym = ASR::down_cast<ASR::symbol_t>(
                        ASR::make_ExternalSymbol_t(al, loc, scope, s2c(al, local),
                            &callee->base, s2c(al, mod_name), nullptr, 0,
                            s2c(al, sym_name), ASR::accessType::Private));
                    scope->add_symbol(local, sym);
                    imports[{scope, callee}] = sym;
                }
            }
            return sym;
        }

        // A call to `callee` written in `scope`.
        ASR::stmt_t* call_of(SymbolTable *scope, ASR::Function_t *callee,
                             const Location &loc) {
            ASR::symbol_t *sym = symbol_of(scope, callee, loc);
            Vec<ASR::call_arg_t> args; args.reserve(al, 1);
            return ASRUtils::STMT(ASRUtils::make_SubroutineCall_t_util(
                al, loc, sym, sym, args.p, args.n, nullptr, nullptr, false));
        }

        void visit_TranslationUnit() {
            // Dependency order, computed from ASR and therefore the same on
            // every image and in every link order.
            std::vector<std::string> module_order =
                ASRUtils::determine_module_dependencies(unit);

            if (initializes_at_startup) {
                wire_module_dependencies(module_order);
            }

            bool has_program = false;
            for (auto &item : unit.m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Program_t>(*item.second)) continue;
                has_program = true;
                wire_program(ASR::down_cast<ASR::Program_t>(item.second),
                    module_order);
            }

            if (!has_program && initializes_at_startup) {
                wire_translation_unit(module_order);
            }
        }

        // Initializers of every module `m` transitively depends on, in
        // `module_order`.
        std::vector<ASR::Function_t*> module_dependency_inits(
                ASR::Module_t *m,
                const std::vector<std::string> &module_order) {
            std::set<std::string> needed;
            std::vector<ASR::Module_t*> worklist;
            worklist.push_back(m);
            auto add_dep = [&](const std::string &dep) {
                if (dep == m->m_name || !needed.insert(dep).second) return;
                ASR::symbol_t *sym = unit.m_symtab->get_symbol(dep);
                if (sym != nullptr && ASR::is_a<ASR::Module_t>(*sym)) {
                    worklist.push_back(ASR::down_cast<ASR::Module_t>(sym));
                }
            };
            while (!worklist.empty()) {
                ASR::Module_t *cur = worklist.back();
                worklist.pop_back();
                for (size_t i = 0; i < cur->n_dependencies; i++) {
                    add_dep(cur->m_dependencies[i]);
                }
                if (cur->m_parent_module != nullptr) {
                    add_dep(cur->m_parent_module);
                }
            }
            std::vector<ASR::Function_t*> dep_inits;
            for (const auto &name : module_order) {
                if (needed.find(name) == needed.end()) continue;
                ASR::symbol_t *sym = unit.m_symtab->get_symbol(name);
                if (sym == nullptr || !ASR::is_a<ASR::Module_t>(*sym)) continue;
                ASR::Function_t *fn = global_init_of(sym);
                if (fn != nullptr) dep_inits.push_back(fn);
            }
            return dep_inits;
        }

        // Any object file's startup constructor may run before the object files
        // or libraries of modules it depends on. Have each locally defined
        // module initializer call the initializers of its
        // module dependencies first (inside its run-once guard) so module
        // initialization always runs in dependency order regardless of link
        // order.
        void wire_module_dependencies(
                const std::vector<std::string> &module_order) {
            for (const auto &name : module_order) {
                ASR::symbol_t *sym = unit.m_symtab->get_symbol(name);
                if (sym == nullptr || !ASR::is_a<ASR::Module_t>(*sym)) continue;
                ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(sym);
                if (ASRUtils::is_module_defined_separately(
                        *m, separate_compilation)) {
                    continue;
                }
                ASR::Function_t *fn = global_init_of(sym);
                if (fn == nullptr || fn->n_body == 0) continue;
                std::vector<ASR::Function_t*> dep_inits =
                    module_dependency_inits(m, module_order);
                if (dep_inits.empty()) continue;
                const Location &loc = m->base.base.loc;
                std::vector<ASR::stmt_t*> calls;
                calls.reserve(dep_inits.size());
                for (ASR::Function_t *dep_fn : dep_inits) {
                    calls.push_back(call_of(fn->m_symtab, dep_fn, loc));
                }
                ASRUtils::global_init_prepend_stmts(al, fn, calls);
            }
        }

        // Whether `fn` starts the coarray runtime (`prif_init`). Module
        // initializers that need the coarray runtime must stay called from
        // `main()` rather than wired into `TranslationUnit::m_global_init`
        // (which runs via startup constructors before `main()`). All images
        // allocate the coarrays together, so they run them in the same order.
        bool calls_prif_init(ASR::Function_t *fn) const {
            ASR::symbol_t *prif_init = unit.m_symtab->get_symbol(
                "__module_4_prif_prif_init");
            if (prif_init == nullptr) return false;
            struct Finder : public ASR::BaseWalkVisitor<Finder> {
                ASR::symbol_t *target;
                bool found = false;
                explicit Finder(ASR::symbol_t *t) : target(t) {}
                void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
                    if (ASRUtils::symbol_get_past_external(x.m_name) == target) {
                        found = true;
                        return;
                    }
                    ASR::BaseWalkVisitor<Finder>::visit_SubroutineCall(x);
                }
            };
            Finder finder(prif_init);
            finder.visit_Function(*fn);
            return finder.found;
        }

        // A translation unit without a program may define modules whose
        // initializers will never be reached by the main program (for instance
        // when only an external subroutine uses them, or when a non-Fortran
        // main calls into a Fortran library). Register a
        // translation-unit startup initializer so each defining object file
        // runs the initializers of the modules it defines, in dependency order,
        // before main() starts. Those that need the coarray runtime are only
        // registered there, and a Fortran main program runs them.
        void wire_translation_unit(
                const std::vector<std::string> &module_order) {
            std::vector<ASR::Function_t*> all_module_inits;
            std::vector<ASR::Function_t*> local_module_inits;
            std::vector<ASR::Function_t*> registered_inits;
            std::string first_defined_mod;
            for (const auto &name : module_order) {
                ASR::symbol_t *sym = unit.m_symtab->get_symbol(name);
                if (sym == nullptr || !ASR::is_a<ASR::Module_t>(*sym)) continue;
                ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(sym);
                ASR::Function_t *fn = global_init_of(sym);
                if (fn == nullptr) continue;
                bool defined_here = !ASRUtils::is_module_defined_separately(
                    *m, separate_compilation);
                if (calls_prif_init(fn)) {
                    if (!defined_here || !startup_initializers) continue;
                    registered_inits.push_back(fn);
                } else {
                    all_module_inits.push_back(fn);
                    if (!defined_here) continue;
                    local_module_inits.push_back(fn);
                }
                if (first_defined_mod.empty()) first_defined_mod = name;
            }

            const Location &loc = unit.base.base.loc;
            if (unit.m_global_init != nullptr) {
                if (all_module_inits.empty() && registered_inits.empty()) return;
                ASR::symbol_t *sym = unit.m_symtab->get_symbol(unit.m_global_init);
                LCOMPILERS_ASSERT(sym && ASR::is_a<ASR::Function_t>(*sym));
                ASR::Function_t *tu_fn = ASR::down_cast<ASR::Function_t>(sym);
                std::vector<ASR::stmt_t*> calls;
                calls.reserve(all_module_inits.size() + registered_inits.size());
                for (ASR::Function_t *fn : all_module_inits) {
                    calls.push_back(call_of(tu_fn->m_symtab, fn, loc));
                }
                for (ASR::Function_t *fn : registered_inits) {
                    calls.push_back(ASRUtils::register_init_stmt(al, loc,
                        symbol_of(tu_fn->m_symtab, fn, loc)));
                }
                if (tu_fn->m_symtab->get_symbol(
                        ASRUtils::global_init_guard_name) != nullptr) {
                    ASRUtils::global_init_prepend_stmts(al, tu_fn, calls);
                } else {
                    Vec<ASR::stmt_t*> body;
                    body.reserve(al, calls.size() + tu_fn->n_body);
                    for (ASR::stmt_t *s : calls) body.push_back(al, s);
                    for (size_t i = 0; i < tu_fn->n_body; i++) {
                        body.push_back(al, tu_fn->m_body[i]);
                    }
                    tu_fn->m_body = body.p;
                    tu_fn->n_body = body.size();
                }
                return;
            }

            if (local_module_inits.empty() && registered_inits.empty()) return;

            // Private access gives the translation-unit wrapper internal
            // linkage in the object file so distinct translation units can
            // never collide at link time.
            std::string fn_name = unit.m_symtab->get_unique_name(
                ASRUtils::global_init_prefix + "tu_" + first_defined_mod, false);
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(unit.m_symtab);
            Vec<ASR::stmt_t*> body;
            body.reserve(al, local_module_inits.size() + registered_inits.size());
            for (ASR::Function_t *fn : local_module_inits) {
                body.push_back(al, call_of(fn_symtab, fn, loc));
            }
            for (ASR::Function_t *fn : registered_inits) {
                body.push_back(al, ASRUtils::register_init_stmt(al, loc,
                    symbol_of(fn_symtab, fn, loc)));
            }
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(al, loc, fn_symtab,
                s2c(al, fn_name), nullptr, 0, nullptr, 0,
                body.p, body.n, nullptr,
                ASR::abiType::Source, ASR::accessType::Private,
                ASR::deftypeType::Implementation, nullptr,
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            unit.m_symtab->add_symbol(fn_name, ASR::down_cast<ASR::symbol_t>(fn));
            unit.m_global_init = s2c(al, fn_name);
        }

        // Every initializer the program can observe runs before its first
        // statement, modules first and in dependency order. The module calls
        // go inside the program's own initializer, so the program body gains
        // exactly one statement however many modules there are.
        void wire_program(ASR::Program_t *p,
                const std::vector<std::string> &module_order) {
            std::vector<ASR::Function_t*> module_inits;
            for (auto &name : module_order) {
                ASR::symbol_t *sym = unit.m_symtab->get_symbol(name);
                if (sym == nullptr || !ASR::is_a<ASR::Module_t>(*sym)) continue;
                ASR::Function_t *fn = global_init_of(sym);
                if (fn != nullptr) module_inits.push_back(fn);
            }
            if (module_inits.empty() && global_init_of(&p->base) == nullptr) {
                return;
            }
            const Location &loc = p->base.base.loc;
            ASR::Function_t *own = ASRUtils::get_or_create_global_init(
                al, unit, (ASR::asr_t*)&p->base);
            std::vector<ASR::stmt_t*> calls;
            for (ASR::Function_t *fn : module_inits) {
                calls.push_back(call_of(own->m_symtab, fn, loc));
            }
            ASRUtils::global_init_prepend_stmts(al, own, calls);

            Vec<ASR::stmt_t*> body;
            body.reserve(al, p->n_body + 1);
            body.push_back(al, call_of(p->m_symtab, own, loc));
            for (size_t i = 0; i < p->n_body; i++) body.push_back(al, p->m_body[i]);
            p->m_body = body.p;
            p->n_body = body.size();
        }

};

} // anonymous namespace

void pass_global_init(Allocator &al, ASR::TranslationUnit_t &unit,
        const PassOptions &pass_options) {
    GlobalInitVisitor v(al, unit, pass_options.separate_compilation);
    v.visit_TranslationUnit();
    PassUtils::UpdateDependenciesVisitor u(al);
    u.visit_TranslationUnit(unit);
}

namespace {

// Under `--fast` the run-once guard of an initializer *function* is dead
// weight: the program calls every module and program initializer exactly
// once, in the order this pass just put in, and the translation unit's own is
// called once by the target's startup hook. Unwrap it, so the body is the
// initialization statements themselves.
//
// The guard at the top of a procedure or block body is a different thing —
// it is what gives an initialized local the save attribute Fortran requires,
// so it decides behaviour rather than merely repeating a call that cannot
// happen. It is never touched here, in any mode.
void strip_run_once_guard(Allocator &al, ASR::Function_t *fn) {
    ASR::symbol_t *guard_sym = ASRUtils::run_once_guard_of(fn);
    if (guard_sym == nullptr) return;
    ASR::If_t *guard = ASR::down_cast<ASR::If_t>(fn->m_body[0]);
    // The first statement inside is the one that marks the guard as taken.
    LCOMPILERS_ASSERT(guard->n_body >= 1);
    Vec<ASR::stmt_t*> body;
    body.reserve(al, guard->n_body - 1);
    for (size_t i = 1; i < guard->n_body; i++) body.push_back(al, guard->m_body[i]);
    fn->m_body = body.p;
    fn->n_body = body.size();
    ASRUtils::symbol_parent_symtab(guard_sym)->erase_symbol(
        ASRUtils::symbol_name(guard_sym));
}

void strip_run_once_guards(ASR::TranslationUnit_t &unit, Allocator &al,
        bool keep_module_guards) {
    auto strip_of = [&](char *name, SymbolTable *scope) {
        if (name == nullptr) return;
        ASR::symbol_t *sym = scope->get_symbol(name);
        if (sym == nullptr || !ASR::is_a<ASR::Function_t>(*sym)) return;
        ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(sym);
        // A declaration of an initializer defined in another object file has
        // no body to unwrap.
        if (fn->n_body == 0) return;
        strip_run_once_guard(al, fn);
    };
    strip_of(unit.m_global_init, unit.m_symtab);
    for (auto &item : unit.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Module_t>(*item.second)) {
            // A module initializer that the startup hook of its object file or
            // library calls can also be called by a program or another module
            // that uses it, so its run-once guard must stay in place.
            if (keep_module_guards) continue;
            ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(item.second);
            strip_of(m->m_global_init, m->m_symtab);
        } else if (ASR::is_a<ASR::Program_t>(*item.second)) {
            ASR::Program_t *p = ASR::down_cast<ASR::Program_t>(item.second);
            strip_of(p->m_global_init, p->m_symtab);
        }
    }
}

} // anonymous namespace

void pass_global_init_wire(Allocator &al, ASR::TranslationUnit_t &unit,
        const PassOptions &pass_options) {
    GlobalInitWireVisitor v(al, unit, pass_options);
    v.visit_TranslationUnit();
    if (pass_options.fast) {
        strip_run_once_guards(unit, al,
            ASRUtils::initializes_modules_at_startup(unit, pass_options));
    }
    PassUtils::UpdateDependenciesVisitor u(al);
    u.visit_TranslationUnit(unit);
}

} // namespace LCompilers
