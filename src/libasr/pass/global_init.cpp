#include <libasr/asr.h>
#include <libasr/asr_builder.h>
#include <libasr/asr_utils.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/pass/global_init.h>
#include <libasr/pass/pass_utils.h>

#include <cstring>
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
    // time. A translation-unit initializer instead uses the fixed suffix "tu"
    // with Private access (internal linkage) in get_or_create_global_init, so
    // owner_name is only called for modules and programs.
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

    // The guard `if` is the only statement of the body, so it is where every
    // later statement is added.
    ASR::If_t* guard_of(ASR::Function_t *fn) {
        LCOMPILERS_ASSERT(fn->n_body == 1 && ASR::is_a<ASR::If_t>(*fn->m_body[0]));
        return ASR::down_cast<ASR::If_t>(fn->m_body[0]);
    }

    // Add an initializer named `name` to the scope of `owner`: a run-once
    // block that is empty so far, or only a declaration of it when it is
    // `defined_elsewhere`.
    ASR::Function_t* create_initializer(Allocator &al,
            ASR::TranslationUnit_t &unit, ASR::asr_t *owner,
            const std::string &name, bool defined_elsewhere) {
        SymbolTable *scope = owner_symtab(unit, owner);
        const Location &loc = unit.base.base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        bool is_tu = (owner == (ASR::asr_t*)&unit);
        std::string fn_name = scope->get_unique_name(global_init_prefix + name,
            false);
        SymbolTable *fn_symtab = al.make_new<SymbolTable>(scope);

        // The guard is a saved local of the initializer itself, so it can never
        // clash with a user symbol of the owning scope.
        ASR::expr_t *guard = make_run_once_guard(al, fn_symtab, loc,
            global_init_guard_name);

        Vec<ASR::stmt_t*> body; body.reserve(al, 1);
        body.push_back(al, b.If(b.Not(guard), {mark_run_stmt(al, guard, loc)}, {}));

        // A module procedure, when a module owns it: that is what gives the
        // declaration of one defined in another object file the same link name as
        // the definition there. A translation-unit initializer gets Private access
        // (internal linkage) so distinct object files never collide at link time.
        bool in_module = !is_tu
            && ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(owner));
        ASR::accessType access = is_tu ? ASR::accessType::Private
                                       : ASR::accessType::Public;
        ASR::asr_t *fn = ASRUtils::make_Function_t_util(al, loc, fn_symtab,
            s2c(al, fn_name), nullptr, 0, nullptr, 0,
            defined_elsewhere ? nullptr : body.p,
            defined_elsewhere ? 0 : body.n, nullptr,
            defined_elsewhere ? ASR::abiType::ExternalUndefined : ASR::abiType::Source,
            access,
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
    char **global_init = owner_global_init(unit, owner);
    if (*global_init != nullptr) {
        ASR::symbol_t *sym = owner_symtab(unit, owner)->get_symbol(*global_init);
        LCOMPILERS_ASSERT(sym && ASR::is_a<ASR::Function_t>(*sym));
        return ASR::down_cast<ASR::Function_t>(sym);
    }
    bool is_tu = (owner == (ASR::asr_t*)&unit);
    ASR::Function_t *fn = create_initializer(al, unit, owner,
        is_tu ? std::string("tu") : owner_name(unit, owner), defined_elsewhere);
    *global_init = fn->m_name;
    return fn;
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
    if (fn->m_symtab->get_symbol(global_init_guard_name) != nullptr) {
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
    } else {
        Vec<ASR::stmt_t*> body;
        body.reserve(al, stmts.size() + fn->n_body);
        for (ASR::stmt_t *s : stmts) body.push_back(al, s);
        for (size_t i = 0; i < fn->n_body; i++) body.push_back(al, fn->m_body[i]);
        fn->m_body = body.p;
        fn->n_body = body.size();
    }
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

// A large array whose initial value is a constant is costly to lay out as
// static data: the constant is written to the object file and the executable in
// full. When its elements are zero except for a few runs of equal ones, those
// runs can be assigned at startup instead, and the array takes no space in the
// file.
struct ConstantRuns {
    // An array up to this size keeps its static value.
    static constexpr int64_t max_static_bytes = 1024 * 1024;
    // With more runs, a static value costs less than the assignments.
    static constexpr size_t max_runs = 1024;

    ASR::ArrayConstant_t *constant = nullptr;
    int64_t n_elements = 0;
    // First and last element (from 0, in array element order) of every run of
    // equal elements that are not zero
    std::vector<std::pair<int64_t, int64_t>> runs;

    // Whether `v` is such an array. Fills in the members if it is.
    bool analyze(const ASR::Variable_t &v) {
        if (v.m_value == nullptr || v.m_symbolic_value == nullptr
                || !ASR::is_a<ASR::ArrayConstant_t>(*v.m_value)
                || !ASR::is_a<ASR::Array_t>(*v.m_type)) return false;
        constant = ASR::down_cast<ASR::ArrayConstant_t>(v.m_value);
        if (constant->m_n_data <= max_static_bytes
                || constant->m_storage_format != ASR::arraystorageType::ColMajor) {
            return false;
        }
        ASR::ttype_t *type = ASRUtils::type_get_past_array(v.m_type);
        if (!(ASR::is_a<ASR::Integer_t>(*type)
                || ASR::is_a<ASR::UnsignedInteger_t>(*type)
                || ASR::is_a<ASR::Real_t>(*type)
                || ASR::is_a<ASR::Complex_t>(*type)
                || ASR::is_a<ASR::Logical_t>(*type))
                || !ASRUtils::check_equal_type(type,
                    ASRUtils::type_get_past_array(constant->m_type),
                    nullptr, nullptr)) return false;
        n_elements = ASRUtils::get_fixed_size_of_array(v.m_type);
        if (n_elements <= 0 || n_elements
                    != ASRUtils::get_fixed_size_of_array(constant->m_type)
                || constant->m_n_data % n_elements != 0) return false;
        ASR::Array_t *array = ASR::down_cast<ASR::Array_t>(v.m_type);
        for (size_t i = 0; i < array->n_dims; i++) {
            int64_t bound;
            if (array->m_dims[i].m_start == nullptr
                    || array->m_dims[i].m_length == nullptr) return false;
            if (!ASRUtils::extract_value(ASRUtils::expr_value(
                    array->m_dims[i].m_start), bound)
                || !ASRUtils::extract_value(ASRUtils::expr_value(
                    array->m_dims[i].m_length), bound)) return false;
        }

        // Compare the representation, so that -0.0 is not taken for zero
        const size_t size = constant->m_n_data / n_elements;
        const char *data = static_cast<const char*>(constant->m_data);
        const std::vector<char> zero(size, 0);
        for (int64_t i = 0; i < n_elements; ) {
            int64_t j = i + 1;
            while (j < n_elements
                    && std::memcmp(data + i*size, data + j*size, size) == 0) j++;
            if (std::memcmp(data + i*size, zero.data(), size) != 0) {
                if (runs.size() == max_runs) return false;
                runs.push_back({i, j - 1});
            }
            i = j;
        }
        return true;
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
        // Whether the `coarray` pass runs, which allocates the saved coarrays
        // of a module in its initializer.
        bool coarray;
        // Whether large constants of saved arrays are assigned at startup
        // (see `ConstantRuns`), which takes a code generator that runs the
        // initializer of the translation unit then.
        bool startup_constants;
        // The initializer of each module for what involves no coarray
        std::map<ASR::Module_t*, ASR::Function_t*> coarray_free_inits;

    public:

        GlobalInitVisitor(Allocator &al_, ASR::TranslationUnit_t &unit_,
                const PassOptions &pass_options):
            al(al_), unit(unit_),
            separate_compilation(pass_options.separate_compilation),
            coarray(pass_options.coarray),
            startup_constants(pass_options.startup_initializer) {}

        // Whether the constant initial value of the saved array `v` is
        // assigned at startup. C code can read a BIND(C) variable without
        // any of ours running, every thread has a threadprivate variable of
        // its own, and the storage of a coarray belongs to its runtime.
        bool is_startup_constant(const ASR::Variable_t &v) {
            return startup_constants && ASRUtils::has_own_storage(v)
                && (v.m_storage == ASR::storage_typeType::Save
                    || v.m_storage == ASR::storage_typeType::Default)
                && v.m_abi == ASR::abiType::Source && v.n_codims == 0
                && ConstantRuns().analyze(v);
        }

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
            // The one of a procedure or a block is moved out of it, see
            // `move_startup_constants`.
            if (!local && is_startup_constant(v)) return true;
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

        // The element of `v` at `offset` (from 0, in array element order)
        ASR::expr_t* element_at(ASR::Variable_t *v, ASR::expr_t *offset) {
            const Location &loc = v->base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);
            ASR::Array_t *array = ASR::down_cast<ASR::Array_t>(v->m_type);
            std::vector<ASR::expr_t*> subscripts;
            for (size_t i = 0; i < array->n_dims; i++) {
                int64_t start = 1, length = 1;
                ASRUtils::extract_value(ASRUtils::expr_value(
                    array->m_dims[i].m_start), start);
                ASRUtils::extract_value(ASRUtils::expr_value(
                    array->m_dims[i].m_length), length);
                ASR::expr_t *index = offset;
                if (i + 1 < array->n_dims) {
                    // offset - (offset / length) * length
                    offset = b.Div(index, b.i64(length));
                    index = b.Sub(index, b.Mul(offset, b.i64(length)));
                }
                subscripts.push_back(b.Add(index, b.i64(start)));
            }
            return b.ArrayItem_01(ASRUtils::EXPR(ASR::make_Var_t(
                al, loc, &v->base)), subscripts);
        }

        // Append the assignments of `value` to `stmts`, which belong to the
        // procedure of scope `scope`.
        void assign_runs(ASR::Variable_t *v, const ConstantRuns &value,
                SymbolTable *scope, Vec<ASR::stmt_t*> &stmts) {
            const Location &loc = v->base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);
            ASR::expr_t *index = nullptr;
            for (const auto &run : value.runs) {
                ASR::expr_t *element = ASRUtils::fetch_ArrayConstant_value(al,
                    value.constant, run.first);
                if (run.first == run.second) {
                    stmts.push_back(al, b.Assignment(
                        element_at(v, b.i64(run.first)), element));
                    continue;
                }
                if (index == nullptr) {
                    std::string name = scope->get_unique_name(
                        "__lfortran_global_init_i", false);
                    index = b.Variable(scope, name, ASRUtils::TYPE(
                        ASR::make_Integer_t(al, loc, 8)), ASR::intentType::Local);
                }
                stmts.push_back(al, b.DoLoop(index, b.i64(run.first),
                    b.i64(run.second), {b.Assignment(element_at(v, index),
                        element)}));
            }
        }

        // Take the declaration initializer off `v` and append the statements
        // that replace it to `stmts`, which belong to a procedure or block of
        // scope `scope`.
        void take_initializer(ASR::Variable_t *v, SymbolTable *scope,
                Vec<ASR::stmt_t*> &stmts) {
            const Location &loc = v->base.base.loc;
            ASR::expr_t *target = ASRUtils::EXPR(ASR::make_Var_t(
                al, loc, &v->base));
            ConstantRuns value;
            if (startup_constants && value.analyze(*v)) {
                assign_runs(v, value, scope, stmts);
            } else if (is_pointer_initializer(*v)) {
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

        // A module compiled into an object file of its own initializes itself
        // there. Give it the same initializer name this pass would have given
        // it in that object file, as a declaration, so a call from here
        // resolves to the one definition at link time.
        void name_external_global_init(ASR::Module_t *m) {
            std::vector<ASR::Variable_t*> vars = runtime_init_vars(m->m_symtab);
            if (vars.empty()) return;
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

        // Whether `v` is a coarray, or its initializer refers to one.
        static bool involves_coarray(const ASR::Variable_t &v) {
            struct Finder : public ASR::BaseWalkVisitor<Finder> {
                bool found = false;
                void visit_Var(const ASR::Var_t &x) {
                    found = found || ASRUtils::is_coarray(x.m_v);
                }
                void visit_StructInstanceMember(
                        const ASR::StructInstanceMember_t &x) {
                    found = found || ASRUtils::is_coarray(x.m_m);
                    ASR::BaseWalkVisitor<Finder>::visit_StructInstanceMember(x);
                }
            };
            if (v.n_codims > 0) return true;
            Finder finder;
            finder.visit_expr(*v.m_symbolic_value);
            return finder.found;
        }

        // The initializer of `owner` that assigns the initial value of `v`.
        //
        // The coarray runtime starts in main(), and the initializer of a
        // module that needs it cannot run before. Whatever does not involve a
        // coarray must not wait for that: a program that does not use the
        // module never calls its initializer. So it gets an initializer of
        // its own, which the module's calls and which can also run at startup
        // (see `GlobalInitWireVisitor::add_startup_inits`).
        ASR::Function_t* initializer_for(ASR::asr_t *owner,
                const ASR::Variable_t &v) {
            ASR::Function_t *fn = ASRUtils::get_or_create_global_init(al, unit,
                owner);
            if (!coarray || owner == (ASR::asr_t*)&unit
                    || !ASR::is_a<ASR::Module_t>(
                        *ASR::down_cast<ASR::symbol_t>(owner))
                    || involves_coarray(v)) return fn;
            ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(
                ASR::down_cast<ASR::symbol_t>(owner));
            ASR::Function_t *&free_fn = coarray_free_inits[m];
            if (free_fn == nullptr) {
                free_fn = ASRUtils::create_initializer(al, unit, owner,
                    std::string("coarray_free_") + m->m_name, false);
                ASRUtils::global_init_prepend_stmts(al, fn, {ASRUtils::STMT(
                    ASRUtils::make_SubroutineCall_t_util(al, m->base.base.loc,
                        &free_fn->base, &free_fn->base, nullptr, 0, nullptr,
                        nullptr, false))});
            }
            return free_fn;
        }

        // Move the declaration initializer of `v` into an initializer of
        // `owner`.
        void lower_variable(ASR::asr_t *owner, ASR::Variable_t *v) {
            ASR::Function_t *fn = initializer_for(owner, *v);
            Vec<ASR::stmt_t*> stmts;
            stmts.reserve(al, 1);
            take_initializer(v, fn->m_symtab, stmts);
            for (ASR::stmt_t *stmt : stmts) {
                ASRUtils::global_init_append_stmt(al, fn, stmt);
            }
        }

        // Move every declaration initializer of `owner`'s scope that needs
        // executable code into `owner`'s initializer.
        void lower_scope(ASR::asr_t *owner, SymbolTable *scope) {
            for (ASR::Variable_t *v : runtime_init_vars(scope)) {
                lower_variable(owner, v);
            }
        }

        // Replace the bounds of the type of `v`, which can name constants of
        // the scope it is declared in, by their values.
        void fold_bounds(ASR::Variable_t *v) {
            ASR::Array_t *array = ASR::down_cast<ASR::Array_t>(v->m_type);
            Vec<ASR::dimension_t> dims;
            dims.reserve(al, array->n_dims);
            for (size_t i = 0; i < array->n_dims; i++) {
                ASR::dimension_t dim = array->m_dims[i];
                dim.m_start = ASRUtils::expr_value(dim.m_start);
                dim.m_length = ASRUtils::expr_value(dim.m_length);
                dims.push_back(al, dim);
            }
            v->m_type = ASRUtils::TYPE(ASR::make_Array_t(al,
                array->base.base.loc, array->m_type, dims.p, dims.n,
                array->m_physical_type, array->m_memory_space));
        }

        // The declarations in `scope`, and in the scopes nested in it, that
        // name a variable of `moved` in their dependencies, such as a named
        // constant `size(a)`, get its new name.
        void update_dependencies(SymbolTable *scope,
                const std::set<std::string> &moved) {
            for (auto &item : scope->get_scope()) {
                if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                    ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(
                        item.second);
                    bool stale = false;
                    for (size_t i = 0; i < v->n_dependencies; i++) {
                        stale = stale || moved.count(v->m_dependencies[i]) > 0;
                    }
                    if (!stale) continue;
                    SetChar deps;
                    deps.reserve(al, 1);
                    ASRUtils::collect_variable_dependencies(al, deps, v->m_type,
                        v->m_symbolic_value, v->m_value, v->m_name);
                    v->m_dependencies = deps.p;
                    v->n_dependencies = deps.size();
                } else if (SymbolTable *nested
                        = ASRUtils::symbol_symtab(item.second)) {
                    update_dependencies(nested, moved);
                }
            }
        }

        // A large constant of a saved array of a procedure or a block is
        // assigned at startup too. The procedure cannot do that when it is
        // entered: several threads can be in it at a time, and the assignment
        // could take long. The initializer of the enclosing unit `owner` does
        // it, which has to see the array, so the variable itself moves to the
        // scope of `owner`. Every reference to it stays valid.
        void move_startup_constants(ASR::asr_t *owner, SymbolTable *scope) {
            std::vector<ASR::Variable_t*> vars;
            for (auto &item : scope->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
                if (v->m_storage == ASR::storage_typeType::Save
                        && v->m_intent == ASR::intentType::Local
                        && is_startup_constant(*v)) vars.push_back(v);
            }
            if (vars.empty()) return;
            SymbolTable *owner_scope = ASRUtils::owner_symtab(unit, owner);
            std::set<std::string> moved;
            for (ASR::Variable_t *v : vars) {
                std::string name = v->m_name;
                moved.insert(name);
                scope->erase_symbol(name);
                std::string new_name = ASRUtils::moved_variable_name(
                    *owner_scope, name);
                v->m_name = s2c(al, new_name);
                v->m_parent_symtab = owner_scope;
                v->m_access = ASR::accessType::Private;
                fold_bounds(v);
                owner_scope->add_symbol(new_name, &v->base);
                lower_variable(owner, v);
                SetChar deps;
                deps.reserve(al, 1);
                ASRUtils::collect_variable_dependencies(al, deps, v->m_type,
                    nullptr, nullptr, v->m_name);
                v->m_dependencies = deps.p;
                v->n_dependencies = deps.size();
            }
            update_dependencies(scope, moved);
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
            for (ASR::Variable_t *v : vars) {
                take_initializer(v, owner->m_symtab, stmts);
            }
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

        // Every procedure and block of `scope`, however deeply nested. `owner`
        // is the module, program or translation unit they belong to, or
        // nullptr if another object file defines it.
        void lower_local_scopes(ASR::asr_t *owner, SymbolTable *scope) {
            std::vector<ASR::symbol_t*> syms;
            for (auto &item : scope->get_scope()) syms.push_back(item.second);
            for (ASR::symbol_t *sym : syms) {
                if (ASR::is_a<ASR::Function_t>(*sym)) {
                    ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(sym);
                    if (ASRUtils::get_FunctionType(f)->m_deftype
                            != ASR::deftypeType::Implementation) continue;
                    lower_local(ASRUtils::is_defined_elsewhere(*f)
                        ? nullptr : owner, f);
                } else if (ASR::is_a<ASR::Block_t>(*sym)) {
                    lower_local(owner, ASR::down_cast<ASR::Block_t>(sym));
                } else if (ASR::is_a<ASR::AssociateBlock_t>(*sym)) {
                    lower_local(owner,
                        ASR::down_cast<ASR::AssociateBlock_t>(sym));
                }
            }
        }

        template <typename T>
        void lower_local(ASR::asr_t *owner, T *local) {
            if (owner != nullptr) move_startup_constants(owner, local->m_symtab);
            lower_local_scope(local);
            lower_local_scopes(owner, local->m_symtab);
        }

        void visit_TranslationUnit() {
            // Dependency order, computed from ASR and therefore the same on
            // every image and in every link order.
            std::vector<std::string> module_order =
                ASRUtils::determine_module_dependencies(unit);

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
            }

            std::vector<ASR::symbol_t*> programs;
            for (auto &item : unit.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Program_t>(*item.second)) {
                    programs.push_back(item.second);
                }
            }
            for (ASR::symbol_t *sym : programs) {
                lower_scope((ASR::asr_t*)sym, ASR::down_cast<ASR::Program_t>(
                    sym)->m_symtab);
            }

            // Procedures and blocks come last: the initializers created above
            // own nothing that needs initializing, so walking into them now
            // costs nothing and the walk sees a settled symbol table.
            lower_local_scopes((ASR::asr_t*)&unit, unit.m_symtab);
            for (auto &item : unit.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Module_t>(*item.second)) {
                    ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(item.second);
                    lower_local_scopes(ASRUtils::is_module_defined_separately(
                        *m, separate_compilation) ? nullptr
                            : (ASR::asr_t*)&m->base, m->m_symtab);
                } else if (ASR::is_a<ASR::Program_t>(*item.second)) {
                    lower_local_scopes((ASR::asr_t*)item.second,
                        ASR::down_cast<ASR::Program_t>(item.second)->m_symtab);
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
        // Whether the code generator runs the initializer of the translation
        // unit at startup.
        bool startup_initializer;
        // One import per (scope, initializer): a scope that calls the same
        // initializer twice must not gain two external symbols for it.
        std::map<std::pair<SymbolTable*, ASR::Function_t*>, ASR::symbol_t*> imports;

    public:

        GlobalInitWireVisitor(Allocator &al_, ASR::TranslationUnit_t &unit_,
                const PassOptions &pass_options):
            al(al_), unit(unit_),
            separate_compilation(pass_options.separate_compilation),
            startup_initializer(pass_options.startup_initializer) {}

        // A call to `callee` written in `scope`, importing it if it belongs to
        // another module.
        ASR::stmt_t* call_of(SymbolTable *scope, ASR::Function_t *callee,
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
            Vec<ASR::call_arg_t> args; args.reserve(al, 1);
            return ASRUtils::STMT(ASRUtils::make_SubroutineCall_t_util(
                al, loc, sym, sym, args.p, args.n, nullptr, nullptr, false));
        }

        // Returns whether the initializer of a module can be called more than
        // once, by the startup hook of its object file and by a program.
        bool visit_TranslationUnit() {
            // Dependency order, computed from ASR and therefore the same on
            // every image and in every link order.
            std::vector<std::string> module_order =
                ASRUtils::determine_module_dependencies(unit);

            bool has_program = false;
            for (auto &item : unit.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Program_t>(*item.second)) {
                    has_program = true;
                    break;
                }
            }

            bool startup_modules = separate_compilation
                || (startup_initializer && !has_program);
            if (startup_modules) wire_module_dependencies(module_order);

            if (has_program) {
                for (auto &item : unit.m_symtab->get_scope()) {
                    if (!ASR::is_a<ASR::Program_t>(*item.second)) continue;
                    wire_program(ASR::down_cast<ASR::Program_t>(item.second),
                        module_order);
                }
            } else if (startup_modules) {
                wire_translation_unit(module_order);
            }

            return startup_modules;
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

        // Under separate compilation, any object file's startup constructor
        // may run before the object files of modules it depends on. Have each
        // locally defined module initializer call the initializers of its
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
        // (which runs via startup constructors before `main()`).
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

        // Append to `inits` what can run at startup of the initializer `fn`
        // of a module: all of it, or, if it needs the coarray runtime, the
        // initializer of the module that it calls for the rest (see
        // `GlobalInitVisitor::initializer_for`).
        void add_startup_inits(ASR::Function_t *fn,
                std::vector<ASR::Function_t*> &inits) {
            if (!calls_prif_init(fn)) {
                inits.push_back(fn);
                return;
            }
            ASR::If_t *guard = ASRUtils::guard_of(fn);
            for (size_t i = 0; i < guard->n_body; i++) {
                if (!ASR::is_a<ASR::SubroutineCall_t>(*guard->m_body[i])) continue;
                ASR::symbol_t *callee = ASR::down_cast<ASR::SubroutineCall_t>(
                    guard->m_body[i])->m_name;
                if (!ASR::is_a<ASR::Function_t>(*callee)) continue;
                ASR::Function_t *callee_fn = ASR::down_cast<ASR::Function_t>(callee);
                if (callee_fn->m_symtab->parent == fn->m_symtab->parent
                        && callee_fn->m_symtab->get_symbol(
                            ASRUtils::global_init_guard_name) != nullptr) {
                    add_startup_inits(callee_fn, inits);
                }
            }
        }

        // A translation unit without a program (in default mode or under
        // --separate-compilation) may define modules whose initializers will
        // never be reached by a Fortran main program (for instance when only an
        // external subroutine uses them, or when a non-Fortran main calls into
        // a Fortran library). Also, if `unit.m_global_init` already exists
        // (e.g. for external-procedure DATA or saved coarrays), prepend the
        // module initializers so they run first, in dependency order, before
        // main() starts. A module that another object file defines is left to
        // that one: calling its initializer from here could start the coarray
        // runtime, which a declaration does not tell.
        void wire_translation_unit(
                const std::vector<std::string> &module_order) {
            std::vector<ASR::Function_t*> module_inits;
            std::string first_defined_mod;
            for (const auto &name : module_order) {
                ASR::symbol_t *sym = unit.m_symtab->get_symbol(name);
                if (sym == nullptr || !ASR::is_a<ASR::Module_t>(*sym)) continue;
                if (ASRUtils::is_module_defined_separately(
                        *ASR::down_cast<ASR::Module_t>(sym), separate_compilation)) {
                    continue;
                }
                ASR::Function_t *fn = global_init_of(sym);
                if (fn == nullptr) continue;
                add_startup_inits(fn, module_inits);
                if (first_defined_mod.empty() && !module_inits.empty()) {
                    first_defined_mod = name;
                }
            }
            if (module_inits.empty()) return;

            const Location &loc = unit.base.base.loc;
            if (unit.m_global_init != nullptr) {
                ASR::Function_t *tu_fn = ASRUtils::get_or_create_global_init(
                    al, unit, (ASR::asr_t*)&unit);
                std::vector<ASR::stmt_t*> calls;
                calls.reserve(module_inits.size());
                for (ASR::Function_t *fn : module_inits) {
                    calls.push_back(call_of(tu_fn->m_symtab, fn, loc));
                }
                ASRUtils::global_init_prepend_stmts(al, tu_fn, calls);
                return;
            }

            // Private access gives the translation-unit wrapper internal
            // linkage in the object file so distinct translation units can
            // never collide at link time.
            std::string fn_name = unit.m_symtab->get_unique_name(
                ASRUtils::global_init_prefix + "tu_" + first_defined_mod, false);
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(unit.m_symtab);
            Vec<ASR::stmt_t*> body;
            body.reserve(al, module_inits.size());
            for (ASR::Function_t *fn : module_inits) {
                body.push_back(al, call_of(fn_symtab, fn, loc));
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
    GlobalInitVisitor v(al, unit, pass_options);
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
    if (fn->n_body != 1 || !ASR::is_a<ASR::If_t>(*fn->m_body[0])) return;
    if (fn->m_symtab->get_symbol(ASRUtils::global_init_guard_name) == nullptr) {
        return;
    }
    ASR::If_t *guard = ASR::down_cast<ASR::If_t>(fn->m_body[0]);
    // The first statement inside is the one that marks the guard as taken.
    LCOMPILERS_ASSERT(guard->n_body >= 1);
    Vec<ASR::stmt_t*> body;
    body.reserve(al, guard->n_body - 1);
    for (size_t i = 1; i < guard->n_body; i++) body.push_back(al, guard->m_body[i]);
    fn->m_body = body.p;
    fn->n_body = body.size();
    fn->m_symtab->erase_symbol(ASRUtils::global_init_guard_name);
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
            // When a startup hook calls module initializers (under separate
            // compilation, or in an object file without a program), a program
            // that uses the module can call them as well, so their run-once
            // guards must stay in place.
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
    bool keep_module_guards = v.visit_TranslationUnit();
    if (pass_options.fast) strip_run_once_guards(unit, al, keep_module_guards);
    PassUtils::UpdateDependenciesVisitor u(al);
    u.visit_TranslationUnit(unit);
}

} // namespace LCompilers
