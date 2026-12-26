#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/c_cpp_keywords.h>
#include <libasr/pass/unique_symbols.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/gpu_device_struct_storage.h>
#include <set>
#include <type_traits>
#include <unordered_map>
#include<unordered_set>


extern std::string lcompilers_unique_ID_separate_compilation;

/*
ASR pass for replacing symbol names with some new name, mostly because
we want to generate unique symbols for each generated ASR output
so that it doesn't give linking errors for the generated backend code like C.

This is done using two classes:
1. SymbolRenameVisitor - This captures symbols to be renamed based on the options
   provided:
   1.1: module_name_mangling - Mangles the module name.
   1.2: global_symbols_mangling - Mangles all the global symbols.
   1.3: intrinsic_symbols_mangling - Mangles all the intrinsic symbols.
   1.4: all_symbols_mangling - Mangles all possible symbols.

   Note: this skips BindC functions and symbols starting with `_lpython` or `_lfortran`

2. UniqueSymbolVisitor: Renames all the captured symbols from SymbolRenameVisitor.
*/
namespace LCompilers {

using ASR::down_cast;

uint64_t static inline get_hash(ASR::asr_t *node)
{
    return (uint64_t)node;
}

class SymbolRenameVisitor: public ASR::BaseWalkVisitor<SymbolRenameVisitor> {
    public:
    std::unordered_map<ASR::symbol_t*, std::string> sym_to_renamed;
    bool intrinsic_module_name_mangling;
    bool module_name_mangling;
    bool global_symbols_mangling;
    bool intrinsic_symbols_mangling;
    bool all_symbols_mangling;
    bool bindc_mangling = false;
    bool fortran_mangling;
    bool c_mangling;
    bool c_module_variable_mangling;
    bool mangle_underscore_external;
    bool should_mangle = false;
    std::vector<std::string> parent_function_name;
    std::string module_name = "";
    // The symbols renamed to the global name of an external procedure,
    // with the name that they would get otherwise
    std::unordered_map<ASR::symbol_t*, std::string> global_symbols;
    // The procedures that `--mangle=underscore-ext` renames
    std::unordered_set<ASR::symbol_t*> underscore_external_symbols;
    // The local symbols that make way for the external name of a procedure,
    // with that procedure
    std::unordered_map<ASR::symbol_t*, ASR::symbol_t*> displaced_locals;
    std::vector<const ASR::Namelist_t*> namelists;
    SymbolTable* current_scope = nullptr;

    SymbolRenameVisitor(bool imm, bool mm, bool gm, bool im, bool am, bool bcm,
                        bool fm, bool cm, bool cmvm, bool mue) :
    intrinsic_module_name_mangling(imm), module_name_mangling(mm), global_symbols_mangling(gm), intrinsic_symbols_mangling(im),
    all_symbols_mangling(am), bindc_mangling(bcm), fortran_mangling(fm), c_mangling(cm),
    c_module_variable_mangling(cmvm), mangle_underscore_external(mue) {}


    //TODO: Implement other backends mangling when refactoring the pass infrastructure
    void mangle_c(ASR::symbol_t* sym, const std::string& name){
        if (is_c_keyword(name)) {
            sym_to_renamed[sym] = "_xx_"+std::string(name)+"_xx_";
        }
        return;
    }

    // A `global` name is that of a global procedure, which does not depend
    // on the module or the procedures that declare its interface. A specific
    // procedure that shares the name of its generic interface is stored
    // under a disambiguated name, from which its own name is recovered.
    //
    // With separate compilation, the ID of the unit is appended only to the
    // name of an entity that is compiled into every unit that uses it: a
    // compiler-generated procedure or an entity of an intrinsic module named
    // by `--intrinsic-module-mangling` alone (`per_unit`). Any other entity,
    // such as a global procedure or a module, its procedures and variables,
    // can be referenced from other units, so its name must be the same in
    // every unit: it does not depend on the unit, as with
    // `--mangle-underscore`. With `--all-mangling`, the procedures of an
    // intrinsic module are renamed again like any other procedure, without
    // the ID; their definitions are weak, so the copies of different units
    // are merged by the linker.
    std::string update_name(std::string curr_name, bool global = false,
            bool per_unit = false) {
        std::string unit_id = per_unit
            ? lcompilers_unique_ID_separate_compilation : "";
        if (startswith(curr_name, "_lpython") || startswith(curr_name, "_lfortran") ) {
            return curr_name;
        } else if (startswith(curr_name, "_lcompilers_") && current_scope) {
            // mangle intrinsic functions
            uint64_t hash = get_hash(current_scope->asr_owner);
            return module_name + curr_name + "_" + std::to_string(hash) + "_" + lcompilers_unique_ID_separate_compilation;
        } else if (global) {
            return ASRUtils::strip_genericprocedure_suffix(curr_name) + "_";
        } else if (parent_function_name.size() > 0) {
            // add parent function name to suffix
            std::string name = module_name + curr_name + "_";
            for (auto &a: parent_function_name) {
                name += a + "_";
            }
            return name + unit_id;
        }
        return module_name + curr_name + "_" + unit_id;
    }

    // The global name of an external procedure can be the name of another
    // symbol of the same scope: in module `m`, the interface body `m_t` and
    // the module procedure `t` both become `m_t_`. The other symbol keeps
    // its name, because other units can link to it, and they may not see
    // the clash: a unit that loads `m` from its modfile and does not use
    // `m_t` drops the interface in the `unused_functions` pass. The external
    // procedure gets the name that it would get without a global name
    // instead. So only the name by which a unit references an external
    // procedure can differ between units, never the name of an entity
    // defined in one of them. A global name is never taken, while a clash
    // of the other names is left as it was.
    void keep_names_of_other_symbols(SymbolTable *symtab) {
        std::unordered_set<std::string> names;
        std::vector<ASR::symbol_t*> globals;
        for (auto &a: symtab->get_scope()) {
            if (global_symbols.find(a.second) != global_symbols.end()) {
                globals.push_back(a.second);
            } else {
                auto it = sym_to_renamed.find(a.second);
                names.insert(it == sym_to_renamed.end() ? a.first : it->second);
            }
        }
        // A procedure that gets its other name takes that name, which can be
        // the global name of a further procedure
        bool changed = true;
        while (changed) {
            changed = false;
            for (size_t i = 0; i < globals.size(); ) {
                std::string &new_name = sym_to_renamed[globals[i]];
                if (names.find(new_name) != names.end()) {
                    new_name = global_symbols[globals[i]];
                    names.insert(new_name);
                    globals.erase(globals.begin() + i);
                    changed = true;
                } else {
                    i++;
                }
            }
        }
        std::unordered_set<std::string> global_names;
        for (ASR::symbol_t *sym: globals) {
            [[maybe_unused]] bool inserted
                = global_names.insert(sym_to_renamed[sym]).second;
            LCOMPILERS_ASSERT(inserted);
        }
    }

    // With `--mangle=underscore-ext`, the name by which other units define an
    // external procedure can be the name of another symbol of the scope that
    // declares its interface: in the function `f_` that references the
    // external function `f`, both `f` and the result variable are `f_`. The
    // external name is fixed, while a local symbol of a program, a procedure
    // or a BLOCK is not visible to other units, so the local symbol gets
    // another name.
    void rename_locals_with_external_names(SymbolTable *symtab) {
        if (!mangle_underscore_external) return;
        std::unordered_map<std::string, ASR::symbol_t*> external_names;
        std::unordered_set<std::string> names;
        std::vector<ASR::symbol_t*> locals;
        for (auto &a: symtab->get_scope()) {
            auto it = sym_to_renamed.find(a.second);
            const std::string &name =
                it == sym_to_renamed.end() ? a.first : it->second;
            names.insert(a.first);
            names.insert(name);
            if (underscore_external_symbols.count(a.second) > 0) {
                external_names[name] = a.second;
            } else {
                locals.push_back(a.second);
            }
        }
        for (ASR::symbol_t *sym: locals) {
            auto it = sym_to_renamed.find(sym);
            std::string name = it == sym_to_renamed.end()
                ? ASRUtils::symbol_name(sym) : it->second;
            auto external = external_names.find(name);
            if (external == external_names.end()) continue;
            displaced_locals[sym] = external->second;
            do {
                name += "_local";
            } while (!names.insert(name).second);
            if (ASR::is_a<ASR::Function_t>(*sym)) {
                // The binding label of a BIND(C) interface is its old name
                ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(sym);
                ASR::FunctionType_t *f_type = ASRUtils::get_FunctionType(*f);
                if (f_type->m_abi == ASR::abiType::BindC
                        && f_type->m_bindc_name == nullptr) {
                    f_type->m_bindc_name = f->m_name;
                }
            }
            sym_to_renamed[sym] = name;
        }
    }

    void visit_Namelist(const ASR::Namelist_t &x) {
        namelists.push_back(&x);
    }

    // The names of a namelist group and of its objects are part of the input
    // and the output, and are taken from the symbols, so these symbols cannot
    // be renamed. Reports each one that would be, and returns whether there
    // is any.
    bool report_displaced_namelist_names(diag::Diagnostics *diagnostics) {
        bool found = false;
        auto check = [&](ASR::symbol_t *sym, const std::string &kind) {
            auto it = displaced_locals.find(sym);
            if (it == displaced_locals.end()) return;
            found = true;
            std::string name = ASRUtils::symbol_name(sym);
            std::string msg = "the " + kind + " '" + name + "' has the same "
                "name as the external procedure '"
                + std::string(ASRUtils::symbol_name(it->second))
                + "' with --mangle=underscore-ext";
            if (diagnostics == nullptr) {
                throw LCompilersException(msg);
            }
            diagnostics->message_label(msg, {sym->base.loc},
                "its name is used in namelist input and output, so it cannot "
                "be renamed", diag::Level::Error, diag::Stage::ASRPass);
        };
        for (const ASR::Namelist_t *group: namelists) {
            check((ASR::symbol_t*)group, "namelist group");
            for (size_t i = 0; i < group->n_var_list; i++) {
                check(group->m_var_list[i], "namelist object");
            }
        }
        return found;
    }

    void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
        ASR::TranslationUnit_t& xx = const_cast<ASR::TranslationUnit_t&>(x);
        current_scope = xx.m_symtab;
        std::unordered_map<ASR::symbol_t*, std::string> tmp_scope;
        for (auto &a : xx.m_symtab->get_scope()) {
            visit_symbol(*a.second);
        }
        keep_names_of_other_symbols(xx.m_symtab);
    }

    void visit_Program(const ASR::Program_t &x) {
        SymbolTable *current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        for (auto &a : x.m_symtab->get_scope()) {
            visit_symbol(*a.second);
        }
        keep_names_of_other_symbols(x.m_symtab);
        rename_locals_with_external_names(x.m_symtab);
        current_scope = current_scope_copy;
    }

    void visit_Module(const ASR::Module_t &x) {
        SymbolTable *current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
        bool should_mangle_copy = should_mangle;
        std::string mod_name_copy = module_name;
        std::string mangled_mod_name = ASRUtils::mangle_module_name(x.m_name);
        module_name = mangled_mod_name + "_";
        if (all_symbols_mangling || module_name_mangling || should_mangle) {
            sym_to_renamed[sym] = update_name(mangled_mod_name);
        } else if ( intrinsic_module_name_mangling && x.m_intrinsic ) {
            sym_to_renamed[sym] = update_name(mangled_mod_name, false, true);
        }
        if ((global_symbols_mangling && startswith(x.m_name, "_global_symbols"))) {
            should_mangle = true;
        }
        for (auto &a : x.m_symtab->get_scope()) {
            if ( intrinsic_module_name_mangling && startswith(x.m_name, "lfortran_intrinsic") ) {
                // mangle functions / variables declared inside intrinsic modules
                ASR::symbol_t *sym = a.second;
                if (sym_to_renamed.find(sym) == sym_to_renamed.end()) {
                    sym_to_renamed[sym] = update_name(
                        ASRUtils::symbol_name(sym), false, true);
                }
            }
            visit_symbol(*a.second);
        }
        keep_names_of_other_symbols(x.m_symtab);
        should_mangle = should_mangle_copy;
        module_name = mod_name_copy;
        current_scope = current_scope_copy;
    }

    bool is_nested_function(ASR::symbol_t *sym) {
        if (ASR::is_a<ASR::Function_t>(*sym)) {
            ASR::Function_t* f = ASR::down_cast<ASR::Function_t>(sym);
            ASR::ttype_t* f_signature= f->m_function_signature;
            ASR::FunctionType_t *f_type = ASR::down_cast<ASR::FunctionType_t>(f_signature);
            if (f_type->m_abi == ASR::abiType::BindC
                    && ASRUtils::is_declaration_deftype(f_type->m_deftype)) {
                // this is an interface or a bare implicit-interface external
                return false;
            }
            return true;
        } else {
            return false;
        }
    }

    void visit_Function(const ASR::Function_t &x) {
        SymbolTable *current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        ASR::FunctionType_t *f_type = ASRUtils::get_FunctionType(x);
        if (bindc_mangling || f_type->m_abi != ASR::abiType::BindC) {
            ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
            if (all_symbols_mangling || should_mangle) {
                std::string saved_module_name = module_name;
                ASR::symbol_t *owner = ASRUtils::get_asr_owner(sym);
                if (owner && ASR::is_a<ASR::Module_t>(*owner) &&
                        f_type->m_module &&
                        f_type->m_deftype == ASR::deftypeType::Implementation) {
                    ASR::Module_t *mod = ASR::down_cast<ASR::Module_t>(owner);
                    if (mod->m_parent_module) {
                        ASR::Function_t *declared = declared_module_interface(
                            mod->m_symtab->parent, mod->m_parent_module, x.m_name);
                        if (declared != nullptr) {
                            ASR::Module_t *declaring_mod =
                                ASRUtils::get_sym_module(&declared->base);
                            if (declaring_mod != nullptr) {
                                // Name a separate module procedure implementation
                                // after the ancestor module/submodule that declared
                                // its interface so callers and definition agree.
                                module_name = ASRUtils::mangle_module_name(
                                    declaring_mod->m_name) + "_";
                            }
                        }
                    }
                }
                sym_to_renamed[sym] = update_name(x.m_name);
                module_name = saved_module_name;
            }
            if ( fortran_mangling ) {
                if ( sym_to_renamed.find(sym) != sym_to_renamed.end()
                        && startswith(sym_to_renamed[sym], "_") ) {
                    sym_to_renamed[sym] = current_scope->parent->get_unique_name(
                        "f" + sym_to_renamed[sym], false);
                } else if ( startswith(x.m_name, "_") ) {
                    sym_to_renamed[sym] = current_scope->parent->get_unique_name(
                        "f" + std::string(x.m_name), false);
                }
            }
            if ( c_mangling ) {
                ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
                mangle_c(sym , std::string(x.m_name));
            }
        }
        if (startswith(x.m_name, "_lcompilers_") || startswith(x.m_name, "__lcompilers")) {
            ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
            ASR::symbol_t *owner = ASRUtils::get_asr_owner(sym);
            if (owner && ASR::is_a<ASR::Module_t>(*owner)) {
                ASR::Module_t *mod = ASR::down_cast<ASR::Module_t>(owner);
                if (intrinsic_symbols_mangling &&
                        (!mod->m_loaded_from_mod
                        || f_type->m_abi == ASR::abiType::ExternalUndefined)) {
                    // A procedure of a module that is compiled in this unit, or
                    // one that a loaded module defines in another unit (such as
                    // the getter of a module variable that bounds an array), is
                    // named by its module like any module procedure, so that all
                    // units agree on its name. A procedure that a pass adds here
                    // to a loaded module is defined in every unit that adds it,
                    // so it keeps the ID of the unit.
                    sym_to_renamed[sym] = module_name + x.m_name;
                } else if (mod->m_loaded_from_mod && mod->m_host_only_object &&
                        f_type->m_abi == ASR::abiType::ExternalUndefined) {
                    // The loaded module was compiled separately (with
                    // intrinsic_symbols_mangling enabled), so its own
                    // `_lcompilers_*` helpers are defined under `module_name + x.m_name`.
                    sym_to_renamed[sym] = module_name + x.m_name;
                } else if (intrinsic_symbols_mangling) {
                    sym_to_renamed[sym] = update_name(x.m_name, false, true);
                }
            } else if (intrinsic_symbols_mangling) {
                sym_to_renamed[sym] = update_name(x.m_name, false, true);
            }
        }
        if (mangle_underscore_external) {
            // A global procedure is defined under the same name by which an
            // external procedure interface references it, so that units
            // compiled with this option link with each other and with
            // GFortran's objects. Internal and module procedures are not
            // global and keep their names. Like GFortran, exactly one
            // underscore is appended, also to a name that already ends in
            // one, so that `f` and `f_` stay distinct (`f_` and `f__`).
            // A BIND(C) binding label (no NAME=, or a non-blank NAME=) is a
            // C name, not a Fortran external symbol, so it is not mangled.
            // A blank NAME= has no binding label and stays eligible.
            bool global_definition = !ASRUtils::is_declaration_deftype(f_type->m_deftype)
                && f_type->m_abi == ASR::abiType::Source
                && x.m_access != ASR::accessType::Private
                && ASRUtils::is_tu_scope(x.m_symtab->parent);
            bool has_binding_label = f_type->m_abi == ASR::abiType::BindC
                && !(f_type->m_bindc_name && f_type->m_bindc_name[0] == '\0');
            if (!has_binding_label
                    && (ASRUtils::is_external_procedure_interface(f_type)
                        || global_definition)) {
                std::string name = ASRUtils::strip_genericprocedure_suffix(x.m_name);
                bool has_reserved_prefix = (startswith(name, "_lfortran") ||
                                            startswith(name, "_lpython") ||
                                            startswith(name, "_lcompilers"));
                if (!has_reserved_prefix && !name.empty()) {
                    ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
                    sym_to_renamed[sym] = name + "_";
                    underscore_external_symbols.insert(sym);
                }
            }
        }
        if ((all_symbols_mangling || should_mangle)
                && ASRUtils::is_external_procedure_interface(f_type)
                && f_type->m_abi != ASR::abiType::BindC) {
            // An interface of an external procedure (an interface body, an
            // `external` statement or an implicit interface) refers to a
            // global procedure, so it is named like the global procedure
            // itself, unless another option gave it a name. The same holds
            // for the interface of a dummy procedure and an abstract
            // interface, whose names are not linked.
            ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
            auto it = sym_to_renamed.find(sym);
            std::string local_name = update_name(x.m_name);
            if (it != sym_to_renamed.end() && it->second == local_name) {
                global_symbols[sym] = local_name;
                it->second = update_name(x.m_name, true);
            }
        }
        for (auto &a : x.m_symtab->get_scope()) {
            bool nested_function = is_nested_function(a.second);
            if (nested_function) {
                parent_function_name.push_back(x.m_name);
            }
            visit_symbol(*a.second);
            if (nested_function) {
                parent_function_name.pop_back();
            }
        }
        keep_names_of_other_symbols(x.m_symtab);
        rename_locals_with_external_names(x.m_symtab);
        current_scope = current_scope_copy;
    }

    template <typename T>
    void visit_symbols_1(T &x) {
        ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
        // Direct non-type members of a Struct (components, generic bindings,
        // operator bindings) are scoped to Struct::m_symtab and are not linker
        // symbols. Keep them unprefixed like StructMethodDeclaration so
        // renamed members cannot collide with unrenamed bindings in the same
        // Struct::m_symtab.
        ASR::symbol_t *owner = ASRUtils::get_asr_owner(sym);
        bool in_struct = owner && ASR::is_a<ASR::Struct_t>(*owner);
        if (!in_struct && (all_symbols_mangling || should_mangle)) {
            sym_to_renamed[sym] = update_name(x.m_name);
        }
        if ( fortran_mangling ) {
            if ( sym_to_renamed.find(sym) != sym_to_renamed.end()
                    && startswith(sym_to_renamed[sym], "_") ) {
                sym_to_renamed[sym] = current_scope->get_unique_name("v" +
                    sym_to_renamed[sym], false);
            } else if ( startswith(x.m_name, "_") ) {
                sym_to_renamed[sym] = current_scope->get_unique_name("v" +
                    std::string(x.m_name), false);
            }
        }
        if ( c_mangling ) {
            mangle_c(sym , std::string(x.m_name));
        }
    }

    void visit_GenericProcedure(const ASR::GenericProcedure_t &x) {
        visit_symbols_1(x);
    }

    void visit_CustomOperator(const ASR::CustomOperator_t &x) {
        visit_symbols_1(x);
    }

    void visit_ExternalSymbol(const ASR::ExternalSymbol_t &x) {
        visit_symbols_1(x);
    }

    void visit_Variable(const ASR::Variable_t &x) {
        visit_symbols_1(x);
        if (c_module_variable_mangling && x.m_abi != ASR::abiType::BindC &&
                ASRUtils::get_common_block(&x) == nullptr) {
            ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
            ASR::symbol_t *owner = ASRUtils::get_asr_owner(sym);
            if (owner && ASR::is_a<ASR::Module_t>(*owner)) {
                std::string module_name = ASRUtils::mangle_module_name(
                    ASRUtils::symbol_name(owner));
                // Stable across translation units; the module-name length
                // disambiguates underscore-separated module/member pairs.
                sym_to_renamed[sym] = "_lfortran_c_module_" +
                    std::to_string(module_name.size()) + "_" +
                    module_name + "_" + x.m_name;
            }
        }
    }

    template <typename T>
    void visit_symbols_2(T &x) {
        if (bindc_mangling || x.m_abi != ASR::abiType::BindC) {
            if (all_symbols_mangling || should_mangle) {
                ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
                sym_to_renamed[sym] = update_name(x.m_name);
            }
        }
        if ( c_mangling ) {
            ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
            mangle_c(sym , std::string(x.m_name));
        }
        SymbolTable *current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
        }
        keep_names_of_other_symbols(x.m_symtab);
        current_scope = current_scope_copy;
    }

    void visit_Struct(const ASR::Struct_t &x) {
        visit_symbols_2(x);
    }

    void visit_Enum(const ASR::Enum_t &x) {
        visit_symbols_2(x);
    }

    void visit_Union(const ASR::Union_t &x) {
        visit_symbols_2(x);
    }

    // A binding name is not a linker symbol: a binding of an extension type
    // overrides the binding of the same name of its parent type, which can
    // be declared in another module. So it does not get the module prefix of
    // `update_name`, only the procedure that it is bound to is renamed.
    void visit_StructMethodDeclaration(const ASR::StructMethodDeclaration_t &x) {
        if (c_mangling ) {
            ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
            mangle_c(sym , std::string(x.m_name));
        }
    }

    template <typename T>
    void visit_symbols_3(T &x) {
        if (all_symbols_mangling || should_mangle) {
            ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
            sym_to_renamed[sym] = update_name(x.m_name);
        }
        if ( c_mangling ) {
            ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
            mangle_c(sym , std::string(x.m_name));
        }
        SymbolTable *current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
        }
        keep_names_of_other_symbols(x.m_symtab);
        rename_locals_with_external_names(x.m_symtab);
        current_scope = current_scope_copy;
    }

    void visit_AssociateBlock(const ASR::AssociateBlock_t &x) {
        visit_symbols_3(x);
    }

    void visit_Block(const ASR::Block_t &x) {
        visit_symbols_3(x);
    }

    void visit_Requirement(const ASR::Requirement_t &x) {
        visit_symbols_3(x);
    }

    void visit_Template(const ASR::Template_t &x) {
        visit_symbols_3(x);
    }

};


class GpuSymbolRenameVisitor:
        public ASR::BaseWalkVisitor<GpuSymbolRenameVisitor> {
    std::map<SymbolTable*, std::set<std::string>> allocated;
    std::set<ASR::symbol_t*> collected;
    bool metal;

    void collect(ASR::symbol_t *symbol) {
        symbol = ASRUtils::symbol_get_past_external(symbol);
        if (!symbol || !collected.insert(symbol).second) return;
        if (ASR::is_a<ASR::Variable_t>(*symbol)) {
            auto *var = ASR::down_cast<ASR::Variable_t>(symbol);
            if (var->m_type_declaration) collect(var->m_type_declaration);
        } else if (ASR::is_a<ASR::Struct_t>(*symbol)) {
            auto *type = ASR::down_cast<ASR::Struct_t>(symbol);
            if (type->m_parent) collect(type->m_parent);
            for (auto &item : type->m_symtab->get_scope()) {
                collect(item.second);
            }
        } else {
            return;
        }
        if (!metal && !is_cpp_keyword(ASRUtils::symbol_name(symbol))) return;
        SymbolTable *scope = ASRUtils::symbol_parent_symtab(symbol);
        std::string base = std::string(ASRUtils::symbol_name(symbol)) + "_gpu";
        std::string name = scope->get_unique_name(base, false);
        for (size_t i = 1; !allocated[scope].insert(name).second; i++) {
            name = scope->get_unique_name(base + std::to_string(i), false);
        }
        sym_to_renamed[symbol] = name;
    }

public:
    std::unordered_map<ASR::symbol_t*, std::string> sym_to_renamed;

    explicit GpuSymbolRenameVisitor(bool metal) : metal(metal) {}

    void visit_Function(const ASR::Function_t &x) {
        if (ASRUtils::runs_on_device(x)) {
            std::vector<SymbolTable*> scopes;
            gpu_routine_scopes(x.m_symtab, scopes);
            for (SymbolTable *scope : scopes) {
                for (auto &item : scope->get_scope()) {
                    collect(item.second);
                }
            }
        }
        ASR::BaseWalkVisitor<GpuSymbolRenameVisitor>::visit_Function(x);
    }
};


class UniqueSymbolVisitor: public ASR::BaseWalkVisitor<UniqueSymbolVisitor> {
    private:

    Allocator& al;

    public:
    std::unordered_map<ASR::symbol_t*, std::string>& sym_to_new_name;
    std::unordered_map<ASR::symbol_t*, std::string> original_names;
    const std::map<std::string, ASR::symbol_t*> *current_scope = nullptr;

    UniqueSymbolVisitor(Allocator& al_,
    std::unordered_map<ASR::symbol_t*, std::string> &sn) : al(al_), sym_to_new_name(sn) {
        for (auto &entry : sn) {
            original_names[entry.first] = ASRUtils::symbol_name(entry.first);
        }
    }

    void rename_names(char **&names, size_t n_names) {
        Vec<char*> renamed;
        renamed.reserve(al, n_names);
        bool changed = false;
        for (size_t i = 0; i < n_names; i++) {
            char *name = names[i];
            auto symbol = current_scope->find(name);
            if (symbol != current_scope->end()) {
                auto replacement = sym_to_new_name.find(symbol->second);
                if (replacement != sym_to_new_name.end()) {
                    name = s2c(al, replacement->second);
                    changed = true;
                }
            }
            renamed.push_back(al, name);
        }
        // Duplicated symbols can share these lists, but their scopes need not
        // allocate the same replacement names.
        if (changed) names = renamed.p;
    }

    // Renames the captured symbols of `symtab`, whose original contents are
    // in `current_scope`. All old names are erased before any new name is
    // added, because a new name can be the old name of another symbol of the
    // same scope (`x` becomes `x_` while `x_` becomes `x__`).
    void rename_symbols(SymbolTable *symtab) {
        std::vector<std::pair<std::string, ASR::symbol_t*>> renamed;
        for (auto &a: *current_scope) {
            if (sym_to_new_name.find(a.second) != sym_to_new_name.end()) {
                renamed.emplace_back(a.first, a.second);
            }
        }
        for (auto &p: renamed) {
            symtab->erase_symbol(p.first);
        }
        for (auto &p: renamed) {
            const std::string &new_name = sym_to_new_name[p.second];
            if (symtab->get_symbol(new_name) == nullptr) {
                symtab->add_symbol(new_name, p.second);
            }
        }
    }


    void rename_global_init(char *&global_init) {
        if (global_init == nullptr) return;
        auto symbol = current_scope->find(global_init);
        if (symbol != current_scope->end()) {
            auto replacement = sym_to_new_name.find(symbol->second);
            if (replacement != sym_to_new_name.end()) {
                global_init = s2c(al, replacement->second);
            }
        }
    }

    void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
        ASR::TranslationUnit_t& xx = const_cast<ASR::TranslationUnit_t&>(x);
        const std::map<std::string, ASR::symbol_t*> *current_scope_copy = current_scope;
        current_scope = &x.m_symtab->get_scope();
        for (auto &a : xx.m_symtab->get_scope()) {
            visit_symbol(*a.second);
        }
        rename_global_init(xx.m_global_init);
        rename_symbols(xx.m_symtab);
        current_scope = current_scope_copy;
    }

    template <typename T>
    void update_symbols_1(const T &x) {
        T& xx = const_cast<T&>(x);
        const std::map<std::string, ASR::symbol_t*> *current_scope_copy = current_scope;
        ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
        if (sym_to_new_name.find(sym) != sym_to_new_name.end()) {
            xx.m_name = s2c(al, sym_to_new_name[sym]);
        }
        rename_names(xx.m_dependencies, xx.n_dependencies);
        current_scope = &x.m_symtab->get_scope();
        for (auto &a : x.m_symtab->get_scope()) {
                visit_symbol(*a.second);
        }
        if constexpr (std::is_same_v<T, ASR::Program_t>
                || std::is_same_v<T, ASR::Module_t>) {
            rename_global_init(xx.m_global_init);
        }
        rename_symbols(xx.m_symtab);
        current_scope = current_scope_copy;
    }

    void visit_Program(const ASR::Program_t &x) {
        update_symbols_1(x);
    }

    void visit_Module(const ASR::Module_t &x) {
        ASR::Module_t &xx = const_cast<ASR::Module_t&>(x);
        if (xx.m_parent_module != nullptr && current_scope != nullptr) {
            auto it = current_scope->find(xx.m_parent_module);
            if (it != current_scope->end()) {
                auto rep = sym_to_new_name.find(it->second);
                if (rep != sym_to_new_name.end()) {
                    xx.m_parent_module = s2c(al, rep->second);
                }
            }
        }
        update_symbols_1(x);
    }

    void visit_Function(const ASR::Function_t &x) {
        update_symbols_1(x);
    }

    void visit_GenericProcedure(const ASR::GenericProcedure_t &x) {
        ASR::GenericProcedure_t& xx = const_cast<ASR::GenericProcedure_t&>(x);
        ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
        if (sym_to_new_name.find(sym) != sym_to_new_name.end()) {
            xx.m_name = s2c(al, sym_to_new_name[sym]);
        }
    }

    void visit_CustomOperator(const ASR::CustomOperator_t &x) {
        ASR::CustomOperator_t& xx = const_cast<ASR::CustomOperator_t&>(x);
        ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
        if (sym_to_new_name.find(sym) != sym_to_new_name.end()) {
            xx.m_name = s2c(al, sym_to_new_name[sym]);
        }
    }

    void visit_ExternalSymbol(const ASR::ExternalSymbol_t &x) {
        ASR::ExternalSymbol_t& xx = const_cast<ASR::ExternalSymbol_t&>(x);
        ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
        if (sym_to_new_name.find(sym) != sym_to_new_name.end()) {
            xx.m_name = s2c(al, sym_to_new_name[sym]);
        }
        SymbolTable* s = ASRUtils::symbol_parent_symtab(x.m_external);
        ASR::symbol_t *asr_owner = ASR::down_cast<ASR::symbol_t>(s->asr_owner);
        if (sym_to_new_name.find(x.m_external) != sym_to_new_name.end()) {
            xx.m_original_name = s2c(al, sym_to_new_name[x.m_external]);
        }
        if (x.n_scope_names > 0) {
            // Walk up to the enclosing Module or Program that m_module_name
            // refers to, and update m_scope_names for any renamed intermediate
            // scopes along the path.
            std::vector<ASR::symbol_t*> chain;
            SymbolTable *cur = s;
            while (cur && cur->asr_owner && ASR::is_a<ASR::symbol_t>(*cur->asr_owner)) {
                ASR::symbol_t *owner_sym = ASR::down_cast<ASR::symbol_t>(cur->asr_owner);
                chain.push_back(owner_sym);
                if (ASR::is_a<ASR::Module_t>(*owner_sym) || ASR::is_a<ASR::Program_t>(*owner_sym)) {
                    break;
                }
                cur = cur->parent;
            }
            if (!chain.empty()) {
                ASR::symbol_t *top = chain.back();
                if (sym_to_new_name.find(top) != sym_to_new_name.end()) {
                    xx.m_module_name = s2c(al, sym_to_new_name[top]);
                }
                // Intermediate scopes are in reverse order of chain[0..chain.size()-2]
                if (chain.size() >= 2 && chain.size() - 1 == x.n_scope_names) {
                    Vec<char*> renamed_scopes;
                    renamed_scopes.reserve(al, x.n_scope_names);
                    bool changed = false;
                    for (size_t i = 0; i < x.n_scope_names; i++) {
                        char *scope_name = x.m_scope_names[i];
                        ASR::symbol_t *mid = chain[chain.size() - 2 - i];
                        auto it = sym_to_new_name.find(mid);
                        if (it != sym_to_new_name.end()) {
                            scope_name = s2c(al, it->second);
                            changed = true;
                        }
                        renamed_scopes.push_back(al, scope_name);
                    }
                    if (changed) {
                        xx.m_scope_names = renamed_scopes.p;
                    }
                }
            }
        } else {
            ASR::symbol_t *struct_parent = ASR::is_a<ASR::Struct_t>(*asr_owner)
                ? ASRUtils::get_asr_owner(asr_owner) : nullptr;
            if (struct_parent && ASR::is_a<ASR::Module_t>(*struct_parent) &&
                    original_names.find(struct_parent) != original_names.end() &&
                    original_names[struct_parent] == x.m_module_name) {
                xx.m_module_name = s2c(al, sym_to_new_name[struct_parent]);
            } else if (sym_to_new_name.find(asr_owner) != sym_to_new_name.end()) {
                xx.m_module_name = s2c(al, sym_to_new_name[asr_owner]);
            }
        }
    }

    template <typename T>
    void update_symbols_2(const T &x) {
        T& xx = const_cast<T&>(x);
        ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
        if (sym_to_new_name.find(sym) != sym_to_new_name.end()) {
            xx.m_name = s2c(al, sym_to_new_name[sym]);
        }
        const std::map<std::string, ASR::symbol_t*> *current_scope_copy = current_scope;
        rename_names(xx.m_dependencies, xx.n_dependencies);
        current_scope = &x.m_symtab->get_scope();
        rename_names(xx.m_members, xx.n_members);
        for (auto &a : x.m_symtab->get_scope()) {
            visit_symbol(*a.second);
        }
        rename_symbols(xx.m_symtab);
        current_scope = current_scope_copy;
    }

    void visit_Struct(const ASR::Struct_t &x) {
        update_symbols_2(x);
    }

    void visit_Enum(const ASR::Enum_t &x) {
        update_symbols_2(x);
    }

    void visit_Union(const ASR::Union_t &x) {
        update_symbols_2(x);
    }

    void visit_Variable(const ASR::Variable_t &x) {
        ASR::Variable_t& xx = const_cast<ASR::Variable_t&>(x);
        ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
        if (sym_to_new_name.find(sym) != sym_to_new_name.end()) {
            xx.m_name = s2c(al, sym_to_new_name[sym]);
        }
        rename_names(xx.m_dependencies, xx.n_dependencies);
    }

    void visit_StructMethodDeclaration(const ASR::StructMethodDeclaration_t &x) {
        ASR::StructMethodDeclaration_t& xx = const_cast<ASR::StructMethodDeclaration_t&>(x);
        ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
        if (sym_to_new_name.find(sym) != sym_to_new_name.end()) {
            xx.m_name = s2c(al, sym_to_new_name[sym]);
        }
        ASR::symbol_t *proc = ASRUtils::symbol_get_past_external(x.m_proc);
        if (x.m_self_argument && ASR::is_a<ASR::Function_t>(*proc)) {
            auto *fn = ASR::down_cast<ASR::Function_t>(proc);
            for (size_t i = 0; i < fn->n_args; i++) {
                ASR::symbol_t *arg = ASR::down_cast<ASR::Var_t>(
                    fn->m_args[i])->m_v;
                auto name = original_names.find(arg);
                // The procedure may already have been visited and renamed.
                if (name != original_names.end() &&
                        name->second == x.m_self_argument) {
                    xx.m_self_argument = s2c(al, sym_to_new_name.at(arg));
                    break;
                }
            }
        }
    }

    template <typename T>
    void update_symbols_3(const T &x) {
        T& xx = const_cast<T&>(x);
        ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>((ASR::asr_t*)&x);
        if (sym_to_new_name.find(sym) != sym_to_new_name.end()) {
            xx.m_name = s2c(al, sym_to_new_name[sym]);
        }
        const std::map<std::string, ASR::symbol_t*> *current_scope_copy = current_scope;
        current_scope = &x.m_symtab->get_scope();
        for (auto &a : x.m_symtab->get_scope()) {
            visit_symbol(*a.second);
        }
        rename_symbols(xx.m_symtab);
        current_scope = current_scope_copy;
    }

    void visit_AssociateBlock(const ASR::AssociateBlock_t &x) {
        update_symbols_3(x);
    }

    void visit_Block(const ASR::Block_t &x) {
        update_symbols_3(x);
    }

    void visit_Requirement(const ASR::Requirement_t &x) {
        update_symbols_3(x);
    }

    void visit_Template(const ASR::Template_t &x) {
       update_symbols_3(x);
    }

};


// Symbol-table renaming does not reach ExternalSymbols retained in duplicated
// expressions. Refresh those references only after all defining scopes have
// their final names; leave the expressions' types and wrappers unchanged.
class SymbolReferenceRenameVisitor:
        public ASR::ASRPassBaseWalkVisitor<SymbolReferenceRenameVisitor> {
    Allocator &al;

    void update_reference(ASR::symbol_t *&symbol) {
        if (!symbol || !ASR::is_a<ASR::ExternalSymbol_t>(*symbol)) return;
        auto *external = ASR::down_cast<ASR::ExternalSymbol_t>(symbol);
        visit_ExternalSymbol(*external);
        ASR::symbol_t *local = current_scope->resolve_symbol(external->m_name);
        if (local && ASRUtils::symbol_get_past_external(local) ==
                external->m_external) {
            symbol = local;
        }
    }

public:
    SymbolReferenceRenameVisitor(Allocator &al): al(al) {}

    void visit_ExternalSymbol(const ASR::ExternalSymbol_t &x) {
        auto &xx = const_cast<ASR::ExternalSymbol_t&>(x);
        xx.m_original_name = s2c(al, ASRUtils::symbol_name(x.m_external));
        ASR::symbol_t *owner = ASRUtils::get_asr_owner(x.m_external);
        LCOMPILERS_ASSERT(owner != nullptr);
        if (ASR::is_a<ASR::Struct_t>(*owner)) {
            xx.m_module_name = s2c(al, ASRUtils::symbol_name(owner));
            xx.m_scope_names = nullptr;
            xx.n_scope_names = 0;
            ASRUtils::set_struct_member_owner_path(al, &xx);
        }
    }

    void visit_Variable(const ASR::Variable_t &x) {
        update_reference(const_cast<ASR::Variable_t&>(x).m_type_declaration);
        ASR::ASRPassBaseWalkVisitor<SymbolReferenceRenameVisitor>::visit_Variable(x);
    }

    void visit_Var(const ASR::Var_t &x) {
        update_reference(const_cast<ASR::Var_t&>(x).m_v);
    }

    void visit_StructInstanceMember(const ASR::StructInstanceMember_t &x) {
        update_reference(const_cast<ASR::StructInstanceMember_t&>(x).m_m);
        ASR::ASRPassBaseWalkVisitor<SymbolReferenceRenameVisitor>::visit_StructInstanceMember(x);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        auto &xx = const_cast<ASR::FunctionCall_t&>(x);
        update_reference(xx.m_name);
        update_reference(xx.m_original_name);
        ASR::ASRPassBaseWalkVisitor<SymbolReferenceRenameVisitor>::visit_FunctionCall(x);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        auto &xx = const_cast<ASR::SubroutineCall_t&>(x);
        update_reference(xx.m_name);
        update_reference(xx.m_original_name);
        ASR::ASRPassBaseWalkVisitor<SymbolReferenceRenameVisitor>::visit_SubroutineCall(x);
    }

    void visit_StructConstructor(const ASR::StructConstructor_t &x) {
        update_reference(const_cast<ASR::StructConstructor_t&>(x).m_dt_sym);
        ASR::ASRPassBaseWalkVisitor<SymbolReferenceRenameVisitor>::visit_StructConstructor(x);
    }

    void visit_StructConstant(const ASR::StructConstant_t &x) {
        update_reference(const_cast<ASR::StructConstant_t&>(x).m_dt_sym);
        ASR::ASRPassBaseWalkVisitor<SymbolReferenceRenameVisitor>::visit_StructConstant(x);
    }
};


void pass_unique_symbols(Allocator &al, ASR::TranslationUnit_t &unit,
    const LCompilers::PassOptions& pass_options) {
    /*
     * Ordinary symbol mangling applies with the following options:
     * MANGLING_OPTION="--all-mangling"
     * MANGLING_OPTION="--module-mangling"
     * MANGLING_OPTION="--global-mangling"
     * MANGLING_OPTION="--intrinsic-mangling"
     * COMPILER_SPECIFIC_OPTION="--separate-compilation" // LFortran
     * COMPILER_SPECIFIC_OPTION="--separate-compilation" // LPython
     * Usage:
     *    `$MANGLING_OPTION $COMPILER_SPECIFIC_OPTION`
     * The following are used by LFortran, Usage:
     *    `$MANGLING_OPTIONS --mangle-underscore [$COMPILER_SPECIFIC_OPTION]`
     *    * `--apply-fortran-mangling [$MANGLING_OPTION] [$COMPILER_SPECIFIC_OPTION]`
     */
    bool any_present = (pass_options.intrinsic_module_name_mangling || pass_options.module_name_mangling || pass_options.global_symbols_mangling ||
                    pass_options.intrinsic_symbols_mangling || pass_options.all_symbols_mangling ||
                    pass_options.bindc_mangling || pass_options.fortran_mangling ||
                    pass_options.mangle_underscore_external);
    if (pass_options.mangle_underscore) {
        lcompilers_unique_ID_separate_compilation = "";
    }
    bool has_separately_compiled_module = false;
    for (auto &item : unit.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Module_t>(*item.second)) {
            ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(item.second);
            if (m->m_loaded_from_mod && m->m_host_only_object) {
                has_separately_compiled_module = true;
                break;
            }
        }
    }
    // GPU data renaming must not enable otherwise ineligible global mangling:
    // kernel lookup strings have already been lowered before this pass.
    bool mangle_symbols = pass_options.c_mangling ||
        pass_options.c_module_variable_mangling ||
        has_separately_compiled_module || (any_present &&
        (pass_options.mangle_underscore || pass_options.fortran_mangling ||
         pass_options.mangle_underscore_external ||
         !lcompilers_unique_ID_separate_compilation.empty()));
    if (!mangle_symbols && !pass_options.gpu_offload_metal
            && !pass_options.gpu_offload_cuda) {
        return;
    }
    if (mangle_symbols) {
        SymbolRenameVisitor v(pass_options.intrinsic_module_name_mangling,
                pass_options.module_name_mangling,
                pass_options.global_symbols_mangling,
                pass_options.intrinsic_symbols_mangling,
                pass_options.all_symbols_mangling,
                pass_options.bindc_mangling,
                pass_options.fortran_mangling,
                pass_options.c_mangling,
                pass_options.c_module_variable_mangling,
                pass_options.mangle_underscore_external);
        v.visit_TranslationUnit(unit);
        if (v.report_displaced_namelist_names(pass_options.diagnostics)) {
            return;
        }
        UniqueSymbolVisitor u(al, v.sym_to_renamed);
        u.visit_TranslationUnit(unit);
    }
    if (pass_options.gpu_offload_metal || pass_options.gpu_offload_cuda) {
        // Allocate target-safe data names by symbol in its defining scope.
        // Procedure names stay intact: kernel lookup strings are already
        // lowered, and device helpers have their own emission names.
        GpuSymbolRenameVisitor gpu(pass_options.gpu_offload_metal);
        gpu.visit_TranslationUnit(unit);
        UniqueSymbolVisitor rename_gpu(al, gpu.sym_to_renamed);
        rename_gpu.visit_TranslationUnit(unit);
        SymbolReferenceRenameVisitor references(al);
        references.visit_TranslationUnit(unit);
    }
    PassUtils::UpdateDependenciesVisitor x(al);
    x.visit_TranslationUnit(unit);
}


} // namespace LCompilers
