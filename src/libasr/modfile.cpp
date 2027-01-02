#include <algorithm>
#include <set>
#include <string>
#include <unordered_set>
#include <utility>
#include <vector>

#include <libasr/config.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/asr_serialization_visitor.h>
#include <libasr/modfile.h>
#include <libasr/serialization.h>
#include <libasr/string_utils.h>
#include <libasr/bwriter.h>

namespace LCompilers {

const std::string lfortran_modfile_type_string = "LCompilers Modfile";
const std::string lcompilers_asr_object_type_string = "LCompilers Monolithic ASR Object";
constexpr uint32_t lcompilers_asr_object_format_version = 2;

// The INCLUDE files of `file`, recursively. An INCLUDE file is not
// preprocessed, so only the locations of the prescanner are saved.
template <typename Writer>
void save_includes(Writer &b, const LocationManager::FileLocations &file) {
    b.write_int32(checked_integer_cast<uint32_t>(file.includes.size()));
    for (size_t i = 0; i < file.includes.size(); i++) {
        const LocationManager::FileLocations &include = file.includes[i];
        b.write_int32(file.include_intervals[i]);
        b.write_string(include.in_filename);
        for (const std::vector<uint32_t> *v : {&include.out_start,
                &include.in_start, &include.in_newlines}) {
            b.write_int32(checked_integer_cast<uint32_t>(v->size()));
            for (auto x: *v) {
                b.write_int32(x);
            }
        }
        save_includes(b, include);
    }
}

template <typename Reader>
void load_includes(Reader &b, LocationManager::FileLocations &file) {
    int32_t n_includes = b.read_int32();
    for (int i = 0; i < n_includes; i++) {
        LocationManager::FileLocations include;
        file.include_intervals.push_back(b.read_int32());
        include.in_filename = b.read_string();
        for (std::vector<uint32_t> *v : {&include.out_start,
                &include.in_start, &include.in_newlines}) {
            int32_t n = b.read_int32();
            for (int j = 0; j < n; j++) {
                v->push_back(b.read_int32());
            }
        }
        load_includes(b, include);
        file.includes.push_back(include);
    }
}

inline void save_asr(const ASR::TranslationUnit_t &m, std::string& asr_string, LCompilers::LocationManager lm,
        bool omit_function_bodies = false, uint32_t loc_offset = 0, uint32_t loc_end = 0,
        size_t max_lm_files = 1) {
    #ifdef WITH_LFORTRAN_BINARY_MODFILES
    BinaryWriter b;
#else
    TextWriter b;
#endif
    // Header
    b.write_string(lfortran_modfile_type_string);
    b.write_string(LFORTRAN_VERSION);

    // AST section: Original module source code:
    // Currently empty.
    // Note: in the future we can save here:
    // * A path to the original source code
    // * Hash of the orig source code
    // * AST binary export of it (this AST only changes if the hash changes)

    // ASR section:

    // Export ASR:
    // Currently empty.

    // The LocationManager of the module's own source file(s). lm.files[0] is
    // that file for single-file compilations; the others are the files of the
    // modules this compilation loaded, which their own module files describe.
    size_t n_files = std::min<size_t>(lm.files.size(), max_lm_files);
    b.write_int32(checked_integer_cast<uint32_t>(n_files));
    for (size_t i_file = 0; i_file < n_files; i_file++) {
        const LCompilers::LocationManager::FileLocations &file = lm.files[i_file];
        // std::vector<FileLocations> files;
        b.write_string(file.in_filename);
        b.write_int32(file.current_line);

        // std::vector<uint32_t> out_start
        b.write_int32(checked_integer_cast<uint32_t>(file.out_start.size()));
        for(auto i: file.out_start) {
            b.write_int32(i);
        }

        // std::vector<uint32_t> in_start
        b.write_int32(checked_integer_cast<uint32_t>(file.in_start.size()));
        for(auto i: file.in_start) {
            b.write_int32(i);
        }

        // std::vector<uint32_t> in_newlines
        b.write_int32(checked_integer_cast<uint32_t>(file.in_newlines.size()));
        for(auto i: file.in_newlines) {
            b.write_int32(i);
        }

        // bool preprocessor
        b.write_int32(file.preprocessor);

        // std::vector<uint32_t> out_start0
        b.write_int32(checked_integer_cast<uint32_t>(file.out_start0.size()));
        for(auto i: file.out_start0) {
            b.write_int32(i);
        }

        // std::vector<uint32_t> in_start0
        b.write_int32(checked_integer_cast<uint32_t>(file.in_start0.size()));
        for(auto i: file.in_start0) {
            b.write_int32(i);
        }

        // std::vector<uint32_t> in_size0
        b.write_int32(checked_integer_cast<uint32_t>(file.in_size0.size()));
        for(auto i: file.in_size0) {
            b.write_int32(i);
        }

        // std::vector<uint32_t> interval_type0
        b.write_int32(checked_integer_cast<uint32_t>(file.interval_type0.size()));
        for(auto i: file.interval_type0) {
            b.write_int32(i);
        }

        // std::vector<uint32_t> in_newlines0
        b.write_int32(checked_integer_cast<uint32_t>(file.in_newlines0.size()));
        for(auto i: file.in_newlines0) {
            b.write_int32(i);
        }

        // std::vector<uint32_t> include_intervals, std::vector<FileLocations> includes
        save_includes(b, file);
    }

    // std::vector<uint32_t> file_ends, of the files written above
    size_t n_file_ends = std::min<size_t>(lm.file_ends.size(), n_files);
    b.write_int32(checked_integer_cast<uint32_t>(n_file_ends));
    for (size_t i = 0; i < n_file_ends; i++) {
        b.write_int32(lm.file_ends[i]);
    }

    // Full ASR (or interface-only ASR when omit_function_bodies is set):
    b.write_string(serialize(m, omit_function_bodies, loc_offset, loc_end));

    asr_string = b.get_str();
}

// The save_modfile() and load_modfile() must stay consistent. What is saved
// must be loaded in exactly the same order.

/*
    Saves the module into a binary stream.

    That stream can be saved to a mod file by the caller.
    The sections in the file/stream are saved using write_string(), so they
    can be efficiently read by the loader and ignored if needed.

    Comments below show some possible future improvements to the mod format.
*/
std::string save_modfile(const ASR::TranslationUnit_t &m, LCompilers::LocationManager lm,
        bool omit_function_bodies, uint32_t loc_offset, uint32_t loc_end) {
    LCOMPILERS_ASSERT(m.m_symtab->get_scope().size()== 1);
    for (auto &a : m.m_symtab->get_scope()) {
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Module_t>(*a.second));
        if ((bool&)a) { } // Suppress unused warning in Release mode
    }

    std::string asr_string;
    save_asr(m, asr_string, lm, omit_function_bodies, loc_offset, loc_end);
    return asr_string;
}

std::string save_pycfile(const ASR::TranslationUnit_t &m, LCompilers::LocationManager lm) {
    std::string asr_string;
    save_asr(m, asr_string, lm);
    return asr_string;
}

inline bool load_serialised_asr(const std::string &s, std::string& asr_binary,
                                LCompilers::LocationManager &lm, std::string& error_message) {
    if (s.empty()) {
        error_message = "Modfile is empty";
        return false;
    }
#ifdef WITH_LFORTRAN_BINARY_MODFILES
    BinaryReader b(s);
#else
    TextReader b(s);
#endif
    std::string file_type = b.read_string();
    if (file_type != lfortran_modfile_type_string) {
        error_message = "LCompilers Modfile format not recognized";
        return false;
    }
    std::string version = b.read_string();
    if (version != LFORTRAN_VERSION) {
        error_message = "Incompatible format: LFortran Modfile was generated using version '"
                        + version + "', but current LFortran version is '" + LFORTRAN_VERSION + "'";
        return false;  // Error code for incompatible version
    }
    LCompilers::LocationManager serialized_lm;
    int32_t n_files = b.read_int32();
    std::vector<LCompilers::LocationManager::FileLocations> files;
    for(int i=0; i<n_files; i++) {
        LCompilers::LocationManager::FileLocations file;
        file.in_filename = b.read_string();
        file.current_line = b.read_int32();

        int32_t n_out_start = b.read_int32();
        for(int i=0; i<n_out_start; i++) {
            file.out_start.push_back(b.read_int32());
        }

        int32_t n_in_start = b.read_int32();
        for(int i=0; i<n_in_start; i++) {
            file.in_start.push_back(b.read_int32());
        }

        int32_t n_in_newlines = b.read_int32();
        for(int i=0; i<n_in_newlines; i++) {
            file.in_newlines.push_back(b.read_int32());
        }

        file.preprocessor = b.read_int32();

        int32_t n_out_start0 = b.read_int32();
        for(int i=0; i<n_out_start0; i++) {
            file.out_start0.push_back(b.read_int32());
        }

        int32_t n_in_start0 = b.read_int32();
        for(int i=0; i<n_in_start0; i++) {
            file.in_start0.push_back(b.read_int32());
        }

        int32_t n_in_size0 = b.read_int32();
        for(int i=0; i<n_in_size0; i++) {
            file.in_size0.push_back(b.read_int32());
        }

        int32_t n_interval_type0 = b.read_int32();
        for(int i=0; i<n_interval_type0; i++) {
            file.interval_type0.push_back(b.read_int32());
        }

        int32_t n_in_newlines0 = b.read_int32();
        for(int i=0; i<n_in_newlines0; i++) {
            file.in_newlines0.push_back(b.read_int32());
        }

        load_includes(b, file);

        serialized_lm.files.push_back(file);
    }

    int32_t n_file_ends = b.read_int32();
    for(int i=0; i<n_file_ends; i++) {
        serialized_lm.file_ends.push_back(b.read_int32());
    }

    // Append the serialized location information into the current LocationManager.
    // The serialized LocationManager was built starting at 0, so we shift its
    // output positions by the current global offset while keeping input
    // positions unchanged.
    const uint32_t offset = lm.file_ends.empty() ? 0 : lm.file_ends.back();
    for (size_t i_file = 0; i_file < serialized_lm.files.size(); i_file++) {
        LCompilers::LocationManager::FileLocations adjusted_file = serialized_lm.files[i_file];
        for (size_t i = 0; i < adjusted_file.out_start.size(); i++) {
            adjusted_file.out_start[i] += offset;
        }
        // Note: we do NOT adjust out_start0 because the preprocessor remapping
        // operates on positions that are already file-relative (after the first
        // level of remapping via out_start/in_start).
        lm.files.push_back(std::move(adjusted_file));
        if (i_file < serialized_lm.file_ends.size()) {
            lm.file_ends.push_back(serialized_lm.file_ends[i_file] + offset);
        }
    }

    asr_binary = b.read_string();
    return true;
}

Result<ASR::TranslationUnit_t*, ErrorMessage> load_modfile(Allocator &al, const std::string &s,
        bool load_symtab_id, SymbolTable &symtab, LCompilers::LocationManager &lm) {
    std::string asr_binary;
    std::string error_message;
    if (!load_serialised_asr(s, asr_binary, lm, error_message)) {
        return ErrorMessage(error_message);
    }
    // take offset as second-to-last element of file_ends (the offset
    // before load_serialised_asr pushed its entry). When file_ends
    // has fewer than 2 elements the modfile was loaded into a fresh
    // LocationManager, so the base offset is 0.
    uint32_t offset = lm.file_ends.size() >= 2
        ? lm.file_ends[lm.file_ends.size()-2] : 0;
    ASR::asr_t *asr = deserialize_asr(al, asr_binary, load_symtab_id, symtab, offset);
    ASR::TranslationUnit_t *tu = ASR::down_cast2<ASR::TranslationUnit_t>(asr);
    return tu;
}

Result<ASR::TranslationUnit_t*, ErrorMessage> load_pycfile(Allocator &al, const std::string &s,
        bool load_symtab_id, LCompilers::LocationManager &lm) {
    std::string asr_binary;
    std::string error_message;
    if (!load_serialised_asr(s, asr_binary, lm, error_message)) {
        return ErrorMessage(error_message);
    }
    uint32_t offset = 0;
    ASR::asr_t *asr = deserialize_asr(al, asr_binary, load_symtab_id, offset);

    ASR::TranslationUnit_t *tu = ASR::down_cast2<ASR::TranslationUnit_t>(asr);
    return tu;
}

namespace {

std::string resolve_root_module_name(const ASR::Module_t &m, SymbolTable &tu_symtab) {
    std::string root = m.m_parent_module ? std::string(m.m_parent_module) : std::string(m.m_name);
    const ASR::Module_t *cur = &m;
    std::set<std::string> visited;
    while (cur && cur->m_parent_module != nullptr) {
        std::string pname(cur->m_parent_module);
        root = pname;
        if (!visited.insert(pname).second) break;
        ASR::symbol_t *psym = tu_symtab.get_symbol(pname);
        if (psym && ASR::is_a<ASR::Module_t>(*psym)) {
            cur = ASR::down_cast<ASR::Module_t>(psym);
        } else {
            break;
        }
    }
    return root;
}

// The symbol of the storage: a binding label, or the name with an underscore
std::string common_block_link_name(const ASR::CommonBlock_t &x) {
    return x.m_link_name != nullptr && x.m_link_name[0] != '\0'
        ? std::string(x.m_link_name) : to_lower(x.m_name);
}

class ManifestRefCollector : public ASR::BaseWalkVisitor<ManifestRefCollector> {
public:
    SymbolTable &tu_symtab;
    std::set<std::string> needed_modules;
    std::set<std::string> needed_intrinsic_modules;
    std::set<std::string> needed_globals;
    std::unordered_set<const ASR::symbol_t *> dummy_arg_syms;

    explicit ManifestRefCollector(SymbolTable &tu_symtab_) : tu_symtab(tu_symtab_) {}

    void record_module_ref(const std::string &mod_name) {
        ASR::symbol_t *sym = tu_symtab.get_symbol(mod_name);
        if (!sym || !ASR::is_a<ASR::Module_t>(*sym)) return;
        ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(sym);
        if (ASRUtils::is_header_only_runtime_module(*m)) {
            needed_intrinsic_modules.insert(mod_name);
        } else if (m->m_parent_module != nullptr) {
            needed_modules.insert(resolve_root_module_name(*m, tu_symtab));
        } else {
            needed_modules.insert(mod_name);
        }
    }

    // A reference to an external procedure through its interface body in a used
    // module. The object file of that module has no code for the interface, so
    // it may be missing in the link and cannot be relied on to list the
    // procedure.
    void record_used_interface_ref(ASR::symbol_t *sym) {
        if (sym == nullptr || !ASR::is_a<ASR::ExternalSymbol_t>(*sym)) return;
        ASR::symbol_t *target = ASRUtils::symbol_get_past_external(sym);
        if (target == nullptr || !ASR::is_a<ASR::Function_t>(*target)) return;
        ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(target);
        ASR::FunctionType_t *ft = ASRUtils::get_FunctionType(f);
        // The body of a separate module procedure is in a submodule
        if (ft->m_deftype != ASR::deftypeType::Interface || ft->m_module) return;
        // Only the label: another procedure may have the Fortran name
        if (ft->m_abi == ASR::abiType::BindC && ft->m_bindc_name != nullptr
                && ft->m_bindc_name[0] != '\0') {
            needed_globals.insert(std::string(ft->m_bindc_name));
        } else {
            needed_globals.insert(to_lower(f->m_name));
        }
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        record_used_interface_ref(x.m_name);
        ASR::BaseWalkVisitor<ManifestRefCollector>::visit_SubroutineCall(x);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        record_used_interface_ref(x.m_name);
        ASR::BaseWalkVisitor<ManifestRefCollector>::visit_FunctionCall(x);
    }

    void visit_Var(const ASR::Var_t &x) {
        record_used_interface_ref(x.m_v);
        ASR::BaseWalkVisitor<ManifestRefCollector>::visit_Var(x);
    }

    void visit_StructMethodDeclaration(const ASR::StructMethodDeclaration_t &x) {
        // The interface of a deferred binding is never called
        if (!x.m_is_deferred) record_used_interface_ref(x.m_proc);
        ASR::BaseWalkVisitor<ManifestRefCollector>::visit_StructMethodDeclaration(x);
    }

    void visit_ExternalSymbol(const ASR::ExternalSymbol_t &x) {
        if (x.m_module_name != nullptr) {
            record_module_ref(std::string(x.m_module_name));
        }
    }

    void visit_Function(const ASR::Function_t &x) {
        ASR::FunctionType_t *ft = ASRUtils::get_FunctionType(&x);
        if (ft->m_deftype != ASR::deftypeType::Implementation
                && dummy_arg_syms.find(reinterpret_cast<const ASR::symbol_t *>(&x))
                    == dummy_arg_syms.end()) {
            needed_globals.insert(to_lower(x.m_name));
            if (ft->m_abi == ASR::abiType::BindC
                    && ft->m_bindc_name != nullptr
                    && ft->m_bindc_name[0] != '\0') {
                needed_globals.insert(std::string(ft->m_bindc_name));
            }
        }
        std::vector<const ASR::symbol_t *> added_args;
        for (size_t i = 0; i < x.n_args; i++) {
            if (x.m_args[i] && ASR::is_a<ASR::Var_t>(*x.m_args[i])) {
                const ASR::symbol_t *arg_sym = ASR::down_cast<ASR::Var_t>(x.m_args[i])->m_v;
                if (arg_sym && dummy_arg_syms.insert(arg_sym).second) {
                    added_args.push_back(arg_sym);
                }
            }
        }
        ASR::BaseWalkVisitor<ManifestRefCollector>::visit_Function(x);
        for (const ASR::symbol_t *arg_sym : added_args) {
            dummy_arg_syms.erase(arg_sym);
        }
    }

    void visit_Variable(const ASR::Variable_t &x) {
        if (x.m_abi == ASR::abiType::BindC
                && x.m_storage == ASR::storage_typeType::Default) {
            if (x.m_bindc_name != nullptr && x.m_bindc_name[0] != '\0') {
                needed_globals.insert(std::string(x.m_bindc_name));
            } else {
                needed_globals.insert(to_lower(x.m_name));
            }
        }
        ASR::BaseWalkVisitor<ManifestRefCollector>::visit_Variable(x);
    }

    void visit_CommonBlock(const ASR::CommonBlock_t &x) {
        needed_globals.insert("common:" + common_block_link_name(x));
        ASR::BaseWalkVisitor<ManifestRefCollector>::visit_CommonBlock(x);
    }
};

ASRObjectManifest build_asr_object_manifest(const ASR::TranslationUnit_t &tu) {
    ASRObjectManifest manifest;
    std::set<std::string> defined_modules;
    std::set<std::string> defined_programs;
    std::set<std::string> defined_globals;
    std::set<std::string> needed_modules;
    std::set<std::string> needed_intrinsic_modules;
    std::set<std::string> needed_globals;

    ManifestRefCollector refs(*tu.m_symtab);

    auto define_binding_label = [&](const char *bindc_name, const char *name) {
        bool has_name = bindc_name != nullptr && bindc_name[0] != '\0';
        std::string label = has_name ? std::string(bindc_name)
            : to_lower(ASRUtils::strip_genericprocedure_suffix(name));
        defined_globals.insert(label);
        defined_globals.insert("symbol:" + label);
        // `--mangle=bindc` can change the symbol of a label without NAME=
        if (!has_name) defined_globals.insert("default_label:" + label);
    };

    auto record_dep_name = [&](const std::string &dep) {
        ASR::symbol_t *dsym = tu.m_symtab->get_symbol(dep);
        if (dsym && ASR::is_a<ASR::Module_t>(*dsym)) {
            ASR::Module_t *dm = ASR::down_cast<ASR::Module_t>(dsym);
            if (ASRUtils::is_header_only_runtime_module(*dm)) {
                needed_intrinsic_modules.insert(dep);
            } else if (dm->m_parent_module != nullptr) {
                needed_modules.insert(resolve_root_module_name(*dm, *tu.m_symtab));
            } else {
                needed_modules.insert(dep);
            }
        } else {
            needed_modules.insert(dep);
        }
    };

    for (const auto &kv : tu.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Module_t>(*kv.second)) {
            ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(kv.second);
            if (m->m_loaded_from_mod) {
                if (ASRUtils::is_header_only_runtime_module(*m)) {
                    needed_intrinsic_modules.insert(kv.first);
                } else if (m->m_parent_module == nullptr) {
                    needed_modules.insert(kv.first);
                }
                continue;
            }
            if (m->m_parent_module != nullptr) {
                std::string parent_name(m->m_parent_module);
                std::string root_name = resolve_root_module_name(*m, *tu.m_symtab);
                manifest.defined_submodules.push_back(
                    {root_name, parent_name, std::string(m->m_name)});
                needed_modules.insert(root_name);
                needed_modules.insert(parent_name);
            } else {
                defined_modules.insert(kv.first);
            }
            for (size_t i = 0; i < m->n_dependencies; i++) {
                record_dep_name(std::string(m->m_dependencies[i]));
            }
            // Record any bind(c) definitions inside this module so callers
            // linking via an explicit bind(c) interface without USE still pull
            // the defining archive member.
            for (const auto &mkv : m->m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Function_t>(*mkv.second)) {
                    ASR::Function_t *mf = ASR::down_cast<ASR::Function_t>(mkv.second);
                    ASR::FunctionType_t *mft = ASRUtils::get_FunctionType(mf);
                    if (mft->m_abi == ASR::abiType::BindC
                            && mft->m_deftype == ASR::deftypeType::Implementation) {
                        define_binding_label(mft->m_bindc_name, mf->m_name);
                    }
                } else if (ASR::is_a<ASR::Variable_t>(*mkv.second)) {
                    ASR::Variable_t *mv = ASR::down_cast<ASR::Variable_t>(mkv.second);
                    if (mv->m_abi == ASR::abiType::BindC
                            && mv->m_storage == ASR::storage_typeType::Default) {
                        define_binding_label(mv->m_bindc_name, mv->m_name);
                    }
                }
            }
            refs.visit_Module(*m);
        } else if (ASR::is_a<ASR::Program_t>(*kv.second)) {
            ASR::Program_t *p = ASR::down_cast<ASR::Program_t>(kv.second);
            defined_programs.insert(kv.first);
            for (size_t i = 0; i < p->n_dependencies; i++) {
                record_dep_name(std::string(p->m_dependencies[i]));
            }
            refs.visit_Program(*p);
        } else if (ASR::is_a<ASR::Function_t>(*kv.second)) {
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(kv.second);
            ASR::FunctionType_t *ft = ASRUtils::get_FunctionType(f);
            if (ft->m_deftype == ASR::deftypeType::Implementation) {
                if (ft->m_abi == ASR::abiType::BindC) {
                    // The symbol is the binding label. It does not define an
                    // external procedure of the same Fortran name.
                    define_binding_label(ft->m_bindc_name, f->m_name);
                } else {
                    defined_globals.insert(to_lower(f->m_name));
                }
            } else {
                needed_globals.insert(to_lower(f->m_name));
                if (ft->m_abi == ASR::abiType::BindC
                        && ft->m_bindc_name != nullptr
                        && ft->m_bindc_name[0] != '\0') {
                    needed_globals.insert(std::string(ft->m_bindc_name));
                }
            }
            refs.visit_Function(*f);
        } else if (ASR::is_a<ASR::BlockData_t>(*kv.second)) {
            ASR::BlockData_t *bd = ASR::down_cast<ASR::BlockData_t>(kv.second);
            defined_globals.insert(to_lower(bd->m_name));
            defined_globals.insert("blockdata:" + to_lower(bd->m_name));
            for (const auto &bkv : bd->m_symtab->get_scope()) {
                if (ASR::is_a<ASR::CommonBlock_t>(*bkv.second)) {
                    ASR::CommonBlock_t *cb = ASR::down_cast<ASR::CommonBlock_t>(bkv.second);
                    if (cb->m_role != ASR::common_block_roleType::Initialized) continue;
                    defined_globals.insert("common:" + common_block_link_name(*cb));
                    if (cb->m_link_name != nullptr && cb->m_link_name[0] != '\0') {
                        defined_globals.insert("symbol:" + std::string(cb->m_link_name));
                    }
                }
            }
            refs.visit_BlockData(*bd);
        } else {
            refs.visit_symbol(*kv.second);
        }
    }

    needed_modules.insert(refs.needed_modules.begin(), refs.needed_modules.end());
    needed_intrinsic_modules.insert(
        refs.needed_intrinsic_modules.begin(), refs.needed_intrinsic_modules.end());
    for (const std::string &name : refs.needed_globals) {
        // An interface body with the name of its generic has an internal suffix
        needed_globals.insert(ASRUtils::strip_genericprocedure_suffix(name));
    }

    for (const std::string &dm : defined_modules) {
        needed_modules.erase(dm);
    }
    for (const std::string &dg : defined_globals) {
        needed_globals.erase(dg);
    }

    manifest.defined_modules.assign(defined_modules.begin(), defined_modules.end());
    manifest.defined_programs.assign(defined_programs.begin(), defined_programs.end());
    manifest.defined_globals.assign(defined_globals.begin(), defined_globals.end());
    manifest.needed_modules.assign(needed_modules.begin(), needed_modules.end());
    manifest.needed_intrinsic_modules.assign(
        needed_intrinsic_modules.begin(), needed_intrinsic_modules.end());
    manifest.needed_globals.assign(needed_globals.begin(), needed_globals.end());
    return manifest;
}

template <typename Writer>
void write_string_vec(Writer &b, const std::vector<std::string> &vec) {
    b.write_int32(checked_integer_cast<uint32_t>(vec.size()));
    for (const std::string &s : vec) {
        b.write_string(s);
    }
}

template <typename Reader>
void read_string_vec(Reader &b, std::vector<std::string> &vec) {
    uint32_t n = b.read_int32();
    vec.reserve(n);
    for (uint32_t i = 0; i < n; i++) {
        vec.push_back(b.read_string());
    }
}

template <typename Writer>
void write_asr_compile_options(Writer &b, const ASRObjectCompileOptions &co) {
    auto wb = [&](bool v) { b.write_int8(v ? 1 : 0); };
    wb(co.fast);
    wb(co.fast_safe);
    wb(co.no_fast_math);
    wb(co.realloc_lhs_arrays);
    wb(co.explicit_realloc_lhs);
    wb(co.stack_arrays);
    wb(co.bounds_checking);
    wb(co.explicit_bounds_checking);
    wb(co.strict_bounds_checking);
    wb(co.logical_short_circuit);
    wb(co.descriptor_index_64);
    wb(co.openmp);
    wb(co.coarray);
    wb(co.verify_all_passes);
    wb(co.dump_all_passes);
    wb(co.dump_fortran);
    wb(co.pass_cumulative);
    wb(co.verbose);
    wb(co.module_name_mangling);
    wb(co.intrinsic_module_name_mangling);
    wb(co.global_symbols_mangling);
    wb(co.intrinsic_symbols_mangling);
    wb(co.all_symbols_mangling);
    wb(co.bindc_mangling);
    wb(co.fortran_mangling);
    wb(co.mangle_underscore);
    wb(co.mangle_underscore_external);
    wb(co.gpu_offload_metal);
    wb(co.gpu_offload_cuda);
    wb(co.gpu_offload_hip);
    wb(co.gpu_cuda_warps);
    wb(co.gpu_offload_omp_loops);
    wb(co.gpu_allow_cpu_fallback);
    b.write_string(co.gpu_loop_transforms);
    b.write_int64(static_cast<uint64_t>(co.gpu_cache_bytes));
    b.write_int64(static_cast<uint64_t>(co.gpu_split_min_iterations));
    b.write_int64(static_cast<uint64_t>(co.gpu_chunk_limit));
    b.write_int64(static_cast<uint64_t>(co.internal_procedure_thunks));
    b.write_string(co.mod_files_dir);
    write_string_vec(b, co.include_dirs);

    b.write_string(co.target);
    b.write_string(co.march);
    b.write_string(co.mcpu);
    b.write_string(co.mtune);
    b.write_int8(static_cast<uint8_t>(co.code_model));
    b.write_int8(static_cast<uint8_t>(co.relocation_model));
    wb(co.emit_debug_info);
    wb(co.detect_leaks);
    wb(co.rtlib);
    wb(co.use_runtime_colors);
    wb(co.use_stacktrace_colors);
    wb(co.explicit_color);
    b.write_int32(static_cast<uint32_t>(co.fpe_traps));
    b.write_string(co.gpu_backend);
    wb(co.gpu_cpu_emulation);
    wb(co.gpu_hip);
    b.write_string(co.device_compiler);
    b.write_string(co.gpu_arch);
    wb(co.gpu_lazy_init);
    wb(co.gpu_overlap);
    b.write_string(co.openmp_lib_dir);
    b.write_string(co.coarray_lib_dir);
    b.write_int32(checked_integer_cast<uint32_t>(co.warning_controls.size()));
    for (const WarningControl &wc : co.warning_controls) {
        b.write_int8(static_cast<uint8_t>(wc.kind));
        b.write_string(wc.selector);
    }
    b.write_string(co.arg_pass);
    b.write_string(co.skip_pass);
}

template <typename Reader>
void read_asr_compile_options(Reader &b, ASRObjectCompileOptions &co) {
    auto rb = [&]() { return b.read_int8() != 0; };
    co.fast = rb();
    co.fast_safe = rb();
    co.no_fast_math = rb();
    co.realloc_lhs_arrays = rb();
    co.explicit_realloc_lhs = rb();
    co.stack_arrays = rb();
    co.bounds_checking = rb();
    co.explicit_bounds_checking = rb();
    co.strict_bounds_checking = rb();
    co.logical_short_circuit = rb();
    co.descriptor_index_64 = rb();
    co.openmp = rb();
    co.coarray = rb();
    co.verify_all_passes = rb();
    co.dump_all_passes = rb();
    co.dump_fortran = rb();
    co.pass_cumulative = rb();
    co.verbose = rb();
    co.module_name_mangling = rb();
    co.intrinsic_module_name_mangling = rb();
    co.global_symbols_mangling = rb();
    co.intrinsic_symbols_mangling = rb();
    co.all_symbols_mangling = rb();
    co.bindc_mangling = rb();
    co.fortran_mangling = rb();
    co.mangle_underscore = rb();
    co.mangle_underscore_external = rb();
    co.gpu_offload_metal = rb();
    co.gpu_offload_cuda = rb();
    co.gpu_offload_hip = rb();
    co.gpu_cuda_warps = rb();
    co.gpu_offload_omp_loops = rb();
    co.gpu_allow_cpu_fallback = rb();
    co.gpu_loop_transforms = b.read_string();
    co.gpu_cache_bytes = static_cast<int64_t>(b.read_int64());
    co.gpu_split_min_iterations = static_cast<int64_t>(b.read_int64());
    co.gpu_chunk_limit = static_cast<int64_t>(b.read_int64());
    co.internal_procedure_thunks = static_cast<int64_t>(b.read_int64());
    co.mod_files_dir = b.read_string();
    read_string_vec(b, co.include_dirs);

    co.target = b.read_string();
    co.march = b.read_string();
    co.mcpu = b.read_string();
    co.mtune = b.read_string();
    co.code_model = static_cast<CodeModel>(b.read_int8());
    co.relocation_model = static_cast<RelocationModel>(b.read_int8());
    co.emit_debug_info = rb();
    co.detect_leaks = rb();
    co.rtlib = rb();
    co.use_runtime_colors = rb();
    co.use_stacktrace_colors = rb();
    co.explicit_color = rb();
    co.fpe_traps = static_cast<int32_t>(b.read_int32());
    co.gpu_backend = b.read_string();
    co.gpu_cpu_emulation = rb();
    co.gpu_hip = rb();
    co.device_compiler = b.read_string();
    co.gpu_arch = b.read_string();
    co.gpu_lazy_init = rb();
    co.gpu_overlap = rb();
    co.openmp_lib_dir = b.read_string();
    co.coarray_lib_dir = b.read_string();
    uint32_t n_warn = b.read_int32();
    co.warning_controls.reserve(n_warn);
    for (uint32_t i = 0; i < n_warn; i++) {
        WarningControl wc;
        wc.kind = static_cast<WarningControlKind>(b.read_int8());
        wc.selector = b.read_string();
        co.warning_controls.push_back(std::move(wc));
    }
    co.arg_pass = b.read_string();
    co.skip_pass = b.read_string();
}

template <typename Reader>
bool read_asr_object_header_and_manifest(Reader &b,
        ASRObjectManifest &manifest, std::string &error_message) {
    std::string magic = b.read_string();
    if (magic != lcompilers_asr_object_type_string) {
        error_message = "Monolithic ASR object format not recognized";
        return false;
    }
    uint32_t fmt_version = b.read_int32();
    if (fmt_version != lcompilers_asr_object_format_version) {
        error_message = "Incompatible monolithic ASR object format version";
        return false;
    }
    std::string version = b.read_string();
    if (version != LFORTRAN_VERSION) {
        error_message = "Incompatible format: monolithic ASR object was generated using version '"
            + version + "', but current compiler version is '" + LFORTRAN_VERSION + "'";
        return false;
    }

    read_string_vec(b, manifest.defined_modules);
    uint32_t n_submods = b.read_int32();
    manifest.defined_submodules.reserve(n_submods);
    for (uint32_t i = 0; i < n_submods; i++) {
        ASRObjectSubmoduleEntry entry;
        entry.root_module = b.read_string();
        entry.parent_module = b.read_string();
        entry.name = b.read_string();
        manifest.defined_submodules.push_back(std::move(entry));
    }
    read_string_vec(b, manifest.defined_programs);
    read_string_vec(b, manifest.defined_globals);
    read_string_vec(b, manifest.needed_modules);
    read_string_vec(b, manifest.needed_intrinsic_modules);
    read_string_vec(b, manifest.needed_globals);
    read_asr_compile_options(b, manifest.compile_options);
    return true;
}

class LoadedModDirectRefCollector :
        public ASR::SerializationBaseVisitor<LoadedModDirectRefCollector> {
public:
    const std::unordered_map<const SymbolTable *, ASR::Module_t *> &symtab_to_mod;
    std::unordered_set<const ASR::ttype_t *> visited_ttypes;
    std::unordered_set<const ASR::expr_t *> visited_exprs;
    std::unordered_set<ASR::Module_t *> referenced_mods;

    explicit LoadedModDirectRefCollector(
            const std::unordered_map<const SymbolTable *, ASR::Module_t *> &m)
        : symtab_to_mod(m) {}

    void write_int8(uint8_t) {}
    void write_int64(uint64_t) {}
    void write_bool(bool) {}
    void write_string(const std::string &) {}
    void write_location(const Location &) {}
    void write_real(double, ASR::ttype_t *) {}
    void write_complex_part(double, ASR::ttype_t *) {}
    void write_integer_constant(int64_t, ASR::ttype_t *) {}
    void write_array_constant_data(void *data, int64_t n_data, ASR::ttype_t *type) {
        if (!data || !ASRUtils::array_constant_stores_expr_ptrs(type)) return;
        LCOMPILERS_ASSERT(n_data >= 0 &&
            n_data % static_cast<int64_t>(sizeof(ASR::expr_t*)) == 0);
        int64_t n_exprs = n_data / static_cast<int64_t>(sizeof(ASR::expr_t*));
        ASR::expr_t **exprs = static_cast<ASR::expr_t**>(data);
        for (int64_t i = 0; i < n_exprs; i++) {
            if (exprs[i] != nullptr) {
                visit_expr(*exprs[i]);
            }
        }
    }

    void visit_ttype(const ASR::ttype_t &x) {
        if (!visited_ttypes.insert(&x).second) return;
        ASR::SerializationBaseVisitor<LoadedModDirectRefCollector>::visit_ttype(x);
    }

    void visit_expr(const ASR::expr_t &x) {
        if (!visited_exprs.insert(&x).second) return;
        ASR::SerializationBaseVisitor<LoadedModDirectRefCollector>::visit_expr(x);
    }

    void write_symbol(const ASR::symbol_t &x) {
        const SymbolTable *st = ASRUtils::symbol_parent_symtab(&x);
        auto it = symtab_to_mod.find(st);
        if (it != symtab_to_mod.end()) {
            referenced_mods.insert(it->second);
        }
    }
};

void collect_nested_symtabs(const SymbolTable *st, ASR::Module_t *owner,
        std::unordered_map<const SymbolTable *, ASR::Module_t *> &out) {
    if (!st || !out.emplace(st, owner).second) return;
    for (const auto &kv : st->get_scope()) {
        if (SymbolTable *child = ASRUtils::symbol_symtab(kv.second)) {
            collect_nested_symtabs(child, owner, out);
        }
    }
}

} // namespace

std::string save_asr_object_payload(const ASR::TranslationUnit_t &tu,
        const LCompilers::LocationManager &lm, size_t max_lm_files,
        const ASRObjectCompileOptions &compile_options) {
    ASRObjectManifest manifest = build_asr_object_manifest(tu);
    manifest.compile_options = compile_options;

    // Identify any m_loaded_from_mod modules that MUST be retained because
    // (a) this TU added monomorphized PDT Struct_t instantiations into them, or
    // (b) a non-loaded symbol in this TU holds a direct symbol_t* reference
    //     into their symtab (which deserialize_asr requires to exist).
    std::unordered_map<const SymbolTable *, ASR::Module_t *> symtab_to_loaded_mod;
    std::unordered_set<ASR::Module_t *> keep_loaded_mods;
    for (const auto &kv : tu.m_symtab->get_scope()) {
        if (!ASR::is_a<ASR::Module_t>(*kv.second)) continue;
        ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(kv.second);
        if (!m->m_loaded_from_mod) continue;
        collect_nested_symtabs(m->m_symtab, m, symtab_to_loaded_mod);
        for (const auto &mkv : m->m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Struct_t>(*mkv.second)
                    && ASR::down_cast<ASR::Struct_t>(mkv.second)->m_kind_template != nullptr) {
                keep_loaded_mods.insert(m);
                break;
            }
        }
    }
    if (!symtab_to_loaded_mod.empty()) {
        LoadedModDirectRefCollector collector(symtab_to_loaded_mod);
        for (const auto &kv : tu.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Module_t>(*kv.second)
                    && ASR::down_cast<ASR::Module_t>(kv.second)->m_loaded_from_mod) {
                continue;
            }
            collector.visit_symbol(*kv.second);
        }
        std::vector<ASR::Module_t *> worklist(
            collector.referenced_mods.begin(), collector.referenced_mods.end());
        for (ASR::Module_t *m : keep_loaded_mods) {
            if (collector.referenced_mods.insert(m).second) {
                worklist.push_back(m);
            }
        }
        for (size_t i = 0; i < worklist.size(); i++) {
            ASR::Module_t *m = worklist[i];
            keep_loaded_mods.insert(m);
            size_t before = collector.referenced_mods.size();
            collector.visit_Module(*m);
            if (collector.referenced_mods.size() > before) {
                for (ASR::Module_t *dep : collector.referenced_mods) {
                    if (!keep_loaded_mods.count(dep)) {
                        keep_loaded_mods.insert(dep);
                        worklist.push_back(dep);
                    }
                }
            }
        }
    }

    Allocator filter_al(4 * 1024);
    SymbolTable *filtered_symtab = filter_al.make_new<SymbolTable>(nullptr);
    // Preserve the TU symtab counter so top-level symbols whose
    // m_parent_symtab points to tu.m_symtab (e.g. ExternalSymbol) match
    // filtered_symtab during deserialization.
    filtered_symtab->counter = tu.m_symtab->counter;
    std::vector<std::pair<SymbolTable *, SymbolTable *>> saved_parents;
    for (const auto &kv : tu.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Module_t>(*kv.second)) {
            ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(kv.second);
            if (m->m_loaded_from_mod && !keep_loaded_mods.count(m)) continue;
        }
        filtered_symtab->add_symbol(kv.first, kv.second);
        if (SymbolTable *child_st = ASRUtils::symbol_symtab(kv.second)) {
            saved_parents.emplace_back(child_st, child_st->parent);
            child_st->parent = filtered_symtab;
        }
    }

    ASR::asr_t *filtered_asr = ASR::make_TranslationUnit_t(
        filter_al, tu.base.base.loc, filtered_symtab, tu.m_items, tu.n_items,
        tu.m_global_init);
    ASR::TranslationUnit_t *filtered_tu =
        ASR::down_cast2<ASR::TranslationUnit_t>(filtered_asr);

    std::string asr_stream;
    // Retained m_loaded_from_mod modules carry ASR locations from lm.files[1..];
    // serialize all LocationManager entries when any loaded module is kept, and
    // clamp stray out-of-range locations otherwise so they never collide with
    // later linked objects.
    size_t effective_lm_files = keep_loaded_mods.empty()
        ? max_lm_files : lm.files.size();
    uint32_t loc_end = (keep_loaded_mods.empty()
        && max_lm_files > 0 && max_lm_files <= lm.file_ends.size())
        ? lm.file_ends[max_lm_files - 1] : 0;
    save_asr(*filtered_tu, asr_stream, lm, false, 0, loc_end, effective_lm_files);

    for (auto &sp : saved_parents) {
        sp.first->parent = sp.second;
    }

    BinaryWriter b;
    b.write_string(lcompilers_asr_object_type_string);
    b.write_int32(lcompilers_asr_object_format_version);
    b.write_string(LFORTRAN_VERSION);
    write_string_vec(b, manifest.defined_modules);
    b.write_int32(checked_integer_cast<uint32_t>(manifest.defined_submodules.size()));
    for (const ASRObjectSubmoduleEntry &entry : manifest.defined_submodules) {
        b.write_string(entry.root_module);
        b.write_string(entry.parent_module);
        b.write_string(entry.name);
    }
    write_string_vec(b, manifest.defined_programs);
    write_string_vec(b, manifest.defined_globals);
    write_string_vec(b, manifest.needed_modules);
    write_string_vec(b, manifest.needed_intrinsic_modules);
    write_string_vec(b, manifest.needed_globals);
    write_asr_compile_options(b, manifest.compile_options);
    b.write_string(asr_stream);
    return b.get_str();
}

Result<ASRObjectManifest, ErrorMessage> read_asr_object_manifest(
        const std::string &payload) {
    if (payload.empty()) {
        return ErrorMessage("Monolithic ASR object payload is empty");
    }
    BinaryReader b(payload);
    ASRObjectManifest manifest;
    std::string error_message;
    if (!read_asr_object_header_and_manifest(b, manifest, error_message)) {
        return ErrorMessage(error_message);
    }
    return manifest;
}

Result<std::vector<ASRObjectUnit>, ErrorMessage> read_asr_object_units(
        const std::string &section) {
    if (section.empty()) {
        return ErrorMessage("Monolithic ASR object payload is empty");
    }
    BinaryReader b(section);
    std::vector<ASRObjectUnit> units;
    try {
        while (b.position() < section.size()) {
            // A linker can align the merged sections with zero bytes (GNU ld
            // for COFF). A payload starts with the length of its type string.
            if (section[b.position()] == '\0') {
                b.read_int8();
                continue;
            }
            const size_t begin = b.position();
            ASRObjectUnit unit;
            std::string error_message;
            if (!read_asr_object_header_and_manifest(b, unit.manifest, error_message)) {
                return ErrorMessage(error_message);
            }
            b.read_string(); // the serialized ASR
            unit.payload = section.substr(begin, b.position() - begin);
            units.push_back(std::move(unit));
        }
    } catch (const LCompilersException &e) {
        return ErrorMessage("Monolithic ASR object is damaged: " + e.msg());
    }
    if (units.empty()) {
        return ErrorMessage("Monolithic ASR object format not recognized");
    }
    return units;
}

Result<ASR::TranslationUnit_t*, ErrorMessage> load_asr_object_payload(
        Allocator &al, const std::string &payload, SymbolTable &symtab,
        LCompilers::LocationManager &lm) {
    if (payload.empty()) {
        return ErrorMessage("Monolithic ASR object payload is empty");
    }
    BinaryReader b(payload);
    ASRObjectManifest manifest;
    std::string error_message;
    if (!read_asr_object_header_and_manifest(b, manifest, error_message)) {
        return ErrorMessage(error_message);
    }
    std::string asr_stream = b.read_string();
    const uint32_t base_offset = lm.file_ends.empty() ? 0 : lm.file_ends.back();
    std::string asr_binary;
    if (!load_serialised_asr(asr_stream, asr_binary, lm, error_message)) {
        return ErrorMessage(error_message);
    }
    ASR::asr_t *asr = deserialize_asr(al, asr_binary, false, symtab, base_offset);
    ASR::TranslationUnit_t *tu = ASR::down_cast2<ASR::TranslationUnit_t>(asr);
    return tu;
}

} // namespace LCompilers
