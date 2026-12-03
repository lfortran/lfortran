#include <algorithm>
#include <string>

#include <libasr/config.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/modfile.h>
#include <libasr/serialization.h>
#include <libasr/bwriter.h>

namespace LCompilers {

const std::string lfortran_modfile_type_string = "LCompilers Modfile";

// The version of the encoding of module files. Increase it with every change
// of what is written or how, so that a module file written by another build
// of the compiler is rejected even when the compiler version is the same.
const uint32_t lfortran_modfile_format_version = 3;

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

inline void save_asr(const ASR::TranslationUnit_t &m, std::string& asr_string, LCompilers::LocationManager lm) {
    #ifdef WITH_LFORTRAN_BINARY_MODFILES
    BinaryWriter b;
#else
    TextWriter b;
#endif
    // Header
    b.write_string(lfortran_modfile_type_string);
    b.write_int32(lfortran_modfile_format_version);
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

    // The LocationManager of the module's own source file. lm.files[0] is
    // that file; the others are the files of the modules this compilation
    // loaded, which their own module files describe. load_modfile() uses
    // only the first file, and writing all of them made each module file
    // repeat the line tables of every module it depends on.
    size_t n_files = std::min<size_t>(lm.files.size(), 1);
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

    // Full ASR:
    b.write_string(serialize(m));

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
std::string save_modfile(const ASR::TranslationUnit_t &m, LCompilers::LocationManager lm) {
    LCOMPILERS_ASSERT(m.m_symtab->get_scope().size()== 1);
    for (auto &a : m.m_symtab->get_scope()) {
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Module_t>(*a.second));
        if ((bool&)a) { } // Suppress unused warning in Release mode
    }

    std::string asr_string;
    save_asr(m, asr_string, lm);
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
    uint32_t format_version = b.read_int32();
    if (format_version != lfortran_modfile_format_version) {
        error_message = "Incompatible format: LFortran Modfile has format version "
            + std::to_string(format_version) + ", but this LFortran reads format version "
            + std::to_string(lfortran_modfile_format_version);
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

    // Append the module's location information into the current LocationManager.
    // The serialized LocationManager was built with the module starting at 0,
    // so we shift its output positions by the current global offset while
    // keeping input positions unchanged.
    const uint32_t offset = lm.file_ends.empty() ? 0 : lm.file_ends.back();
    LCompilers::LocationManager::FileLocations adjusted_file = serialized_lm.files[0];
    for (size_t i = 0; i < adjusted_file.out_start.size(); i++) {
        adjusted_file.out_start[i] += offset;
    }
    // Note: we do NOT adjust out_start0 because the preprocessor remapping
    // operates on positions that are already file-relative (after the first
    // level of remapping via out_start/in_start).
    lm.files.push_back(adjusted_file);
    lm.file_ends.push_back(serialized_lm.file_ends[0] + offset);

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

} // namespace LCompilers
