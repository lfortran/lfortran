#ifndef LFORTRAN_MODFILE_H
#define LFORTRAN_MODFILE_H

#include <string>
#include <vector>

#include <libasr/asr.h>

namespace LCompilers {

    struct ASRObjectSubmoduleEntry {
        std::string root_module;
        std::string parent_module;
        std::string name;
    };

    struct ASRObjectManifest {
        std::vector<std::string> defined_modules;
        std::vector<ASRObjectSubmoduleEntry> defined_submodules;
        std::vector<std::string> defined_programs;
        std::vector<std::string> defined_globals;
        std::vector<std::string> needed_modules;
        std::vector<std::string> needed_intrinsic_modules;
        std::vector<std::string> needed_globals;
    };

    // Save a module to a modfile
    std::string save_modfile(const ASR::TranslationUnit_t &m, LCompilers::LocationManager lm,
        bool omit_function_bodies = false, uint32_t loc_offset = 0, uint32_t loc_end = 0);

    std::string save_pycfile(const ASR::TranslationUnit_t &m, LCompilers::LocationManager lm);

    // Load a module from a modfile
    Result<ASR::TranslationUnit_t*, ErrorMessage> load_modfile(Allocator &al, const std::string &s,
        bool load_symtab_id, SymbolTable &symtab, LCompilers::LocationManager &lm);

    Result<ASR::TranslationUnit_t*, ErrorMessage> load_pycfile(Allocator &al, const std::string &s,
        bool load_symtab_id, LCompilers::LocationManager &lm);

    // Serialize a manifest + filtered pre-pass TranslationUnit_t (excluding
    // modules loaded from .mod files) for embedding in a monolithic `.o` file.
    std::string save_asr_object_payload(const ASR::TranslationUnit_t &tu,
        const LCompilers::LocationManager &lm, size_t max_lm_files = 1);

    // Read only the lightweight manifest header from an embedded `.lfortran_asr`
    // payload without deserializing its ASR.
    Result<ASRObjectManifest, ErrorMessage> read_asr_object_manifest(
        const std::string &payload);

    // Deserialize the TranslationUnit_t from an embedded `.lfortran_asr`
    // payload, appending its LocationManager entries into `lm` with shifted
    // offsets and assigning fresh SymbolTable counters.
    Result<ASR::TranslationUnit_t*, ErrorMessage> load_asr_object_payload(
        Allocator &al, const std::string &payload, SymbolTable &symtab,
        LCompilers::LocationManager &lm);

} // namespace LCompilers

#endif // LFORTRAN_MODFILE_H
