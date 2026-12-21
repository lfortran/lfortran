#ifndef LFORTRAN_MODFILE_H
#define LFORTRAN_MODFILE_H

#include <libasr/asr.h>

namespace LCompilers {

    // Save a module to a modfile
    std::string save_modfile(const ASR::TranslationUnit_t &m, LCompilers::LocationManager lm,
        bool omit_function_bodies = false, uint32_t loc_offset = 0, uint32_t loc_end = 0);

    std::string save_pycfile(const ASR::TranslationUnit_t &m, LCompilers::LocationManager lm);

    // Load a module from a modfile
    Result<ASR::TranslationUnit_t*, ErrorMessage> load_modfile(Allocator &al, const std::string &s,
        bool load_symtab_id, SymbolTable &symtab, LCompilers::LocationManager &lm);

    Result<ASR::TranslationUnit_t*, ErrorMessage> load_pycfile(Allocator &al, const std::string &s,
        bool load_symtab_id, LCompilers::LocationManager &lm);

} // namespace LCompilers

#endif // LFORTRAN_MODFILE_H
