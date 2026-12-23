#ifndef LIBASR_SERIALIZATION_H
#define LIBASR_SERIALIZATION_H

#include <unordered_map>

#include <libasr/asr.h>

namespace LCompilers {

    std::string serialize(const ASR::asr_t &asr, bool omit_function_bodies = false,
            uint32_t loc_offset = 0, uint32_t loc_end = 0);
    std::string serialize(const ASR::TranslationUnit_t &unit, bool omit_function_bodies = false,
            uint32_t loc_offset = 0, uint32_t loc_end = 0);
    ASR::asr_t* deserialize_asr(Allocator &al, const std::string &s,
            bool load_symtab_id, SymbolTable &symtab, uint32_t offset);
    ASR::asr_t* deserialize_asr(Allocator &al, const std::string &s,
            bool load_symtab_id, uint32_t offset);

    void fix_external_symbols(ASR::TranslationUnit_t &unit,
            SymbolTable &external_symtab);
    void fix_external_symbols(const std::vector<ASR::Module_t*> &modules,
            SymbolTable &external_symtab);

    void remap_symbol_pointers(ASR::TranslationUnit_t &unit,
            const std::unordered_map<ASR::symbol_t *, ASR::symbol_t *> &remap);
    void remap_symbol_pointers(ASR::symbol_t &sym,
            const std::unordered_map<ASR::symbol_t *, ASR::symbol_t *> &remap);
} // namespace LCompilers

#endif // LIBASR_SERIALIZATION_H
