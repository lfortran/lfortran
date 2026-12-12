#include <tests/doctest.h>

#include <libasr/asr_utils.h>

namespace ASR = LCompilers::ASR;
namespace ASRUtils = LCompilers::ASRUtils;

using LCompilers::Location;
using LCompilers::SymbolTable;

TEST_CASE("expr_references_symbol looks past ExternalSymbol") {
    Allocator al(4 * 1024);
    Location loc;
    SymbolTable *global_scope = al.make_new<SymbolTable>(nullptr);
    SymbolTable *mod_scope = al.make_new<SymbolTable>(global_scope);
    SymbolTable *use_scope1 = al.make_new<SymbolTable>(global_scope);
    SymbolTable *use_scope2 = al.make_new<SymbolTable>(global_scope);

    ASR::ttype_t *i4 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
    ASR::symbol_t *var_a = ASR::down_cast<ASR::symbol_t>(
        ASRUtils::make_Variable_t_util(al, loc, mod_scope,
            LCompilers::s2c(al, "a"), nullptr, 0, ASR::intentType::Local,
            nullptr, nullptr, ASR::storage_typeType::Default, i4, nullptr,
            ASR::abiType::Source, ASR::accessType::Public,
            ASR::presenceType::Required, false));
    ASR::symbol_t *var_b = ASR::down_cast<ASR::symbol_t>(
        ASRUtils::make_Variable_t_util(al, loc, mod_scope,
            LCompilers::s2c(al, "b"), nullptr, 0, ASR::intentType::Local,
            nullptr, nullptr, ASR::storage_typeType::Default, i4, nullptr,
            ASR::abiType::Source, ASR::accessType::Public,
            ASR::presenceType::Required, false));

    ASR::symbol_t *ext1 = ASR::down_cast<ASR::symbol_t>(
        ASR::make_ExternalSymbol_t(al, loc, use_scope1,
            LCompilers::s2c(al, "a"), var_a, LCompilers::s2c(al, "m"),
            nullptr, 0, LCompilers::s2c(al, "a"), ASR::accessType::Public));
    ASR::symbol_t *ext2 = ASR::down_cast<ASR::symbol_t>(
        ASR::make_ExternalSymbol_t(al, loc, use_scope2,
            LCompilers::s2c(al, "a"), var_a, LCompilers::s2c(al, "m"),
            nullptr, 0, LCompilers::s2c(al, "a"), ASR::accessType::Public));

    ASR::expr_t *ref_orig = ASRUtils::EXPR(ASR::make_Var_t(al, loc, var_a));
    ASR::expr_t *ref_ext1 = ASRUtils::EXPR(ASR::make_Var_t(al, loc, ext1));
    ASR::expr_t *ref_b = ASRUtils::EXPR(ASR::make_Var_t(al, loc, var_b));

    CHECK(ASRUtils::expr_references_symbol(ref_ext1, var_a));
    CHECK(ASRUtils::expr_references_symbol(ref_orig, ext1));
    CHECK(ASRUtils::expr_references_symbol(ref_ext1, ext2));
    CHECK_FALSE(ASRUtils::expr_references_symbol(ref_b, ext1));
}
