#include <filesystem>
#include <fstream>

#include <tests/doctest.h>

#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/replace_class_constructor.h>
#include <lfortran/parser/parser.h>
#include <lfortran/semantics/ast_to_asr.h>

namespace ASR = LCompilers::ASR;
namespace ASRUtils = LCompilers::ASRUtils;

using LCompilers::Location;
using LCompilers::SymbolTable;
using LCompilers::TRY;
using LCompilers::Vec;

namespace {

ASR::TranslationUnit_t* compile_to_asr(Allocator &al, const std::string &src,
        LCompilers::LocationManager &lm) {
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions compiler_options;
    LCompilers::LFortran::AST::TranslationUnit_t* ast = TRY(
        LCompilers::LFortran::parse(al, src, diagnostics, compiler_options));
    lm.file_ends.push_back(src.size());
    LCompilers::LocationManager::FileLocations file;
    file.out_start.push_back(0); file.in_start.push_back(0);
    file.in_newlines.push_back(0); file.in_filename = "test";
    file.current_line = 1; file.preprocessor = false;
    file.out_start0.push_back(0); file.in_start0.push_back(0);
    file.in_size0.push_back(0); file.interval_type0.push_back(0);
    file.in_newlines0.push_back(0);
    lm.files.push_back(file);
    return TRY(LCompilers::LFortran::ast_to_asr(al, *ast, diagnostics,
        nullptr, false, compiler_options, lm));
}

} // namespace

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

TEST_CASE("class_constructor resets result_var after empty StructConstructor") {
    Allocator al(64 * 1024);
    LCompilers::LocationManager lm;
    const std::string src = R"(
program test_empty_struct
    implicit none
    type :: empty_t
    end type
    type :: box_t
        integer :: x
    end type
    integer :: n
    n = 42
    call take_both(empty_t(), box_t(n))
contains
    subroutine take_both(e, b)
        type(empty_t), intent(in) :: e
        type(box_t), intent(in) :: b
    end subroutine
end program
)";
    ASR::TranslationUnit_t *tu = compile_to_asr(al, src, lm);
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::PassOptions pass_options;
    LCompilers::pass_replace_class_constructor(al, *tu, pass_options);
    CHECK(LCompilers::asr_verify(*tu, true, diagnostics));

    ASR::symbol_t *prog_sym = tu->m_symtab->get_symbol("test_empty_struct");
    REQUIRE(prog_sym != nullptr);
    ASR::Program_t *prog = ASR::down_cast<ASR::Program_t>(prog_sym);
    bool found_call = false;
    for (size_t i = 0; i < prog->n_body; i++) {
        if (ASR::is_a<ASR::SubroutineCall_t>(*prog->m_body[i])) {
            found_call = true;
        }
    }
    CHECK(found_call);
}

TEST_CASE("make_StructType_t_util preserves is_cstruct for self-referential class component") {
    Allocator al(4 * 1024);
    Location loc;
    SymbolTable *global_scope = al.make_new<SymbolTable>(nullptr);
    SymbolTable *struct_scope = al.make_new<SymbolTable>(global_scope);

    Vec<char*> members;
    members.reserve(al, 1);
    members.push_back(al, LCompilers::s2c(al, "next"));

    ASR::symbol_t *struct_sym = ASR::down_cast<ASR::symbol_t>(
        ASR::make_Struct_t(al, loc, struct_scope,
            LCompilers::s2c(al, "node_t"), nullptr, nullptr, 0,
            members.p, members.size(), nullptr, 0,
            ASR::abiType::Source, ASR::accessType::Public,
            false, false, false, nullptr, 0, nullptr, nullptr,
            nullptr, 0, nullptr));

    ASR::ttype_t *class_node = ASRUtils::TYPE(
        ASR::make_StructType_t(al, loc, nullptr, 0, nullptr, 0, false, false));
    ASR::ttype_t *ptr_class_node = ASRUtils::TYPE(
        ASR::make_Pointer_t(al, loc, class_node));
    ASR::symbol_t *next_var = ASR::down_cast<ASR::symbol_t>(
        ASRUtils::make_Variable_t_util(al, loc, struct_scope,
            LCompilers::s2c(al, "next"), nullptr, 0, ASR::intentType::Local,
            nullptr, nullptr, ASR::storage_typeType::Default, ptr_class_node,
            struct_sym, ASR::abiType::Source, ASR::accessType::Public,
            ASR::presenceType::Required, false));
    struct_scope->add_symbol("next", next_var);

    ASR::ttype_t *concrete = ASRUtils::make_StructType_t_util(
        al, loc, struct_sym, /*is_cstruct=*/true);
    ASR::ttype_t *polymorphic = ASRUtils::make_StructType_t_util(
        al, loc, struct_sym, /*is_cstruct=*/false);

    REQUIRE(ASR::is_a<ASR::StructType_t>(*concrete));
    REQUIRE(ASR::is_a<ASR::StructType_t>(*polymorphic));
    CHECK(ASR::down_cast<ASR::StructType_t>(concrete)->m_is_cstruct == true);
    CHECK(ASR::down_cast<ASR::StructType_t>(polymorphic)->m_is_cstruct == false);
}

TEST_CASE("mark_all_variables_external preserves Struct::m_kind_template") {
    Allocator al(16 * 1024);
    Location loc{};
    SymbolTable *global_scope = al.make_new<SymbolTable>(nullptr);
    SymbolTable *pdt_mod_scope = al.make_new<SymbolTable>(global_scope);
    SymbolTable *pdt_struct_scope = al.make_new<SymbolTable>(pdt_mod_scope);

    ASR::symbol_t *pdt_tpl = ASR::down_cast<ASR::symbol_t>(
        ASR::make_Struct_t(al, loc, pdt_struct_scope,
            LCompilers::s2c(al, "box_t"), nullptr, nullptr, 0,
            nullptr, 0, nullptr, 0,
            ASR::abiType::Source, ASR::accessType::Public,
            false, false, false, nullptr, 0, nullptr, nullptr,
            nullptr, 0, nullptr));
    ASR::down_cast<ASR::Struct_t>(pdt_tpl)->m_struct_signature =
        ASRUtils::make_StructType_t_util(al, loc, pdt_tpl, true);
    pdt_mod_scope->add_symbol("box_t", pdt_tpl);

    SymbolTable *mod_scope = al.make_new<SymbolTable>(global_scope);
    SymbolTable *fn_scope = al.make_new<SymbolTable>(mod_scope);

    ASR::symbol_t *tpl_ext = ASR::down_cast<ASR::symbol_t>(
        ASR::make_ExternalSymbol_t(al, loc, fn_scope,
            LCompilers::s2c(al, "box_t"), pdt_tpl, LCompilers::s2c(al, "pdt_mod"),
            nullptr, 0, LCompilers::s2c(al, "box_t"), ASR::accessType::Public));
    fn_scope->add_symbol("box_t", tpl_ext);

    SymbolTable *spec_scope = al.make_new<SymbolTable>(fn_scope);
    ASR::symbol_t *spec_struct = ASR::down_cast<ASR::symbol_t>(
        ASR::make_Struct_t(al, loc, spec_scope,
            LCompilers::s2c(al, "box_t_8"), nullptr, nullptr, 0,
            nullptr, 0, nullptr, 0,
            ASR::abiType::Source, ASR::accessType::Public,
            false, false, false, nullptr, 0, nullptr, nullptr,
            nullptr, 0, tpl_ext));
    ASR::down_cast<ASR::Struct_t>(spec_struct)->m_struct_signature =
        ASRUtils::make_StructType_t_util(al, loc, spec_struct, true);
    fn_scope->add_symbol("box_t_8", spec_struct);

    ASR::ttype_t *fn_type = ASRUtils::TYPE(ASR::make_FunctionType_t(
        al, loc, nullptr, 0, nullptr, ASR::abiType::Source,
        ASR::deftypeType::Implementation, nullptr, false, false, false,
        false, false, nullptr, 0, false, ASR::exec_spaceType::Host));
    ASR::symbol_t *fn_sym = ASR::down_cast<ASR::symbol_t>(
        ASR::make_Function_t(al, loc, fn_scope,
            LCompilers::s2c(al, "f"), fn_type, nullptr, 0, nullptr, 0,
            nullptr, 0, nullptr, ASR::accessType::Public,
            false, false, nullptr, nullptr, nullptr));
    mod_scope->add_symbol("f", fn_sym);

    mod_scope->mark_all_variables_external(al, /*strip_bodies=*/true);

    CHECK(fn_scope->get_symbol("box_t_8") == spec_struct);
    CHECK(fn_scope->get_symbol("box_t") == tpl_ext);
}

TEST_CASE("modfile_exists rejects empty modfiles") {
    std::filesystem::path tmp_dir =
        std::filesystem::temp_directory_path() / "lfortran_test_modfile_exists";
    std::filesystem::remove_all(tmp_dir);
    std::filesystem::create_directories(tmp_dir);

    // 0-byte placeholder .mod file must not be reported as an existing modfile.
    {
        std::ofstream empty_mod(tmp_dir / "iso_fortran_env.mod", std::ios::binary);
        REQUIRE(empty_mod.good());
    }
    // Non-empty .mod file must be reported as existing.
    {
        std::ofstream nonempty_mod(tmp_dir / "nonempty_mod.mod", std::ios::binary);
        nonempty_mod << "x";
        REQUIRE(nonempty_mod.good());
    }

    LCompilers::PassOptions pass_options;
    pass_options.include_dirs.push_back(tmp_dir);

    CHECK_FALSE(ASRUtils::modfile_exists("iso_fortran_env", pass_options));
    CHECK(ASRUtils::modfile_exists("nonempty_mod", pass_options));

    std::filesystem::remove_all(tmp_dir);
}

TEST_CASE("modfile_exists distinguishes runtime_library_dir from user dirs") {
    std::filesystem::path tmp_dir =
        std::filesystem::temp_directory_path() / "lfortran_test_modfile_runtime_dir";
    std::filesystem::remove_all(tmp_dir);
    std::filesystem::path rt_dir = tmp_dir / "runtime";
    std::filesystem::path user_dir = tmp_dir / "user";
    std::filesystem::create_directories(rt_dir);
    std::filesystem::create_directories(user_dir);

    {
        std::ofstream rt_mod(rt_dir / "omp_lib.mod", std::ios::binary);
        rt_mod << "rt";
        REQUIRE(rt_mod.good());
    }
    {
        std::ofstream user_mod(user_dir / "user_only.mod", std::ios::binary);
        user_mod << "u";
        REQUIRE(user_mod.good());
    }

    LCompilers::PassOptions pass_options;
    pass_options.runtime_library_dir = rt_dir.string();
    pass_options.include_dirs.push_back(user_dir);

    CHECK(ASRUtils::modfile_exists("omp_lib", pass_options, true));
    CHECK_FALSE(ASRUtils::modfile_exists("omp_lib", pass_options, false));
    CHECK(ASRUtils::runtime_modfile_exists("omp_lib", pass_options));
    CHECK(ASRUtils::modfile_exists("user_only", pass_options, false));
    CHECK_FALSE(ASRUtils::runtime_modfile_exists("user_only", pass_options));

    std::filesystem::remove_all(tmp_dir);
}
