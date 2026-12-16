#include <tests/doctest.h>

#include <libasr/asr_text.h>
#include <libasr/asr_verify.h>
#include <libasr/codegen/asr_to_fortran.h>
#include <algorithm>
#include <vector>
#include <lfortran/fortran_evaluator.h>
#include <lfortran/parser/source_offset.h>

using LCompilers::ASRTextForm;
using LCompilers::ASRTextOptions;
using LCompilers::FortranEvaluator;
using LCompilers::Location;
using LCompilers::LocationManager;
using LCompilers::Result;
using LCompilers::diag::Diagnostics;

TEST_CASE("Template instantiation preserves scoped variable identities") {
    const std::string source = R"(
module attribute_template
    integer :: hits = 0
    template tmpl {t}
        deferred type :: t
    contains
        subroutine bump()
            volatile :: hits
            integer :: increment
            increment = 1
            call record()
        contains
            subroutine record()
                asynchronous :: increment
                hits = hits + increment
            end subroutine
        end subroutine
    end template
end module
program attributes
    use attribute_template, only: tmpl
    instantiate tmpl {integer}, only: bump
    call bump()
end program
)";
    namespace ASR = LCompilers::ASR;
    namespace ASRUtils = LCompilers::ASRUtils;
    LCompilers::CompilerOptions options;
    FortranEvaluator evaluator(options);
    LocationManager lm;
    LocationManager::FileLocations file;
    file.in_filename = "template_attributes.f90";
    lm.files.push_back(file);
    lm.file_ends.push_back(LCompilers::LFortran::source_offset(source.size()));
    Diagnostics diagnostics;
    auto result = evaluator.get_asr2(source, lm, diagnostics);
    INFO(diagnostics.render2());
    REQUIRE(result.ok);
    REQUIRE(LCompilers::asr_verify(*result.result, true, diagnostics));
    auto *program = ASR::down_cast<ASR::Program_t>(
        result.result->m_symtab->get_symbol("attributes"));
    auto *bump = ASR::down_cast<ASR::Function_t>(program->m_symtab->get_symbol("bump"));
    auto *record = ASR::down_cast<ASR::Function_t>(bump->m_symtab->get_symbol("record"));
    auto *module = ASR::down_cast<ASR::Module_t>(
        result.result->m_symtab->get_symbol("attribute_template"));
    auto check = [](LCompilers::SymbolTable *scope, ASR::symbol_t *target,
            bool is_volatile, bool is_asynchronous) {
        size_t count = 0;
        for (auto &item : scope->get_scope()) {
            if (!ASR::is_a<ASR::ScopedVariableAttribute_t>(*item.second)) continue;
            auto *attribute = ASR::down_cast<ASR::ScopedVariableAttribute_t>(item.second);
            CHECK(attribute->m_parent_symtab == scope);
            CHECK(ASRUtils::symbol_get_past_external(attribute->m_variable) == target);
            CHECK(attribute->m_is_volatile == is_volatile);
            CHECK(attribute->m_is_asynchronous == is_asynchronous);
            count++;
        }
        CHECK(count == 1);
    };
    auto *hits = module->m_symtab->get_symbol("hits");
    check(bump->m_symtab, hits, true, false);
    check(record->m_symtab, bump->m_symtab->get_symbol("increment"), false, true);
    CHECK_FALSE(ASR::down_cast<ASR::Variable_t>(hits)->m_is_volatile);
    CHECK_FALSE(ASR::down_cast<ASR::Variable_t>(
        bump->m_symtab->get_symbol("increment"))->m_is_asynchronous);
}

TEST_CASE("Fortran regeneration preserves scoped variable attributes") {
    const std::string source = R"(
module attribute_original
    implicit none
    real :: a(4), v(4)
end module
module attribute_wrapper
    use attribute_original, only: renamed => a, v
    implicit none
    asynchronous :: renamed
    volatile :: v
contains
    function result_value() result(r)
        real, asynchronous :: r
        r = 1
    end function
    subroutine scoped(a)
        real :: a(4)
        block
            asynchronous :: a
            volatile :: a
            a = 1
        end block
        call inner()
    contains
        subroutine inner()
            volatile :: a
            a = 2
        end subroutine
    end subroutine
end module
program attributes
    use attribute_wrapper, only: renamed, v, scoped
    implicit none
    real, volatile, asynchronous :: local(4)
    volatile :: renamed
    asynchronous :: v
    call scoped(local)
end program
)";
    namespace ASR = LCompilers::ASR;
    class Attributes : public ASR::BaseWalkVisitor<Attributes> {
    public:
        std::vector<std::string> values;
        void visit_ScopedVariableAttribute(const ASR::ScopedVariableAttribute_t &x) {
            values.push_back("scoped:" +
                std::string(LCompilers::ASRUtils::symbol_name(x.m_variable)) +
                (x.m_is_volatile ? ":volatile" : "") +
                (x.m_is_asynchronous ? ":asynchronous" : ""));
        }
        void visit_Variable(const ASR::Variable_t &x) {
            values.push_back("variable:" + std::string(x.m_name) +
                (x.m_is_volatile ? ":volatile" : "") +
                (x.m_is_asynchronous ? ":asynchronous" : ""));
        }
    };
    auto parse = [](FortranEvaluator &evaluator, const std::string &text,
            Diagnostics &diagnostics) {
        LocationManager lm;
        LocationManager::FileLocations file;
        file.in_filename = "scoped_attributes.f90";
        lm.files.push_back(file);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(text.size()));
        return evaluator.get_asr2(text, lm, diagnostics);
    };
    LCompilers::CompilerOptions options;
    FortranEvaluator evaluator(options);
    Diagnostics diagnostics;
    auto original = parse(evaluator, source, diagnostics);
    INFO(diagnostics.render2());
    REQUIRE(original.ok);
    REQUIRE(LCompilers::asr_verify(*original.result, true, diagnostics));
    auto printed = LCompilers::asr_to_fortran(*original.result, diagnostics, false, 4);
    REQUIRE(printed.ok);
    CHECK(printed.result.find("__scoped_attribute") == std::string::npos);
    CHECK(printed.result.find("asynchronous :: renamed") != std::string::npos);
    CHECK(printed.result.find("volatile :: renamed") != std::string::npos);
    FortranEvaluator regenerated_evaluator(options);
    Diagnostics regenerated_diagnostics;
    auto regenerated = parse(regenerated_evaluator, printed.result, regenerated_diagnostics);
    INFO(printed.result);
    INFO(regenerated_diagnostics.render2());
    REQUIRE(regenerated.ok);
    REQUIRE(LCompilers::asr_verify(*regenerated.result, true, regenerated_diagnostics));
    Attributes before, after;
    before.visit_TranslationUnit(*original.result);
    after.visit_TranslationUnit(*regenerated.result);
    std::sort(before.values.begin(), before.values.end());
    std::sort(after.values.begin(), after.values.end());
    CHECK(before.values == after.values);
}

TEST_CASE("ASR text printer emits canonical named and positional forms") {
    const std::string source = R"(
program p
    integer :: x
    x = 1
end program
)";

    LCompilers::CompilerOptions compiler_options;
    FortranEvaluator evaluator(compiler_options);
    LocationManager lm;
    LocationManager::FileLocations file;
    file.in_filename = "printer_test.f90";
    lm.files.push_back(file);
    lm.file_ends.push_back(LCompilers::LFortran::source_offset(source.size()));
    Diagnostics diagnostics;

    Result<LCompilers::ASR::TranslationUnit_t *> result =
        evaluator.get_asr2(source, lm, diagnostics);
    REQUIRE(result.ok);
    REQUIRE(LCompilers::asr_verify(*result.result, true, diagnostics));

    ASRTextOptions named_options;
    named_options.form = ASRTextForm::Named;
    named_options.indent = false;
    const std::string named =
        LCompilers::asr_to_text(*result.result, named_options);

    CHECK(named.rfind("(TranslationUnit :symtab ", 0) == 0);
    CHECK(named.find("(Var :v (SymbolRef ") != std::string::npos);
    CHECK(named.find(":realloc_lhs false") != std::string::npos);
    CHECK(named.find("\033") == std::string::npos);
    CHECK(named.find("....") == std::string::npos);

    ASRTextOptions positional_options;
    positional_options.form = ASRTextForm::Positional;
    positional_options.indent = false;
    const std::string positional =
        LCompilers::asr_to_text(*result.result, positional_options);

    CHECK(positional.rfind("(TranslationUnit (SymbolTable ", 0) == 0);
    CHECK(positional.find("(Var (SymbolRef ") != std::string::npos);
    CHECK(positional.find(":realloc_lhs") == std::string::npos);
    CHECK(LCompilers::asr_to_text(*result.result, named_options) == named);

    Allocator named_allocator(1024 * 1024);
    LocationManager named_lm;
    Diagnostics named_diagnostics;
    Result<LCompilers::ASR::TranslationUnit_t *> named_parsed =
        LCompilers::asr_from_text(named_allocator, named, "named.asr",
            named_lm, named_diagnostics);
    REQUIRE(named_parsed.ok);
    CHECK(LCompilers::asr_verify(
        *named_parsed.result, true, named_diagnostics));
    CHECK(LCompilers::asr_to_text(
        *named_parsed.result, named_options) == named);

    Allocator positional_allocator(1024 * 1024);
    LocationManager positional_lm;
    Diagnostics positional_diagnostics;
    Result<LCompilers::ASR::TranslationUnit_t *> positional_parsed =
        LCompilers::asr_from_text(positional_allocator, positional,
            "positional.asr", positional_lm, positional_diagnostics);
    INFO(positional_diagnostics.render2());
    REQUIRE(positional_parsed.ok);
    CHECK(LCompilers::asr_verify(
        *positional_parsed.result, true, positional_diagnostics));
    CHECK(LCompilers::asr_to_text(
        *positional_parsed.result, positional_options) == positional);

    std::string invalid = named;
    const std::string valid_realloc = ":realloc_lhs false";
    size_t realloc_pos = invalid.find(valid_realloc);
    REQUIRE(realloc_pos != std::string::npos);
    invalid.replace(realloc_pos, valid_realloc.size(),
        ":realloc_lhs true");

    Allocator invalid_allocator(1024 * 1024);
    LocationManager invalid_lm;
    Diagnostics invalid_diagnostics;
    Result<LCompilers::ASR::TranslationUnit_t *> invalid_parsed =
        LCompilers::asr_from_text(invalid_allocator, invalid,
            "invalid.asr", invalid_lm, invalid_diagnostics);
    REQUIRE(invalid_parsed.ok);
    CHECK_FALSE(LCompilers::asr_verify(
        *invalid_parsed.result, true, invalid_diagnostics));
    REQUIRE(!invalid_diagnostics.diagnostics.empty());
    const LCompilers::diag::Diagnostic &verify_error =
        invalid_diagnostics.diagnostics.back();
    CHECK(verify_error.stage == LCompilers::diag::Stage::ASRVerify);
    CHECK(verify_error.code ==
        "asr.verify.assignment.realloc_lhs_requires_allocatable");
    CHECK(verify_error.message ==
        "Reallocation of non allocatable variable is not allowed");
    REQUIRE(!verify_error.labels.empty());
    REQUIRE(!verify_error.labels[0].spans.empty());
    const Location verify_loc = verify_error.labels[0].spans[0].loc;
    CHECK(invalid.substr(verify_loc.first,
        verify_loc.last - verify_loc.first + 1) == "Assignment");
}

TEST_CASE("ASR standalone verification requires one main program") {
    const std::string source = R"(
subroutine f()
end subroutine
)";

    LCompilers::CompilerOptions compiler_options;
    FortranEvaluator evaluator(compiler_options);
    LocationManager lm;
    LocationManager::FileLocations file;
    file.in_filename = "standalone_test.f90";
    lm.files.push_back(file);
    lm.file_ends.push_back(LCompilers::LFortran::source_offset(source.size()));
    Diagnostics diagnostics;

    Result<LCompilers::ASR::TranslationUnit_t *> result =
        evaluator.get_asr2(source, lm, diagnostics);
    REQUIRE(result.ok);

    LCompilers::ASRVerifyOptions verify_options;
    verify_options.require_main_program = true;
    CHECK_FALSE(LCompilers::asr_verify(
        *result.result, verify_options, diagnostics));
    REQUIRE(!diagnostics.diagnostics.empty());
    CHECK(diagnostics.diagnostics.back().stage ==
        LCompilers::diag::Stage::ASRVerify);
    CHECK(diagnostics.diagnostics.back().code ==
        "asr.verify.translation_unit.main_program_missing");
    CHECK(diagnostics.diagnostics.back().message ==
        "standalone ASR must contain exactly one main program");
}

TEST_CASE("ASR text supports explicit location overrides") {
    const std::string text =
        "#asr/loc [[1 2] "
        "(TranslationUnit "
        ":symtab (SymbolTable :id 0 :symbols {}) "
        ":items [] :global_init nil)]";

    Allocator allocator(1024 * 1024);
    LocationManager lm;
    Diagnostics diagnostics;
    Result<LCompilers::ASR::TranslationUnit_t *> parsed =
        LCompilers::asr_from_text(
            allocator, text, "location.asr", lm, diagnostics);
    REQUIRE(parsed.ok);
    CHECK(parsed.result->base.base.loc.first == 1);
    CHECK(parsed.result->base.base.loc.last == 2);
}

TEST_CASE("ASR text reports schema errors separately from verification") {
    const std::string text =
        "(TranslationUnit "
        ":symtab (SymbolTable :id 0 :symbols {}))";

    Allocator allocator(1024 * 1024);
    LocationManager lm;
    Diagnostics diagnostics;
    Result<LCompilers::ASR::TranslationUnit_t *> parsed =
        LCompilers::asr_from_text(
            allocator, text, "schema_error.asr", lm, diagnostics);
    CHECK_FALSE(parsed.ok);
    REQUIRE(!diagnostics.diagnostics.empty());
    CHECK(diagnostics.diagnostics.back().stage ==
        LCompilers::diag::Stage::ASRParser);
    CHECK(diagnostics.diagnostics.back().message.find(
        "expects 3 positional fields or exactly 3 named fields") !=
        std::string::npos);
}

TEST_CASE("ASR text rejects a negative ArrayConstant n_data") {
    const std::string text =
        "(TranslationUnit "
        ":symtab (SymbolTable :id 0 :symbols {}) "
        ":items [(ArrayConstant :n_data -1 :data #asr/bytes \"\" "
        ":type (Integer :kind 4) :storage_format :ColMajor)] :global_init nil)";

    Allocator allocator(1024 * 1024);
    LocationManager lm;
    Diagnostics diagnostics;
    Result<LCompilers::ASR::TranslationUnit_t *> parsed =
        LCompilers::asr_from_text(
            allocator, text, "n_data.asr", lm, diagnostics);
    CHECK_FALSE(parsed.ok);
    REQUIRE(!diagnostics.diagnostics.empty());
    CHECK(diagnostics.diagnostics.back().stage ==
        LCompilers::diag::Stage::ASRParser);
    CHECK(diagnostics.diagnostics.back().message.find(
        "n_data must be non-negative") != std::string::npos);
}

// The Fortran printer lowers the ASR it is given: printing must leave the
// ASR unchanged, so that printing it again gives the same Fortran.
TEST_CASE("Fortran printer does not change the ASR of spread of a scalar") {
    const std::string source = R"(
program p
    integer :: a, r(3)
    a = 5
    r = spread(a, 1, 3)
    print *, spread(7, 1, 2)
end program
)";

    LCompilers::CompilerOptions compiler_options;
    FortranEvaluator evaluator(compiler_options);
    LocationManager lm;
    LocationManager::FileLocations file;
    file.in_filename = "spread_printer_test.f90";
    lm.files.push_back(file);
    lm.file_ends.push_back(LCompilers::LFortran::source_offset(source.size()));
    Diagnostics diagnostics;

    Result<LCompilers::ASR::TranslationUnit_t *> result =
        evaluator.get_asr2(source, lm, diagnostics);
    REQUIRE(result.ok);
    REQUIRE(LCompilers::asr_verify(*result.result, true, diagnostics));

    LCompilers::ASRTextOptions options;
    options.indent = false;
    const std::string asr_before =
        LCompilers::asr_to_text(*result.result, options);

    Result<std::string> first = LCompilers::asr_to_fortran(*result.result,
        diagnostics, false, 4);
    REQUIRE(first.ok);
    CHECK(first.result.find("Spread(a, 1, 3)") != std::string::npos);
    CHECK(first.result.find("Spread(7, 1, 2)") != std::string::npos);

    CHECK(LCompilers::asr_to_text(*result.result, options) == asr_before);
    REQUIRE(LCompilers::asr_verify(*result.result, true, diagnostics));

    Result<std::string> second = LCompilers::asr_to_fortran(*result.result,
        diagnostics, false, 4);
    REQUIRE(second.ok);
    CHECK(second.result == first.result);
}

TEST_CASE("asr_to_fortran prints derived type extending imported parent") {
    const std::string source = R"(
module base_mod
    implicit none
    type :: parent_t
        integer :: x = 1
    end type parent_t
end module base_mod

module child_mod
    use base_mod, only: parent_t
    implicit none
    type, extends(parent_t) :: child_t
        integer :: y = 2
    end type child_t
end module child_mod

module renamed_child_mod
    use base_mod, only: base_parent => parent_t
    implicit none
    type, extends(base_parent) :: renamed_child_t
        integer :: z = 3
    end type renamed_child_t
end module renamed_child_mod

program test_ext_parent
    use child_mod, only: child_t
    use renamed_child_mod, only: renamed_child_t
    implicit none
    type(child_t) :: c
    type(renamed_child_t) :: rc
    print *, c%x, c%y, rc%x, rc%z
end program test_ext_parent
)";

    LCompilers::CompilerOptions compiler_options;
    FortranEvaluator evaluator(compiler_options);
    LocationManager lm;
    LocationManager::FileLocations file;
    file.in_filename = "ext_parent_printer_test.f90";
    lm.files.push_back(file);
    lm.file_ends.push_back(LCompilers::LFortran::source_offset(source.size()));
    Diagnostics diagnostics;

    Result<LCompilers::ASR::TranslationUnit_t *> result =
        evaluator.get_asr2(source, lm, diagnostics);
    REQUIRE(result.ok);
    REQUIRE(LCompilers::asr_verify(*result.result, true, diagnostics));

    Result<std::string> printed = LCompilers::asr_to_fortran(*result.result,
        diagnostics, false, 4);
    REQUIRE(printed.ok);
    CHECK(printed.result.find("type, extends(parent_t) :: child_t") != std::string::npos);
    CHECK(printed.result.find("type, extends(base_parent) :: renamed_child_t") != std::string::npos);
}

TEST_CASE("AST->ASR computes deterministic and side_effect_free flags and verifies invariants") {
    const std::string source = R"(
module purity_test_mod
    implicit none
    integer, parameter :: k = 3
    integer :: g = 0
    integer, pointer :: gp => null()
contains
    integer function leaf_math(x, y) result(r)
        integer, intent(in) :: x, y
        r = k * x + y
    end function leaf_math

    integer function read_global(x) result(r)
        integer, intent(in) :: x
        r = x + g
    end function read_global

    subroutine write_global(x)
        integer, intent(in) :: x
        g = x
    end subroutine write_global

    subroutine do_print(x)
        integer, intent(in) :: x
        print *, x
    end subroutine do_print

    integer function with_save(x) result(r)
        integer, intent(in) :: x
        integer, save :: acc = 0
        acc = acc + x
        r = acc
    end function with_save

    integer function call_leaf(x) result(r)
        integer, intent(in) :: x
        r = leaf_math(x, 1)
    end function call_leaf

    integer function call_read_global(x) result(r)
        integer, intent(in) :: x
        r = read_global(x)
    end function call_read_global

    subroutine call_write_global(x)
        integer, intent(in) :: x
        call write_global(x)
    end subroutine call_write_global

    subroutine call_print(x)
        integer, intent(in) :: x
        call do_print(x)
    end subroutine call_print

    subroutine nullify_global()
        nullify(gp)
    end subroutine nullify_global
end module purity_test_mod
)";
    namespace ASR = LCompilers::ASR;
    LCompilers::CompilerOptions compiler_options;
    FortranEvaluator evaluator(compiler_options);
    LocationManager lm;
    LocationManager::FileLocations file;
    file.in_filename = "purity_test_mod.f90";
    lm.files.push_back(file);
    lm.file_ends.push_back(LCompilers::LFortran::source_offset(source.size()));
    Diagnostics diagnostics;

    Result<ASR::TranslationUnit_t *> result =
        evaluator.get_asr2(source, lm, diagnostics);
    INFO(diagnostics.render2());
    REQUIRE(result.ok);
    REQUIRE(LCompilers::asr_verify(*result.result, true, diagnostics));

    auto *mod = ASR::down_cast<ASR::Module_t>(
        result.result->m_symtab->get_symbol("purity_test_mod"));
    REQUIRE(mod != nullptr);

    auto get_fn = [&](const std::string &name) -> ASR::Function_t* {
        ASR::symbol_t *s = mod->m_symtab->get_symbol(name);
        REQUIRE(s != nullptr);
        return ASR::down_cast<ASR::Function_t>(s);
    };

    auto *leaf_math = get_fn("leaf_math");
    CHECK(leaf_math->m_deterministic == true);
    CHECK(leaf_math->m_side_effect_free == true);

    auto *read_global = get_fn("read_global");
    CHECK(read_global->m_deterministic == false);
    CHECK(read_global->m_side_effect_free == true);

    auto *write_global = get_fn("write_global");
    CHECK(write_global->m_deterministic == false);
    CHECK(write_global->m_side_effect_free == false);

    auto *do_print = get_fn("do_print");
    CHECK(do_print->m_deterministic == false);
    CHECK(do_print->m_side_effect_free == false);

    auto *with_save = get_fn("with_save");
    CHECK(with_save->m_deterministic == false);
    CHECK(with_save->m_side_effect_free == false);

    auto *call_leaf = get_fn("call_leaf");
    CHECK(call_leaf->m_deterministic == true);
    CHECK(call_leaf->m_side_effect_free == true);

    auto *call_read_global = get_fn("call_read_global");
    CHECK(call_read_global->m_deterministic == false);
    CHECK(call_read_global->m_side_effect_free == true);

    auto *call_write_global = get_fn("call_write_global");
    CHECK(call_write_global->m_deterministic == false);
    CHECK(call_write_global->m_side_effect_free == false);

    auto *call_print = get_fn("call_print");
    CHECK(call_print->m_deterministic == false);
    CHECK(call_print->m_side_effect_free == false);

    auto *nullify_global = get_fn("nullify_global");
    CHECK(nullify_global->m_deterministic == false);
    CHECK(nullify_global->m_side_effect_free == false);

    // ASR verification must reject falsely marking read_global as deterministic.
    read_global->m_deterministic = true;
    Diagnostics verify_diag;
    CHECK_FALSE(LCompilers::asr_verify(*result.result, false, verify_diag));
    read_global->m_deterministic = false;
}
