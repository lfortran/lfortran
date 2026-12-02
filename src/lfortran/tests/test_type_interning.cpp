#include <tests/doctest.h>

#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/modfile.h>
#include <libasr/serialization.h>
#include <libasr/utils.h>
#include <lfortran/parser/parser.h>
#include <lfortran/semantics/ast_to_asr.h>

namespace ASR = LCompilers::ASR;
namespace ASRUtils = LCompilers::ASRUtils;

using LCompilers::Location;
using LCompilers::TRY;
using LCompilers::Vec;

namespace {

ASR::ttype_t* integer(Allocator &al, int kind) {
    return ASRUtils::TYPE(ASR::make_Integer_t(al, Location(), kind));
}

ASR::expr_t* integer_constant(Allocator &al, int64_t n) {
    return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, Location(), n,
        integer(al, 4), ASR::integerbozType::Decimal));
}

// `rank` dimensions `1:n`
ASR::ttype_t* array(Allocator &al, ASR::ttype_t *element, size_t rank,
        int64_t n) {
    Vec<ASR::dimension_t> dims;
    dims.reserve(al, rank);
    for (size_t i = 0; i < rank; i++) {
        ASR::dimension_t dim;
        dim.loc = Location();
        dim.m_start = integer_constant(al, 1);
        dim.m_length = integer_constant(al, n);
        dims.push_back(al, dim);
    }
    return ASRUtils::TYPE(ASR::make_Array_t(al, Location(), element, dims.p,
        dims.size(), ASR::array_physical_typeType::FixedSizeArray,
        ASR::memory_spaceType::Global));
}

ASR::TranslationUnit_t* compile(Allocator &al, const std::string &src,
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

ASR::ttype_t* variable_type(LCompilers::SymbolTable *scope,
        const std::string &name) {
    ASR::symbol_t *s = scope->get_symbol(name);
    REQUIRE(s != nullptr);
    return ASRUtils::symbol_type(s);
}

} // namespace

TEST_CASE("Equal types are one node") {
    Allocator al(4*1024);
    ASR::ttype_t *i4 = integer(al, 4);
    CHECK(i4->intern_id != 0);
    CHECK(integer(al, 4) == i4);
    CHECK(integer(al, 8) != i4);
    CHECK(ASRUtils::TYPE(ASR::make_Real_t(al, Location(), 4)) != i4);

    ASR::ttype_t *a = array(al, i4, 2, 10);
    CHECK(a->intern_id != 0);
    CHECK(array(al, integer(al, 4), 2, 10) == a);
    CHECK(array(al, i4, 2, 11) != a);
    CHECK(array(al, i4, 1, 10) != a);
    CHECK(ASRUtils::TYPE(ASR::make_Allocatable_t(al, Location(), a))
        == ASRUtils::TYPE(ASR::make_Allocatable_t(al, Location(),
            array(al, i4, 2, 10))));

    // Each allocator has its own types.
    Allocator al2(4*1024);
    CHECK(integer(al2, 4) != i4);
}

TEST_CASE("An interned type owns what it points to") {
    Allocator al(4*1024);
    ASR::ttype_t *i4 = integer(al, 4);
    Vec<ASR::dimension_t> dims;
    dims.reserve(al, 1);
    ASR::dimension_t dim;
    dim.loc = Location();
    dim.m_start = integer_constant(al, 1);
    dim.m_length = integer_constant(al, 3);
    dims.push_back(al, dim);
    ASR::ttype_t *a = ASRUtils::TYPE(ASR::make_Array_t(al, Location(), i4,
        dims.p, dims.size(), ASR::array_physical_typeType::FixedSizeArray,
        ASR::memory_spaceType::Global));
    // The caller's array and constants may be reused.
    dims.p[0].m_length = integer_constant(al, 4);
    ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(a);
    CHECK(arr->m_dims != dims.p);
    int64_t n = 0;
    CHECK(ASRUtils::extract_value(arr->m_dims[0].m_length, n));
    CHECK(n == 3);
    CHECK(array(al, i4, 1, 3) == a);
}

TEST_CASE("A type with a variable is not interned") {
    Allocator al(4*1024);
    LCompilers::LocationManager lm;
    ASR::TranslationUnit_t *tu = compile(al, R"(
subroutine s(n, x, y)
integer, intent(in) :: n
real :: x(n), y(n)
end subroutine
)", lm);
    ASR::symbol_t *s = tu->m_symtab->get_symbol("s");
    REQUIRE(s != nullptr);
    LCompilers::SymbolTable *scope = ASR::down_cast<ASR::Function_t>(s)->m_symtab;
    ASR::ttype_t *x = variable_type(scope, "x");
    ASR::ttype_t *y = variable_type(scope, "y");
    CHECK(x->intern_id == 0);
    CHECK(x != y);
    // The element type is still shared.
    CHECK(ASRUtils::type_get_past_array(x) == ASRUtils::type_get_past_array(y));
    CHECK(ASRUtils::type_get_past_array(x)
        == ASRUtils::TYPE(ASR::make_Real_t(al, Location(), 4)));
}

TEST_CASE("Changing a type builds a new one") {
    Allocator al(4*1024);
    ASR::ttype_t *i4 = integer(al, 4);
    ASR::ttype_t *a = array(al, i4, 1, 5);
    ASR::ttype_t *p = ASRUtils::TYPE(ASR::make_Pointer_t(al, Location(), a));

    ASR::ttype_t *q = ASRUtils::with_changed<ASR::Array_t>(al, p,
        [](ASR::Array_t &x) {
            x.m_physical_type = ASR::array_physical_typeType::PointerArray;
        });
    CHECK(q != p);
    CHECK(q->intern_id != 0);
    CHECK(ASRUtils::extract_physical_type(p)
        == ASR::array_physical_typeType::FixedSizeArray);
    CHECK(ASRUtils::extract_physical_type(q)
        == ASR::array_physical_typeType::PointerArray);

    // Changing it back gives the original node.
    ASR::ttype_t *r = ASRUtils::with_changed<ASR::Array_t>(al, q,
        [](ASR::Array_t &x) {
            x.m_physical_type = ASR::array_physical_typeType::FixedSizeArray;
        });
    CHECK(r == p);

    // A mutable copy is not shared until it is interned.
    ASR::ttype_t *m = ASR::ttype_mutable_copy(al, a);
    CHECK(m != a);
    CHECK(m->intern_id == 0);
    ASR::down_cast<ASR::Array_t>(m)->m_dims[0].m_length = integer_constant(al, 6);
    CHECK(ASR::intern_ttype_node(al, m) == array(al, i4, 1, 6));
    CHECK(array(al, i4, 1, 5) == a);

    // A mutable deep copy, with its own constants, interns back to `a`.
    ASR::ttype_t *d = ASRUtils::duplicate_type_mutable(al, p);
    CHECK(d != p);
    CHECK(d->intern_id == 0);
    CHECK(ASR::intern_ttype_tree(al, d) == p);
}

TEST_CASE("Loaded types are interned in the loading allocator") {
    std::string modfile;
    {
        Allocator al(4*1024);
        LCompilers::LocationManager lm;
        ASR::TranslationUnit_t *tu = compile(al, R"(
module m
integer :: a, b
integer :: c(3), d(3)
end module
)", lm);
        modfile = LCompilers::save_modfile(*tu, lm);
    }
    Allocator al(4*1024);
    LCompilers::LocationManager lm;
    LCompilers::SymbolTable symtab(nullptr);
    LCompilers::Result<ASR::TranslationUnit_t*, LCompilers::ErrorMessage> res
        = LCompilers::load_modfile(al, modfile, true, symtab, lm);
    REQUIRE(res.ok);
    ASR::symbol_t *m = res.result->m_symtab->get_symbol("m");
    REQUIRE(m != nullptr);
    LCompilers::SymbolTable *scope = ASR::down_cast<ASR::Module_t>(m)->m_symtab;
    ASR::ttype_t *i4 = integer(al, 4);
    CHECK(variable_type(scope, "a") == i4);
    CHECK(variable_type(scope, "b") == i4);
    CHECK(variable_type(scope, "c") == array(al, i4, 1, 3));
    CHECK(variable_type(scope, "d") == variable_type(scope, "c"));
}
