#include <tests/doctest.h>
#include <array>
#include <cfloat>
#include <cmath>
#include <cstdlib>
#include <cstring>
#include <iostream>
#include <limits>

#include <libasr/config.h>
#include <libasr/bwriter.h>
#include <libasr/serialization.h>
#include <lfortran/ast_serialization.h>
#include <lfortran/ast_to_src.h>
#include <libasr/modfile.h>
#include <lfortran/pickle.h>
#include <libasr/pickle.h>
#include <lfortran/parser/parser.h>
#include <lfortran/semantics/ast_to_asr.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_walk_visitor.h>
#include <libasr/asr_verify.h>
#include <libasr/asr_text.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/utils.h>

using LCompilers::TRY;
using LCompilers::string_to_uint64;
using LCompilers::uint64_to_string;
using LCompilers::string_to_uint32;
using LCompilers::uint32_to_string;

TEST_CASE("Integer conversion") {
    uint64_t i;
    i = 1;
    CHECK(string_to_uint32(uint32_to_string(static_cast<uint32_t>(i))) == i);
    CHECK(string_to_uint64(uint64_to_string(i)) == i);

    i = 150;
    CHECK(string_to_uint32(uint32_to_string(static_cast<uint32_t>(i))) == i);
    CHECK(string_to_uint64(uint64_to_string(i)) == i);

    i = 256;
    CHECK(string_to_uint32(uint32_to_string(static_cast<uint32_t>(i))) == i);
    CHECK(string_to_uint64(uint64_to_string(i)) == i);

    i = 65537;
    CHECK(string_to_uint32(uint32_to_string(static_cast<uint32_t>(i))) == i);
    CHECK(string_to_uint64(uint64_to_string(i)) == i);

    i = 16777217;
    CHECK(string_to_uint32(uint32_to_string(static_cast<uint32_t>(i))) == i);
    CHECK(string_to_uint64(uint64_to_string(i)) == i);

    i = 4294967295LU;
    CHECK(string_to_uint32(uint32_to_string(static_cast<uint32_t>(i))) == i);
    CHECK(string_to_uint64(uint64_to_string(i)) == i);

    i = 4294967296LU;
    CHECK(string_to_uint32(uint32_to_string(static_cast<uint32_t>(i))) != i);
    CHECK(string_to_uint64(uint64_to_string(i)) == i);

    i = 18446744073709551615LLU;
    CHECK(string_to_uint32(uint32_to_string(static_cast<uint32_t>(i))) != i);
    CHECK(string_to_uint64(uint64_to_string(i)) == i);
}

void ast_ser(const std::string &src) {
    Allocator al(4*1024);

    LCompilers::LFortran::AST::TranslationUnit_t* result;
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions co;
    co.interactive = true;
    result = TRY(LCompilers::LFortran::parse(al, src, diagnostics, co));
    std::string ast_orig = LCompilers::LFortran::pickle(*result);
    std::string binary = LCompilers::LFortran::serialize(*result);

    LCompilers::LFortran::AST::ast_t *ast;
    ast = LCompilers::LFortran::deserialize_ast(al, binary);
    CHECK(LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::unit_t>(*ast));

    std::string ast_new = LCompilers::LFortran::pickle(*ast);

    CHECK(ast_orig == ast_new);
}

void asr_ser(const std::string &src) {
    Allocator al(4*1024);

    LCompilers::LFortran::AST::TranslationUnit_t* ast0;
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions compiler_options;
    ast0 = TRY(LCompilers::LFortran::parse(al, src, diagnostics, compiler_options));
    LCompilers::LocationManager lm;
    LCompilers::ASR::TranslationUnit_t* asr = TRY(LCompilers::LFortran::ast_to_asr(al, *ast0,
        diagnostics, nullptr, false, compiler_options, lm));

    std::string asr_orig = LCompilers::pickle(*asr);
    std::string binary = LCompilers::serialize(*asr);

    LCompilers::ASR::asr_t *asr_new0;
    LCompilers::SymbolTable symtab(nullptr);
    asr_new0 = LCompilers::deserialize_asr(al, binary, true, symtab, 0);
    CHECK(LCompilers::ASR::is_a<LCompilers::ASR::unit_t>(*asr_new0));
    LCompilers::ASR::TranslationUnit_t *tu
        = LCompilers::ASR::down_cast2<LCompilers::ASR::TranslationUnit_t>(asr_new0);
    fix_external_symbols(*tu, symtab);
    LCOMPILERS_ASSERT(LCompilers::asr_verify(*tu, true, diagnostics));

    std::string asr_new = LCompilers::pickle(*asr_new0);

    CHECK(asr_orig == asr_new);
}

void asr_mod(const std::string &src) {
    Allocator al(4*1024);

    LCompilers::LFortran::AST::TranslationUnit_t* ast0;
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions compiler_options;
    ast0 = TRY(LCompilers::LFortran::parse(al, src, diagnostics, compiler_options));
    LCompilers::LocationManager lm;
    lm.file_ends.push_back(0);
    LCompilers::LocationManager::FileLocations file;
    file.out_start.push_back(0); file.in_start.push_back(0); file.in_newlines.push_back(0);
    file.in_filename = "test"; file.current_line = 1; file.preprocessor = false; file.out_start0.push_back(0);
    file.in_start0.push_back(0); file.in_size0.push_back(0); file.interval_type0.push_back(0);
    file.in_newlines0.push_back(0);
    lm.files.push_back(file);
    LCompilers::ASR::TranslationUnit_t* asr = TRY(LCompilers::LFortran::ast_to_asr(al, *ast0,
        diagnostics, nullptr, false, compiler_options, lm));

    std::string modfile = LCompilers::save_modfile(*asr, lm);
    LCompilers::SymbolTable symtab(nullptr);
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*, LCompilers::ErrorMessage> res
        = LCompilers::load_modfile(al, modfile, true, symtab, lm);
    CHECK(res.ok);
    LCompilers::ASR::TranslationUnit_t* asr2 = res.result;
    fix_external_symbols(*asr2, symtab);
    LCOMPILERS_ASSERT(LCompilers::asr_verify(*asr2, true, diagnostics));

    CHECK(LCompilers::pickle(*asr) == LCompilers::pickle(*asr2));
}

TEST_CASE("Varint encoding") {
    const uint64_t values[] = {0, 1, 127, 128, 255, 300, 16383, 16384,
        4294967295LU, 4294967296LU, 18446744073709551615LU};
    LCompilers::BinaryWriter w;
    for (uint64_t v : values) {
        w.write_int64(v);
    }
    w.write_int32(4294967295U);
    w.write_float64(-0.1);
    w.write_string("abc");
    std::string s = w.get_str();
    // 0, 1 and 127 take one byte, 2^64-1 takes ten.
    CHECK(s.size() == 1+1+1+2+2+2+2+3+5+5+10 + 5 + 8 + 1+3);
    LCompilers::BinaryReader r(s);
    for (uint64_t v : values) {
        CHECK(r.read_int64() == v);
    }
    CHECK(r.read_int32() == 4294967295U);
    CHECK(r.read_float64() == -0.1);
    CHECK(r.read_string() == "abc");
    CHECK_THROWS(r.read_int64());

    // A value that does not fit in 32 bits is not read as one.
    LCompilers::BinaryWriter w2;
    w2.write_int64(4294967296LU);
    LCompilers::BinaryReader r2(w2.get_str());
    CHECK_THROWS(r2.read_int32());

    for (int64_t n : {int64_t(0), int64_t(-1), int64_t(1), int64_t(-64),
            int64_t(63), std::numeric_limits<int64_t>::min(),
            std::numeric_limits<int64_t>::max()}) {
        CHECK(LCompilers::zigzag_decode(LCompilers::zigzag_encode(n)) == n);
    }
    CHECK(LCompilers::zigzag_encode(0) == 0);
    CHECK(LCompilers::zigzag_encode(-1) == 1);
    CHECK(LCompilers::zigzag_encode(1) == 2);
    CHECK(LCompilers::zigzag_encode(-64) == 127);
}

TEST_CASE("Inferred loop controls preserve syntax and serialize typed ASR") {
    const std::string source = R"(
program inferred_loops
implicit none
real :: a(10)
do i := 1, 10
    tmp := real(i)
    a(i) = tmp
end do
b := [(real(j), j := 1, 10)]
end program
)";
    ast_ser(source);
    asr_ser(source);
    Allocator al(64*1024);
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions options;
    auto parsed = LCompilers::LFortran::parse(al, source, diagnostics, options);
    REQUIRE(parsed.ok);
    auto printed = LCompilers::LFortran::ast_to_src(*parsed.result);
    CHECK(printed.find("do i := 1, 10") != std::string::npos);
    CHECK(printed.find("j := 1, 10") != std::string::npos);
    auto reparsed = LCompilers::LFortran::parse(al, printed, diagnostics, options);
    REQUIRE(reparsed.ok);
    CHECK(LCompilers::LFortran::pickle(*parsed.result) ==
        LCompilers::LFortran::pickle(*reparsed.result));

    LCompilers::diag::Diagnostics asr_diag;
    LCompilers::LocationManager lm;
    LCompilers::SymbolTable::reset_global_counter();
    auto asr_res = LCompilers::LFortran::ast_to_asr(
        al, *parsed.result, asr_diag, nullptr, false, options, lm);
    REQUIRE(asr_res.ok);
    // 4 `:=` constructs: `do i :=`, `tmp :=`, `b :=`, and `j :=`.
    CHECK(asr_diag.diagnostics.size() == 4);
    auto *prog = LCompilers::ASR::down_cast<LCompilers::ASR::Program_t>(
        asr_res.result->m_symtab->get_symbol("inferred_loops"));
    REQUIRE(prog != nullptr);
    CHECK(prog->m_symtab->get_symbol("lfortran_inferred_idl_j") != nullptr);
    CHECK(prog->m_symtab->get_symbol("lfortran_inferred_idl_j1") == nullptr);
}

TEST_CASE("AST Tests") {
    ast_ser("x = 2+2**2");

    ast_ser(R"""(
x = 2+2**2
)""");

    ast_ser("r = a - 2*x");

    ast_ser("r = f(a) - 2*x");

    ast_ser(R"""(
program expr2
implicit none
integer :: x
x = (2+3)*5
print *, x
end program
)""");

    ast_ser(R"""(
integer function f(a, b) result(r)
integer, intent(in) :: a, b
r = a + b
end function
)""");

    ast_ser(R"""(
module modules_05_mod
implicit none
! TODO: the following line does not work yet
!private
integer, parameter, public :: a = 5
integer, parameter :: b = 6
integer, parameter :: c = 7
public :: c
end module


program modules_05
use modules_05_mod, only: a, c
print *, a, c
end program
)""");

    ast_ser(R"""(
program doconcurrentloop_01
implicit none
real, dimension(10000) :: a, b, c
real :: scalar
integer :: i, nsize
scalar = 10
nsize = size(a)
do concurrent (i = 1:nsize)
    a(i) = 5
    b(i) = 5
end do
call triad(a, b, scalar, c)
print *, "End Stream Triad"

contains

    subroutine triad(a, b, scalar, c)
    real, intent(in) :: a(:), b(:), scalar
    real, intent(out) :: c(:)
    integer :: N, i
    N = size(a)
    do concurrent (i = 1:N)
        c(i) = a(i) + scalar * b(i)
    end do
    end subroutine

end program
)""");

}

TEST_CASE("ASR Tests 1") {
    asr_ser(R"""(
program expr2
implicit none
integer :: x
x = (2+3)*5
print *, x
end program
)""");
}

TEST_CASE("ASR Tests 2") {
    asr_ser(R"""(
integer function f(a, b) result(r)
integer, intent(in) :: a, b
r = a + b
end function
)""");
}

TEST_CASE("ASR Tests 3") {
    asr_ser(R"""(
program doconcurrentloop_01
implicit none
real, dimension(10000) :: a, b, c
real :: scalar
integer :: i, nsize
scalar = 10
nsize = size(a)
do concurrent (i = 1:nsize)
    a(i) = 5
    b(i) = 5
end do
call triad(a, b, scalar, c)
print *, "End Stream Triad"

contains

    subroutine triad(a, b, scalar, c)
    real, intent(in) :: a(:), b(:), scalar
    real, intent(out) :: c(:)
    integer :: N, i
    N = size(a)
    do concurrent (i = 1:N)
        c(i) = a(i) + scalar * b(i)
    end do
    end subroutine

end program
)""");
}

TEST_CASE("ASR Tests 4") {
    asr_ser(R"""(
module a
implicit none

contains

subroutine b()
print *, "b()"
end subroutine

end module

program modules_01
use a, only: b
implicit none

call b()

end
)""");
}

TEST_CASE("ASR Tests 5") {
    asr_ser(R"""(
program derived_types_03
implicit none

type :: X
    integer :: i
end type

type(X) :: b

contains

    subroutine Y()
    type :: A
        integer :: i
    end type
    type(A) :: b
    end subroutine

    integer function Z()
    type :: A
        integer :: i
    end type
    type(A) :: b
    Z = 5
    end function

end
)""");

}

TEST_CASE("ASR modfile handling") {
    asr_mod(R"""(
module a
implicit none

contains

subroutine b()
print *, "b()"
end subroutine

end module
)""");

}

TEST_CASE("Topological sorting mod_int") {
    std::map<std::string, std::vector<std::string>> deps;
    // 1 depends on 2
    deps["mod_1"].push_back("mod_2");
    // 3 depends on 1, etc.
    deps["mod_3"].push_back("mod_1");
    deps["mod_2"].push_back("mod_4");
    deps["mod_3"].push_back("mod_4");
    CHECK(LCompilers::ASRUtils::order_deps(deps) == std::vector<std::string>({"mod_4", "mod_2", "mod_1", "mod_3"}));

    deps.clear();
    deps["mod_1"].push_back("mod_2");
    deps["mod_1"].push_back("mod_3");
    deps["mod_2"].push_back("mod_4");
    deps["mod_3"].push_back("mod_4");
    CHECK(LCompilers::ASRUtils::order_deps(deps) == std::vector<std::string>({ "mod_4", "mod_2", "mod_3", "mod_1" }));

    deps.clear();
    deps["mod_1"].push_back("mod_2");
    deps["mod_3"].push_back("mod_1");
    deps["mod_3"].push_back("mod_4");
    deps["mod_4"].push_back("mod_1");
    CHECK(LCompilers::ASRUtils::order_deps(deps) == std::vector<std::string>({ "mod_2", "mod_1", "mod_4", "mod_3" }));
}

TEST_CASE("Topological sorting string") {
    std::map<std::string, std::vector<std::string>> deps;
    // A depends on B
    deps["A"].push_back("B");
    // C depends on A, etc.
    deps["C"].push_back("A");
    deps["B"].push_back("D");
    deps["C"].push_back("D");
    CHECK(LCompilers::ASRUtils::order_deps(deps) == std::vector<std::string>(
                {"D", "B", "A", "C"}));

    deps.clear();
    deps["module_a"].push_back("module_b");
    deps["module_c"].push_back("module_a");
    deps["module_c"].push_back("module_d");
    deps["module_d"].push_back("module_a");
    CHECK(LCompilers::ASRUtils::order_deps(deps) == std::vector<std::string>(
                {"module_b", "module_a", "module_d", "module_c"}));
}

TEST_CASE("RealConstant kind=10 canonical binary128 serialization") {
    auto compile_module = [](Allocator &al, const std::string &src) {
        LCompilers::diag::Diagnostics diagnostics;
        LCompilers::CompilerOptions co;
        LCompilers::LFortran::AST::TranslationUnit_t *ast0 =
            TRY(LCompilers::LFortran::parse(al, src, diagnostics, co));
        LCompilers::LocationManager lm;
        LCompilers::ASR::TranslationUnit_t *tu = TRY(LCompilers::LFortran::ast_to_asr(
            al, *ast0, diagnostics, nullptr, false, co, lm));
        return tu;
    };

    auto roundtrip_tu = [](Allocator &al, const std::string &binary) {
        LCompilers::diag::Diagnostics diagnostics;
        LCompilers::SymbolTable symtab(nullptr);
        LCompilers::ASR::asr_t *asr_new0 =
            LCompilers::deserialize_asr(al, binary, true, symtab, 0);
        REQUIRE(LCompilers::ASR::is_a<LCompilers::ASR::unit_t>(*asr_new0));
        LCompilers::ASR::TranslationUnit_t *tu =
            LCompilers::ASR::down_cast2<LCompilers::ASR::TranslationUnit_t>(asr_new0);
        LCompilers::fix_external_symbols(*tu, symtab);
        CHECK(LCompilers::asr_verify(*tu, true, diagnostics));
        return tu;
    };

    // (a) Round-trip RealConstant(kind=10) special and boundary values.
    {
        const std::string src = R"""(
module real10_roundtrip_mod
implicit none
real(10), parameter :: c = 0.0_10
integer, parameter :: sentinel = 77
end module
)""";
        const std::vector<long double> values = {
            0.0L,
            -0.0L,
            1.0L,
            -1.5L,
            3.14159265358979323846L,
            std::numeric_limits<long double>::min(),
            std::numeric_limits<long double>::max(),
            std::numeric_limits<long double>::denorm_min(),
            std::numeric_limits<long double>::infinity(),
            -std::numeric_limits<long double>::infinity(),
            std::numeric_limits<long double>::quiet_NaN(),
        };

        for (long double expected : values) {
            Allocator al_src(64*1024);
            LCompilers::ASR::TranslationUnit_t *tu = compile_module(al_src, src);
            auto *mod = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(
                tu->m_symtab->get_symbol("real10_roundtrip_mod"));
            REQUIRE(mod != nullptr);
            auto *var = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(
                mod->m_symtab->get_symbol("c"));
            REQUIRE(var != nullptr);
            LCompilers::Location loc = var->base.base.loc;
            var->m_symbolic_value = LCompilers::ASRUtils::make_RealConstant_r10(
                al_src, loc, expected, var->m_type);
            var->m_value = LCompilers::ASRUtils::make_RealConstant_r10(
                al_src, loc, expected, var->m_type);

            std::string binary = LCompilers::serialize(*tu);

            Allocator al_dst(64*1024);
            LCompilers::ASR::TranslationUnit_t *tu2 = roundtrip_tu(al_dst, binary);
            auto *mod2 = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(
                tu2->m_symtab->get_symbol("real10_roundtrip_mod"));
            REQUIRE(mod2 != nullptr);
            auto *sentinel = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(
                mod2->m_symtab->get_symbol("sentinel"));
            REQUIRE(sentinel != nullptr);
            auto *sentinel_val = LCompilers::ASR::down_cast<LCompilers::ASR::IntegerConstant_t>(
                sentinel->m_value);
            CHECK(sentinel_val->m_n == 77);

            auto *var2 = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(
                mod2->m_symtab->get_symbol("c"));
            REQUIRE(var2 != nullptr);
            auto *rc_val = LCompilers::ASR::down_cast<LCompilers::ASR::RealConstant_t>(
                var2->m_value);
            auto *rc_sym = LCompilers::ASR::down_cast<LCompilers::ASR::RealConstant_t>(
                var2->m_symbolic_value);
            long double got_val = LCompilers::ASRUtils::real_constant_get_r10(rc_val);
            long double got_sym = LCompilers::ASRUtils::real_constant_get_r10(rc_sym);

            if (std::isnan(expected)) {
                CHECK(std::isnan(got_val));
                CHECK(std::isnan(got_sym));
            } else if (std::isinf(expected)) {
                CHECK(std::isinf(got_val));
                CHECK(std::signbit(got_val) == std::signbit(expected));
                CHECK(std::isinf(got_sym));
                CHECK(std::signbit(got_sym) == std::signbit(expected));
            } else {
                CHECK(got_val == expected);
                CHECK(std::signbit(got_val) == std::signbit(expected));
                CHECK(got_sym == expected);
                CHECK(std::signbit(got_sym) == std::signbit(expected));
            }
        }
    }

#ifdef WITH_LFORTRAN_BINARY_MODFILES
    // (b) Exact canonical 16-byte LE IEEE 754 binary128 wire bytes.
    {
        Allocator al(16*1024);
        LCompilers::Location loc{};
        LCompilers::ASR::ttype_t *r10_t = LCompilers::ASRUtils::TYPE(
            LCompilers::ASR::make_Real_t(al, loc, 10));
        LCompilers::ASR::ttype_t *r16_t = LCompilers::ASRUtils::TYPE(
            LCompilers::ASR::make_Real_t(al, loc, 16));

        // Wire length must match RealConstant(kind=16) regardless of sizeof(long double).
        LCompilers::ASR::expr_t *rc10_ref =
            LCompilers::ASRUtils::make_RealConstant_r10(al, loc, 1.0L, r10_t);
        LCompilers::ASR::expr_t *rc16_ref =
            LCompilers::ASRUtils::make_RealConstant_r16(
                al, loc, _lfortran_f128_from_long_double(1.0L), r16_t);
        std::string bin10_ref = LCompilers::serialize(rc10_ref->base);
        std::string bin16_ref = LCompilers::serialize(rc16_ref->base);
        CHECK(bin10_ref.size() == bin16_ref.size());

        struct WireCase {
            long double value;
            std::array<uint8_t, 16> expected_bytes;
        };
        const std::vector<WireCase> wire_cases = {
            {0.0L,  {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00}},
            {-0.0L, {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x80}},
            {1.0L,  {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xff,0x3f}},
            {-2.5L, {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x40,0x00,0xc0}},
            {std::numeric_limits<long double>::infinity(),
                    {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xff,0x7f}},
            {-std::numeric_limits<long double>::infinity(),
                    {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xff,0xff}},
        };

        for (const auto &wc : wire_cases) {
            LCompilers::ASR::expr_t *rc =
                LCompilers::ASRUtils::make_RealConstant_r10(al, loc, wc.value, r10_t);
            std::string bin = LCompilers::serialize(rc->base);
            REQUIRE(bin.size() >= 16);
            std::array<uint8_t, 16> tail{};
            std::memcpy(tail.data(), bin.data() + (bin.size() - 16), 16);
            CHECK(tail == wc.expected_bytes);
        }
    }

    // (c) Cross-architecture deserialization: patch canonical 16-byte LE binary128
    // payloads (including x87-precision/range values) into a serialized module stream
    // and verify clean deserialization with no stream desync.
    {
        const std::string src = R"""(
module real10_cross_arch_mod
implicit none
real(10), parameter :: x = 1.0_10
integer, parameter :: sentinel = 42
end module
)""";
        Allocator al_src(64*1024);
        LCompilers::ASR::TranslationUnit_t *tu = compile_module(al_src, src);
        std::string base_binary = LCompilers::serialize(*tu);

        const std::string one_f128(
            "\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\xff\x3f", 16);

        auto patch_payload = [&](const std::array<uint8_t, 16> &payload) {
            std::string patched = base_binary;
            std::string repl(reinterpret_cast<const char*>(payload.data()), 16);
            size_t count = 0;
            size_t pos = 0;
            while ((pos = patched.find(one_f128, pos)) != std::string::npos) {
                patched.replace(pos, 16, repl);
                pos += 16;
                count++;
            }
            // Variable_t parameter's m_symbolic_value and m_value share the same
            // expr_t* node, which expression DAG deduplication writes once.
            REQUIRE(count == 1);
            return patched;
        };

        auto deserialize_patched = [&](const std::array<uint8_t, 16> &payload) {
            std::string patched = patch_payload(payload);
            Allocator al_dst(64*1024);
            LCompilers::ASR::TranslationUnit_t *tu2 = roundtrip_tu(al_dst, patched);
            auto *mod2 = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(
                tu2->m_symtab->get_symbol("real10_cross_arch_mod"));
            REQUIRE(mod2 != nullptr);
            auto *sentinel = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(
                mod2->m_symtab->get_symbol("sentinel"));
            REQUIRE(sentinel != nullptr);
            CHECK(LCompilers::ASR::down_cast<LCompilers::ASR::IntegerConstant_t>(
                sentinel->m_value)->m_n == 42);
            auto *var2 = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(
                mod2->m_symtab->get_symbol("x"));
            REQUIRE(var2 != nullptr);
            auto *rc = LCompilers::ASR::down_cast<LCompilers::ASR::RealConstant_t>(
                var2->m_value);
            return LCompilers::ASRUtils::real_constant_get_r10(rc);
        };

        // 1.0 + 2^-60 (needs >53-bit significand)
        {
            long double got = deserialize_patched(
                {0x00,0x00,0x00,0x00,0x00,0x00,0x10,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xff,0x3f});
            if (LDBL_MANT_DIG >= 64) {
                CHECK(got == 1.0L + std::ldexp(1.0L, -60));
            } else {
                CHECK(got == 1.0L);
            }
        }
        // 2^2000 (exceeds binary64 max exponent)
        {
            long double got = deserialize_patched(
                {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xcf,0x47});
            if (LDBL_MAX_EXP >= 2001) {
                CHECK(got == std::ldexp(1.0L, 2000));
            } else {
                CHECK(std::isinf(got));
                CHECK(!std::signbit(got));
            }
        }
        // 2^-2000 (below binary64 min subnormal)
        {
            long double got = deserialize_patched(
                {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x2f,0x38});
            if (LDBL_MIN_EXP <= -1999) {
                CHECK(got == std::ldexp(1.0L, -2000));
            } else {
                CHECK(got == 0.0L);
                CHECK(!std::signbit(got));
            }
        }
        // -0.0
        {
            long double got = deserialize_patched(
                {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x80});
            CHECK(got == 0.0L);
            CHECK(std::signbit(got));
        }
        // -Inf
        {
            long double got = deserialize_patched(
                {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xff,0xff});
            CHECK(std::isinf(got));
            CHECK(std::signbit(got));
        }
        // Quiet NaN
        {
            long double got = deserialize_patched(
                {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x80,0xff,0x7f});
            CHECK(std::isnan(got));
        }
    }
#endif
}

TEST_CASE("ArrayConstant Real(kind=10) canonical binary128 serialization") {
    auto compile_module = [](Allocator &al, const std::string &src) {
        LCompilers::diag::Diagnostics diagnostics;
        LCompilers::CompilerOptions co;
        LCompilers::LFortran::AST::TranslationUnit_t *ast0 =
            TRY(LCompilers::LFortran::parse(al, src, diagnostics, co));
        LCompilers::LocationManager lm;
        LCompilers::ASR::TranslationUnit_t *tu = TRY(LCompilers::LFortran::ast_to_asr(
            al, *ast0, diagnostics, nullptr, false, co, lm));
        return tu;
    };

    auto roundtrip_tu = [](Allocator &al, const std::string &binary) {
        LCompilers::diag::Diagnostics diagnostics;
        LCompilers::SymbolTable symtab(nullptr);
        LCompilers::ASR::asr_t *asr_new0 =
            LCompilers::deserialize_asr(al, binary, true, symtab, 0);
        REQUIRE(LCompilers::ASR::is_a<LCompilers::ASR::unit_t>(*asr_new0));
        LCompilers::ASR::TranslationUnit_t *tu =
            LCompilers::ASR::down_cast2<LCompilers::ASR::TranslationUnit_t>(asr_new0);
        LCompilers::fix_external_symbols(*tu, symtab);
        CHECK(LCompilers::asr_verify(*tu, true, diagnostics));
        return tu;
    };

    auto make_r10_array_buf = [](Allocator &al, const std::vector<long double> &vals) -> void* {
        if (vals.empty()) {
            return nullptr;
        }
        size_t n_bytes = vals.size() * sizeof(long double);
        uint8_t *buf = static_cast<uint8_t*>(al.alloc(n_bytes));
        std::memset(buf, 0, n_bytes);
        for (size_t i = 0; i < vals.size(); i++) {
            std::memcpy(buf + i * sizeof(long double), &vals[i],
                LCompilers::ASRUtils::real10_value_size);
        }
        return buf;
    };

    // (a) Round-trip ArrayConstant(Real(kind=10)) with special/boundary values
    // and an empty real(10) array constant.
    {
        const std::string src = R"""(
module real10_arr_roundtrip_mod
implicit none
real(10), parameter :: arr(11) = [ &
    0.0_10, 0.0_10, 0.0_10, 0.0_10, 0.0_10, &
    0.0_10, 0.0_10, 0.0_10, 0.0_10, 0.0_10, 0.0_10]
real(10), parameter :: empty_arr(0) = [real(10) ::]
integer, parameter :: sentinel = 91
end module
)""";
        const std::vector<long double> values = {
            0.0L,
            -0.0L,
            1.0L,
            -2.5L,
            3.14159265358979323846L,
            std::numeric_limits<long double>::min(),
            std::numeric_limits<long double>::max(),
            std::numeric_limits<long double>::denorm_min(),
            std::numeric_limits<long double>::infinity(),
            -std::numeric_limits<long double>::infinity(),
            std::numeric_limits<long double>::quiet_NaN(),
        };

        Allocator al_src(64*1024);
        LCompilers::ASR::TranslationUnit_t *tu = compile_module(al_src, src);
        auto *mod = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(
            tu->m_symtab->get_symbol("real10_arr_roundtrip_mod"));
        REQUIRE(mod != nullptr);
        auto *arr_var = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(
            mod->m_symtab->get_symbol("arr"));
        REQUIRE(arr_var != nullptr);
        auto *ac_val_src = LCompilers::ASR::down_cast<LCompilers::ASR::ArrayConstant_t>(
            arr_var->m_value);
        auto *ac_sym_src = LCompilers::ASR::down_cast<LCompilers::ASR::ArrayConstant_t>(
            arr_var->m_symbolic_value);
        ac_val_src->m_data = make_r10_array_buf(al_src, values);
        ac_val_src->m_n_data = static_cast<int64_t>(values.size() * sizeof(long double));
        ac_sym_src->m_data = make_r10_array_buf(al_src, values);
        ac_sym_src->m_n_data = static_cast<int64_t>(values.size() * sizeof(long double));

        std::string binary = LCompilers::serialize(*tu);

        Allocator al_dst(64*1024);
        LCompilers::ASR::TranslationUnit_t *tu2 = roundtrip_tu(al_dst, binary);
        auto *mod2 = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(
            tu2->m_symtab->get_symbol("real10_arr_roundtrip_mod"));
        REQUIRE(mod2 != nullptr);

        auto *sentinel = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(
            mod2->m_symtab->get_symbol("sentinel"));
        REQUIRE(sentinel != nullptr);
        CHECK(LCompilers::ASR::down_cast<LCompilers::ASR::IntegerConstant_t>(
            sentinel->m_value)->m_n == 91);

        auto *empty_var2 = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(
            mod2->m_symtab->get_symbol("empty_arr"));
        REQUIRE(empty_var2 != nullptr);
        auto *ac_empty = LCompilers::ASR::down_cast<LCompilers::ASR::ArrayConstant_t>(
            empty_var2->m_value);
        CHECK(ac_empty->m_n_data == 0);

        auto *arr_var2 = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(
            mod2->m_symtab->get_symbol("arr"));
        REQUIRE(arr_var2 != nullptr);
        auto *ac_val2 = LCompilers::ASR::down_cast<LCompilers::ASR::ArrayConstant_t>(
            arr_var2->m_value);
        auto *ac_sym2 = LCompilers::ASR::down_cast<LCompilers::ASR::ArrayConstant_t>(
            arr_var2->m_symbolic_value);
        REQUIRE(ac_val2->m_n_data == static_cast<int64_t>(values.size() * sizeof(long double)));
        REQUIRE(ac_sym2->m_n_data == static_cast<int64_t>(values.size() * sizeof(long double)));
        REQUIRE(ac_val2->m_data != nullptr);
        REQUIRE(ac_sym2->m_data != nullptr);

        LCompilers::ASR::ttype_t *elem_type = LCompilers::ASRUtils::extract_type(ac_val2->m_type);
        for (size_t i = 0; i < values.size(); i++) {
            long double expected = values[i];
            long double got_raw = LCompilers::ASRUtils::load_long_double(
                static_cast<const uint8_t*>(ac_val2->m_data) + i * sizeof(long double));
            long double got_sym = LCompilers::ASRUtils::load_long_double(
                static_cast<const uint8_t*>(ac_sym2->m_data) + i * sizeof(long double));
            LCompilers::ASR::expr_t *fetched =
                LCompilers::ASRUtils::fetch_ArrayConstant_value_helper(
                    al_dst, ac_val2->base.base.loc, ac_val2->m_data, elem_type,
                    static_cast<int64_t>(i));
            long double got_fetched = LCompilers::ASRUtils::real_constant_get_r10(
                LCompilers::ASR::down_cast<LCompilers::ASR::RealConstant_t>(fetched));

            if (std::isnan(expected)) {
                CHECK(std::isnan(got_raw));
                CHECK(std::isnan(got_sym));
                CHECK(std::isnan(got_fetched));
            } else if (std::isinf(expected)) {
                CHECK(std::isinf(got_raw));
                CHECK(std::signbit(got_raw) == std::signbit(expected));
                CHECK(std::isinf(got_sym));
                CHECK(std::signbit(got_sym) == std::signbit(expected));
                CHECK(std::isinf(got_fetched));
                CHECK(std::signbit(got_fetched) == std::signbit(expected));
            } else {
                CHECK(got_raw == expected);
                CHECK(std::signbit(got_raw) == std::signbit(expected));
                CHECK(got_sym == expected);
                CHECK(std::signbit(got_sym) == std::signbit(expected));
                CHECK(got_fetched == expected);
                CHECK(std::signbit(got_fetched) == std::signbit(expected));
            }
        }
    }

#ifdef WITH_LFORTRAN_BINARY_MODFILES
    // (b) Exact canonical 16-byte LE IEEE 754 binary128 wire bytes for each
    // element, and element count (not host sizeof(long double) byte count) on
    // the wire.
    {
        Allocator al(16*1024);
        LCompilers::Location loc{};
        LCompilers::ASR::ttype_t *i4_t = LCompilers::ASRUtils::TYPE(
            LCompilers::ASR::make_Integer_t(al, loc, 4));
        LCompilers::ASR::ttype_t *r10_t = LCompilers::ASRUtils::TYPE(
            LCompilers::ASR::make_Real_t(al, loc, 10));
        LCompilers::ASR::ttype_t *r16_t = LCompilers::ASRUtils::TYPE(
            LCompilers::ASR::make_Real_t(al, loc, 16));

        auto make_1d_type = [&](LCompilers::ASR::ttype_t *elem_t, int64_t len) {
            LCompilers::Vec<LCompilers::ASR::dimension_t> dims;
            dims.reserve(al, 1);
            LCompilers::ASR::dimension_t dim;
            dim.loc = loc;
            dim.m_start = LCompilers::ASRUtils::EXPR(
                LCompilers::ASR::make_IntegerConstant_t(al, loc, 1, i4_t));
            dim.m_length = LCompilers::ASRUtils::EXPR(
                LCompilers::ASR::make_IntegerConstant_t(al, loc, len, i4_t));
            dims.push_back(al, dim);
            return LCompilers::ASRUtils::TYPE(LCompilers::ASR::make_Array_t(
                al, loc, elem_t, dims.p, dims.n,
                LCompilers::ASR::array_physical_typeType::FixedSizeArray,
                LCompilers::ASR::memory_spaceType::Global));
        };

        const std::vector<long double> vals = {
            0.0L,
            -0.0L,
            1.0L,
            -2.5L,
            std::numeric_limits<long double>::infinity(),
            -std::numeric_limits<long double>::infinity(),
        };
        const std::vector<std::array<uint8_t, 16>> expected_elems = {
            {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00},
            {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x80},
            {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xff,0x3f},
            {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x40,0x00,0xc0},
            {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xff,0x7f},
            {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xff,0xff},
        };

        LCompilers::ASR::ttype_t *arr10_t = make_1d_type(r10_t, 6);
        LCompilers::ASR::ttype_t *arr16_t = make_1d_type(r16_t, 6);
        void *data10 = make_r10_array_buf(al, vals);
        uint8_t *data16 = static_cast<uint8_t*>(al.alloc(6 * 16));
        for (size_t i = 0; i < 6; i++) {
            std::memcpy(data16 + i * 16, expected_elems[i].data(), 16);
        }

        LCompilers::ASR::asr_t *ac10 = LCompilers::ASR::make_ArrayConstant_t(
            al, loc, static_cast<int64_t>(vals.size() * sizeof(long double)),
            data10, arr10_t, LCompilers::ASR::arraystorageType::ColMajor);
        LCompilers::ASR::asr_t *ac16 = LCompilers::ASR::make_ArrayConstant_t(
            al, loc, 6 * 16, data16, arr16_t,
            LCompilers::ASR::arraystorageType::ColMajor);

        std::string bin10 = LCompilers::serialize(*ac10);
        std::string bin16 = LCompilers::serialize(*ac16);
        // Same wire size regardless of host sizeof(long double).
        CHECK(bin10.size() == bin16.size());

        // Wire tail layout: <n_elems varint (0x06)> <6 * 16 binary128 bytes> <storage_format (0x00)>.
        const size_t payload_bytes = 6 * 16;
        REQUIRE(bin10.size() >= payload_bytes + 2);
        CHECK(static_cast<uint8_t>(bin10.back()) ==
            static_cast<uint8_t>(LCompilers::ASR::arraystorageType::ColMajor));
        const size_t payload_start = bin10.size() - 1 - payload_bytes;
        // Must encode element count (6), not host byte count (6 * sizeof(long double)).
        CHECK(static_cast<uint8_t>(bin10[payload_start - 1]) == 6u);
        for (size_t i = 0; i < 6; i++) {
            std::array<uint8_t, 16> elem_bytes{};
            std::memcpy(elem_bytes.data(), bin10.data() + payload_start + i * 16, 16);
            CHECK(elem_bytes == expected_elems[i]);
        }

        // Empty real(10) ArrayConstant: count varint is 0, no payload bytes.
        LCompilers::ASR::ttype_t *empty10_t = make_1d_type(r10_t, 0);
        LCompilers::ASR::ttype_t *empty16_t = make_1d_type(r16_t, 0);
        LCompilers::ASR::asr_t *ac10_empty = LCompilers::ASR::make_ArrayConstant_t(
            al, loc, 0, nullptr, empty10_t,
            LCompilers::ASR::arraystorageType::ColMajor);
        LCompilers::ASR::asr_t *ac16_empty = LCompilers::ASR::make_ArrayConstant_t(
            al, loc, 0, nullptr, empty16_t,
            LCompilers::ASR::arraystorageType::ColMajor);
        std::string bin10_empty = LCompilers::serialize(*ac10_empty);
        std::string bin16_empty = LCompilers::serialize(*ac16_empty);
        CHECK(bin10_empty.size() == bin16_empty.size());
        REQUIRE(bin10_empty.size() >= 2);
        CHECK(static_cast<uint8_t>(bin10_empty[bin10_empty.size() - 2]) == 0u);
    }

    // (c) Cross-architecture deserialization: patch canonical 16-byte LE
    // binary128 elements (including x87-precision/range values) into a
    // serialized module stream and verify clean deserialization and values.
    {
        const std::string src = R"""(
module real10_arr_cross_arch_mod
implicit none
real(10), parameter :: arr(6) = [ &
    1.0_10, 1.0_10, 1.0_10, 1.0_10, 1.0_10, 1.0_10]
integer, parameter :: sentinel = 42
end module
)""";
        Allocator al_src(64*1024);
        LCompilers::ASR::TranslationUnit_t *tu = compile_module(al_src, src);
        std::string base_binary = LCompilers::serialize(*tu);

        const std::string one_f128(
            "\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\xff\x3f", 16);
        std::string six_ones;
        for (int i = 0; i < 6; i++) {
            six_ones += one_f128;
        }

        const std::vector<std::array<uint8_t, 16>> cross_arch_elems = {
            // 1.0 + 2^-60 (needs >53-bit significand)
            {0x00,0x00,0x00,0x00,0x00,0x00,0x10,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xff,0x3f},
            // 2^2000 (exceeds binary64 max exponent)
            {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xcf,0x47},
            // 2^-2000 (below binary64 min subnormal)
            {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x2f,0x38},
            // -0.0
            {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x80},
            // -Inf
            {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xff,0xff},
            // Quiet NaN
            {0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x80,0xff,0x7f},
        };
        std::string replacement;
        for (const auto &elem : cross_arch_elems) {
            replacement.append(reinterpret_cast<const char*>(elem.data()), 16);
        }

        std::string patched = base_binary;
        size_t count = 0;
        size_t pos = 0;
        while ((pos = patched.find(six_ones, pos)) != std::string::npos) {
            REQUIRE(pos > 0);
            // Element count varint (6) immediately precedes the 6*16-byte payload.
            CHECK(static_cast<uint8_t>(patched[pos - 1]) == 6u);
            patched.replace(pos, six_ones.size(), replacement);
            pos += replacement.size();
            count++;
        }
        // Variable_t parameter's m_symbolic_value and m_value share the same
        // expr_t* node, which expression DAG deduplication writes once.
        REQUIRE(count == 1);

        Allocator al_dst(64*1024);
        LCompilers::ASR::TranslationUnit_t *tu2 = roundtrip_tu(al_dst, patched);
        auto *mod2 = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(
            tu2->m_symtab->get_symbol("real10_arr_cross_arch_mod"));
        REQUIRE(mod2 != nullptr);
        auto *sentinel = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(
            mod2->m_symtab->get_symbol("sentinel"));
        REQUIRE(sentinel != nullptr);
        CHECK(LCompilers::ASR::down_cast<LCompilers::ASR::IntegerConstant_t>(
            sentinel->m_value)->m_n == 42);

        auto *arr_var2 = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(
            mod2->m_symtab->get_symbol("arr"));
        REQUIRE(arr_var2 != nullptr);
        auto *ac2 = LCompilers::ASR::down_cast<LCompilers::ASR::ArrayConstant_t>(
            arr_var2->m_value);
        REQUIRE(ac2->m_n_data == static_cast<int64_t>(6 * sizeof(long double)));
        REQUIRE(ac2->m_data != nullptr);

        auto get_elem = [&](size_t idx) {
            return LCompilers::ASRUtils::load_long_double(
                static_cast<const uint8_t*>(ac2->m_data) + idx * sizeof(long double));
        };

        // 0: 1.0 + 2^-60
        if (LDBL_MANT_DIG >= 64) {
            CHECK(get_elem(0) == 1.0L + std::ldexp(1.0L, -60));
        } else {
            CHECK(get_elem(0) == 1.0L);
        }
        // 1: 2^2000
        if (LDBL_MAX_EXP >= 2001) {
            CHECK(get_elem(1) == std::ldexp(1.0L, 2000));
        } else {
            CHECK(std::isinf(get_elem(1)));
            CHECK(!std::signbit(get_elem(1)));
        }
        // 2: 2^-2000
        if (LDBL_MIN_EXP <= -1999) {
            CHECK(get_elem(2) == std::ldexp(1.0L, -2000));
        } else {
            CHECK(get_elem(2) == 0.0L);
            CHECK(!std::signbit(get_elem(2)));
        }
        // 3: -0.0
        CHECK(get_elem(3) == 0.0L);
        CHECK(std::signbit(get_elem(3)));
        // 4: -Inf
        CHECK(std::isinf(get_elem(4)));
        CHECK(std::signbit(get_elem(4)));
        // 5: Quiet NaN
        CHECK(std::isnan(get_elem(5)));
    }
#endif
}

#ifndef __EMSCRIPTEN__
TEST_CASE("ieee_arithmetic modfile real(10) constants are portable across targets") {
    // Runtime .mod files may be built on a host where real(10) has a 15-bit
    // exponent (x87 80-bit or IEEE binary128) and shipped to a target where
    // host long double is IEEE binary64 (e.g. osx-arm64 cross-compiled on
    // osx-64). Any host-folded real(10) TypeInquiry (such as tiny(x) or
    // huge(x)) or finite non-zero real(10) constant outside binary64 normal
    // range would differ across hosts and underflow/overflow on binary64 hosts.
    const std::string src = R"""(
program check_ieee_real10_constants
use, intrinsic :: ieee_arithmetic
end program
)""";
    Allocator al(256 * 1024);
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions co;
    co.po.runtime_library_dir = LFORTRAN_BUILD_RUNTIME_DIR;
    if (const char *env_dir = std::getenv("LFORTRAN_RUNTIME_LIBRARY_DIR");
            env_dir && env_dir[0] != '\0') {
        co.po.runtime_library_dir = env_dir;
    }
    LCompilers::LFortran::AST::TranslationUnit_t *ast0 =
        TRY(LCompilers::LFortran::parse(al, src, diagnostics, co));
    LCompilers::LocationManager lm;
    LCompilers::ASR::TranslationUnit_t *tu = TRY(LCompilers::LFortran::ast_to_asr(
        al, *ast0, diagnostics, nullptr, false, co, lm));
    auto *ieee_mod = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(
        tu->m_symtab->get_symbol("lfortran_intrinsic_ieee_arithmetic"));
    REQUIRE(ieee_mod != nullptr);

    struct Real10PortabilityChecker
            : public LCompilers::ASR::BaseWalkVisitor<Real10PortabilityChecker> {
        size_t real10_count = 0;
        size_t nonzero_finite_count = 0;
        size_t real10_type_inquiry_count = 0;
        bool has_dbl_min = false;

        void check_value(long double v) {
            real10_count++;
            if (std::isfinite(v) && v != 0.0L) {
                nonzero_finite_count++;
                long double a = std::fabs(v);
                CHECK(a >= static_cast<long double>(DBL_MIN));
                CHECK(a <= static_cast<long double>(DBL_MAX));
                if (v == static_cast<long double>(DBL_MIN)) {
                    has_dbl_min = true;
                }
            }
        }

        void visit_TypeInquiry(const LCompilers::ASR::TypeInquiry_t &x) {
            LCompilers::ASR::ttype_t *arg_t =
                LCompilers::ASRUtils::extract_type(x.m_arg_type);
            if (LCompilers::ASRUtils::is_real(*arg_t) &&
                    LCompilers::ASRUtils::extract_kind_from_ttype_t(arg_t) == 10) {
                real10_type_inquiry_count++;
            }
            LCompilers::ASR::BaseWalkVisitor<Real10PortabilityChecker>::visit_TypeInquiry(x);
        }

        void visit_RealConstant(const LCompilers::ASR::RealConstant_t &x) {
            if (LCompilers::ASRUtils::extract_kind_from_ttype_t(x.m_type) == 10) {
                check_value(LCompilers::ASRUtils::real_constant_get_r10(&x));
            }
        }

        void visit_ArrayConstant(const LCompilers::ASR::ArrayConstant_t &x) {
            LCompilers::ASR::ttype_t *elem_t =
                LCompilers::ASRUtils::extract_type(x.m_type);
            if (LCompilers::ASRUtils::is_real(*elem_t) &&
                    LCompilers::ASRUtils::extract_kind_from_ttype_t(elem_t) == 10 &&
                    x.m_data != nullptr && x.m_n_data > 0) {
                size_t n_elems =
                    static_cast<size_t>(x.m_n_data) / sizeof(long double);
                const uint8_t *bytes = static_cast<const uint8_t*>(x.m_data);
                for (size_t i = 0; i < n_elems; i++) {
                    check_value(LCompilers::ASRUtils::load_long_double(
                        bytes + i * sizeof(long double)));
                }
            }
        }
    };

    Real10PortabilityChecker mod_checker;
    mod_checker.visit_Module(*ieee_mod);
    CHECK(mod_checker.real10_count >= 10);
    CHECK(mod_checker.nonzero_finite_count >= 4);
    CHECK(mod_checker.real10_type_inquiry_count == 0);

    // xpieee_class and xpieee_is_normal guard their denormal loop with
    // real(tiny(0.0_8), kind=10) == DBL_MIN, which must survive serialization
    // without underflowing to 0.0 on binary64 hosts.
    for (const char *fn_name : {"xpieee_class", "xpieee_is_normal"}) {
        CAPTURE(fn_name);
        auto *fn = LCompilers::ASR::down_cast<LCompilers::ASR::Function_t>(
            ieee_mod->m_symtab->get_symbol(fn_name));
        REQUIRE(fn != nullptr);
        Real10PortabilityChecker fn_checker;
        fn_checker.visit_Function(*fn);
        CHECK(fn_checker.real10_count >= 1);
        CHECK(fn_checker.real10_type_inquiry_count == 0);
        CHECK(fn_checker.has_dbl_min);
    }
}
#endif

TEST_CASE("Continue-compilation recovery recomputes dependencies") {
    namespace ASR = LCompilers::ASR;
    const std::string prefix = R"(
module recovery_m
contains
logical function needs_real(x)
    real, intent(in) :: x
    needs_real = (x > 0.0)
end function
subroutine invalid()
)";
    const std::string suffix = R"(
end subroutine
subroutine valid()
    if (needs_real(1.0)) error stop 2
end subroutine
end module
)";
    for (const std::string statement : {
            "if (needs_real(1)) error stop 1\n",
            "block\nif (needs_real(1)) error stop 1\nend block\n",
            "associate(flag => 1)\nif (needs_real(1)) error stop 1\nend associate\n"}) {
        Allocator al(1024 * 1024);
        LCompilers::diag::Diagnostics diagnostics;
        LCompilers::CompilerOptions options;
        options.continue_compilation = true;
        auto parsed = LCompilers::LFortran::parse(al, prefix + statement + suffix,
            diagnostics, options);
        REQUIRE(parsed.ok);
        LCompilers::LocationManager lm;
        auto result = LCompilers::LFortran::ast_to_asr(
            al, *parsed.result, diagnostics, nullptr, false, options, lm);
        INFO(diagnostics.render2());
        REQUIRE(result.ok);
        CHECK(diagnostics.has_error());
        auto *module = ASR::down_cast<ASR::Module_t>(
            result.result->m_symtab->get_symbol("recovery_m"));
        auto *invalid = ASR::down_cast<ASR::Function_t>(
            module->m_symtab->get_symbol("invalid"));
        auto *valid = ASR::down_cast<ASR::Function_t>(
            module->m_symtab->get_symbol("valid"));
        CHECK(invalid->n_dependencies == 0);
        REQUIRE(valid->n_dependencies == 1);
        CHECK(std::string(valid->m_dependencies[0]) == "needs_real");
        LCompilers::diag::Diagnostics verified;
        CHECK(LCompilers::asr_verify(*result.result, true, verified));
    }
}

TEST_CASE("Association queries preserve unresolved imports") {
    using namespace LCompilers;
    Allocator al(4096);
    Location loc{1, 1};
    auto *scope = al.make_new<SymbolTable>(nullptr);
    auto *external = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
        al, loc, scope, s2c(al, "shared"), nullptr, s2c(al, "provider"),
        nullptr, 0, s2c(al, "shared"), ASR::accessType::Public));
    scope->add_symbol("shared", external);
    auto *variable = ASRUtils::EXPR(ASR::make_Var_t(al, loc, external));
    CHECK(ASRUtils::association_variable(variable) == nullptr);
    CHECK_FALSE(ASRUtils::association_is_definable(variable));
    CHECK_FALSE(ASRUtils::association_has_target(variable));
}

TEST_CASE("storage_typeType::Association verification and serialization") {
    using namespace LCompilers;
    Allocator al(1024 * 1024);
    Location loc{1, 1};

    auto *tu_symtab = al.make_new<SymbolTable>(nullptr);
    auto *prog_symtab = al.make_new<SymbolTable>(tu_symtab);

    // Base and Child derived types
    auto *int4 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
    auto *base_symtab = al.make_new<SymbolTable>(prog_symtab);
    auto *base_x = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
        al, loc, base_symtab, s2c(al, "x"), nullptr, 0, ASR::intentType::Local,
        nullptr, nullptr, ASR::storage_typeType::Default, int4, nullptr,
        ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false));
    base_symtab->add_symbol("x", base_x);
    Vec<ASR::ttype_t*> base_member_types; base_member_types.reserve(al, 1);
    base_member_types.push_back(al, int4);
    Vec<char*> base_members; base_members.reserve(al, 1);
    base_members.push_back(al, s2c(al, "x"));
    auto *base_struct_type = ASRUtils::TYPE(ASR::make_StructType_t(
        al, loc, base_member_types.p, base_member_types.size(), nullptr, 0, true, false));
    auto *base_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Struct_t(
        al, loc, base_symtab, s2c(al, "base"), base_struct_type,
        nullptr, 0, base_members.p, base_members.size(), nullptr, 0,
        ASR::abiType::Source, ASR::accessType::Public, false, false, false,
        nullptr, 0, nullptr, nullptr, nullptr, 0, nullptr));
    prog_symtab->add_symbol("base", base_sym);

    auto *child_symtab = al.make_new<SymbolTable>(prog_symtab);
    auto *child_y = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
        al, loc, child_symtab, s2c(al, "y"), nullptr, 0, ASR::intentType::Local,
        nullptr, nullptr, ASR::storage_typeType::Default, int4, nullptr,
        ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false));
    child_symtab->add_symbol("y", child_y);
    Vec<ASR::ttype_t*> child_member_types; child_member_types.reserve(al, 1);
    child_member_types.push_back(al, int4);
    Vec<char*> child_members; child_members.reserve(al, 1);
    child_members.push_back(al, s2c(al, "y"));
    auto *child_struct_type = ASRUtils::TYPE(ASR::make_StructType_t(
        al, loc, child_member_types.p, child_member_types.size(), nullptr, 0, true, false));
    auto *child_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Struct_t(
        al, loc, child_symtab, s2c(al, "child"), child_struct_type,
        nullptr, 0, child_members.p, child_members.size(), nullptr, 0,
        ASR::abiType::Source, ASR::accessType::Public, false, false, false,
        nullptr, 0, nullptr, base_sym, nullptr, 0, nullptr));
    prog_symtab->add_symbol("child", child_sym);

    auto *other_symtab = al.make_new<SymbolTable>(prog_symtab);
    auto *other_struct_type = ASRUtils::TYPE(ASR::make_StructType_t(
        al, loc, nullptr, 0, nullptr, 0, true, false));
    auto *other_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Struct_t(
        al, loc, other_symtab, s2c(al, "other"), other_struct_type,
        nullptr, 0, nullptr, 0, nullptr, 0,
        ASR::abiType::Source, ASR::accessType::Public, false, false, false,
        nullptr, 0, nullptr, base_sym, nullptr, 0, nullptr));
    prog_symtab->add_symbol("other", other_sym);

    // Helper subroutines for call verification tests
    auto make_helper = [&](const char *name, ASR::ttype_t *param_type,
            ASR::intentType intent) -> ASR::symbol_t* {
        auto *fs = al.make_new<SymbolTable>(prog_symtab);
        auto *param = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
            al, loc, fs, s2c(al, "a"), nullptr, 0, intent, nullptr, nullptr,
            ASR::storage_typeType::Default, param_type,
            ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(param_type)) ? child_sym : nullptr,
            ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false));
        fs->add_symbol("a", param);
        Vec<ASR::expr_t*> args; args.reserve(al, 1);
        args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, param)));
        Vec<ASR::ttype_t*> arg_types; arg_types.reserve(al, 1);
        arg_types.push_back(al, param_type);
        auto *ftype = ASRUtils::TYPE(ASR::make_FunctionType_t(
            al, loc, arg_types.p, arg_types.size(), nullptr,
            ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr,
            false, false, false, false, false, nullptr, 0, false,
            ASR::exec_spaceType::Host));
        auto *fn = ASR::down_cast<ASR::symbol_t>(ASR::make_Function_t(
            al, loc, fs, s2c(al, name), ftype, nullptr, 0, args.p, args.size(),
            nullptr, 0, nullptr, ASR::accessType::Public, true, true, nullptr, nullptr, nullptr));
        prog_symtab->add_symbol(name, fn);
        return fn;
    };
    auto *sub_out_int = make_helper("sub_out_int", int4, ASR::intentType::Out);
    auto *sub_alloc_child = make_helper("sub_alloc_child",
        ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc, child_struct_type)),
        ASR::intentType::InOut);

    // Build a subroutine `check(b_mut, b_ro)` with an AssociateBlock holding
    // a SelectType whose TypeStmtName guard binds an Association variable.
    auto *sub_symtab = al.make_new<SymbolTable>(prog_symtab);
    auto *class_base = ASRUtils::TYPE(ASR::make_StructType_t(
        al, loc, base_member_types.p, base_member_types.size(), nullptr, 0, false, false));
    auto *b_mut_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
        al, loc, sub_symtab, s2c(al, "b_mut"), nullptr, 0, ASR::intentType::InOut,
        nullptr, nullptr, ASR::storage_typeType::Default, class_base, base_sym,
        ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required,
        false, true, false));
    sub_symtab->add_symbol("b_mut", b_mut_sym);
    auto *b_ro_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
        al, loc, sub_symtab, s2c(al, "b_ro"), nullptr, 0, ASR::intentType::In,
        nullptr, nullptr, ASR::storage_typeType::Default, class_base, base_sym,
        ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required,
        false, false, false));
    sub_symtab->add_symbol("b_ro", b_ro_sym);

    auto make_select_scope = [&](const char *scope_name, const char *guard_name,
            const char *alias_name, ASR::symbol_t *selector_sym,
            ASR::intentType alias_intent, bool alias_target,
            ASR::Variable_t **out_alias, ASR::Block_t **out_guard,
            ASR::TypeStmtName_t **out_type_stmt) -> ASR::stmt_t* {
        auto *outer_symtab = al.make_new<SymbolTable>(sub_symtab);
        auto *guard_symtab = al.make_new<SymbolTable>(outer_symtab);
        auto *alias_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
            al, loc, guard_symtab, s2c(al, alias_name), nullptr, 0, alias_intent,
            nullptr, nullptr, ASR::storage_typeType::Association, child_struct_type,
            child_sym, ASR::abiType::Source, ASR::accessType::Private,
            ASR::presenceType::Required, false, alias_target, false));
        guard_symtab->add_symbol(alias_name, alias_sym);
        auto *alias_var = ASRUtils::EXPR(ASR::make_Var_t(al, loc, alias_sym));
        auto *selector_var = ASRUtils::EXPR(ASR::make_Var_t(al, loc, selector_sym));
        auto *cast_expr = ASRUtils::EXPR(ASR::make_Cast_t(
            al, loc, selector_var, ASR::cast_kindType::ClassToStruct,
            child_struct_type, nullptr, alias_var));
        auto *assoc_stmt = ASRUtils::STMT(ASR::make_Associate_t(
            al, loc, alias_var, cast_expr, ASR::pointer_bounds_formType::NoPointerBounds));
        Vec<ASR::stmt_t*> guard_body; guard_body.reserve(al, 1);
        guard_body.push_back(al, assoc_stmt);
        auto *guard_block = ASR::down_cast<ASR::symbol_t>(ASR::make_Block_t(
            al, loc, guard_symtab, s2c(al, guard_name), guard_body.p, guard_body.size()));
        outer_symtab->add_symbol(guard_name, guard_block);
        Vec<ASR::stmt_t*> type_body; type_body.reserve(al, 1);
        type_body.push_back(al, ASRUtils::STMT(ASR::make_BlockCall_t(
            al, loc, -1, guard_block)));
        auto *type_stmt = ASR::down_cast<ASR::type_stmt_t>(ASR::make_TypeStmtName_t(
            al, loc, child_sym, type_body.p, type_body.size()));
        Vec<ASR::type_stmt_t*> guards; guards.reserve(al, 1);
        guards.push_back(al, type_stmt);
        auto *select_stmt = ASRUtils::STMT(ASR::make_SelectType_t(
            al, loc, selector_var, nullptr, guards.p, guards.size(), nullptr, 0));
        Vec<ASR::stmt_t*> outer_body; outer_body.reserve(al, 1);
        outer_body.push_back(al, select_stmt);
        auto *outer_block = ASR::down_cast<ASR::symbol_t>(ASR::make_AssociateBlock_t(
            al, loc, outer_symtab, s2c(al, scope_name), outer_body.p, outer_body.size()));
        sub_symtab->add_symbol(scope_name, outer_block);
        *out_alias = ASR::down_cast<ASR::Variable_t>(alias_sym);
        *out_guard = ASR::down_cast<ASR::Block_t>(guard_block);
        *out_type_stmt = ASR::down_cast<ASR::TypeStmtName_t>(type_stmt);
        return ASRUtils::STMT(ASR::make_AssociateBlockCall_t(al, loc, outer_block));
    };

    ASR::Variable_t *mut_alias = nullptr, *ro_alias = nullptr;
    ASR::Block_t *mut_guard = nullptr, *ro_guard = nullptr;
    ASR::TypeStmtName_t *mut_type_stmt = nullptr, *ro_type_stmt = nullptr;

    Vec<ASR::stmt_t*> sub_body; sub_body.reserve(al, 2);
    sub_body.push_back(al, make_select_scope("scope_mut", "guard_mut", "c_mut",
        b_mut_sym, ASR::intentType::Local, true, &mut_alias, &mut_guard, &mut_type_stmt));
    sub_body.push_back(al, make_select_scope("scope_ro", "guard_ro", "c_ro",
        b_ro_sym, ASR::intentType::In, false, &ro_alias, &ro_guard, &ro_type_stmt));

    Vec<ASR::expr_t*> sub_args; sub_args.reserve(al, 2);
    sub_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, b_mut_sym)));
    sub_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, b_ro_sym)));
    Vec<ASR::ttype_t*> sub_arg_types; sub_arg_types.reserve(al, 2);
    sub_arg_types.push_back(al, class_base);
    sub_arg_types.push_back(al, class_base);
    auto *sub_ftype = ASRUtils::TYPE(ASR::make_FunctionType_t(
        al, loc, sub_arg_types.p, sub_arg_types.size(), nullptr,
        ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr,
        false, false, false, false, false, nullptr, 0, false,
        ASR::exec_spaceType::Host));
    auto *sub_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Function_t(
        al, loc, sub_symtab, s2c(al, "check"), sub_ftype, nullptr, 0,
        sub_args.p, sub_args.size(), sub_body.p, sub_body.size(),
        nullptr, ASR::accessType::Public, true, true, nullptr, nullptr, nullptr));
    prog_symtab->add_symbol("check", sub_sym);

    auto *prog_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Program_t(
        al, loc, prog_symtab, s2c(al, "assoc_test"), nullptr, 0, nullptr, 0, nullptr));
    tu_symtab->add_symbol("assoc_test", prog_sym);
    auto *tu = ASR::down_cast2<ASR::TranslationUnit_t>(ASR::make_TranslationUnit_t(
        al, loc, tu_symtab, nullptr, 0, nullptr));

    LCompilers::diag::Diagnostics valid_diag;
    CHECK(LCompilers::asr_verify(*tu, true, valid_diag));
    INFO(valid_diag.render2());

    // Binary and both text serialization forms preserve Association storage
    {
        SymbolTable imports(nullptr);
        auto binary = LCompilers::serialize(*tu);
        auto *loaded = ASR::down_cast2<ASR::TranslationUnit_t>(
            LCompilers::deserialize_asr(al, binary, true, imports, 0));
        LCompilers::diag::Diagnostics d;
        CHECK(LCompilers::asr_verify(*loaded, true, d));
        for (auto form : {ASRTextForm::Named, ASRTextForm::Positional}) {
            ASRTextOptions opts;
            opts.form = form;
            std::string text = asr_to_text(*tu, opts);
            LCompilers::LocationManager lm;
            LCompilers::diag::Diagnostics parse_d;
            auto parsed = asr_from_text(al, text, "assoc_test.asr", lm, parse_d);
            INFO(parse_d.render2());
            REQUIRE(parsed.ok);
            LCompilers::diag::Diagnostics verify_d;
            CHECK(LCompilers::asr_verify(*parsed.result, true, verify_d));
        }
    }

    // Allocated rejects an Association variable with a specific diagnostic
    {
        Vec<ASR::expr_t*> alloc_args; alloc_args.reserve(al, 1);
        alloc_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, &mut_alias->base)));
        LCompilers::diag::Diagnostics alloc_diag;
        CHECK(ASRUtils::Allocated::create_Allocated(al, loc, alloc_args, alloc_diag) == nullptr);
        REQUIRE(!alloc_diag.diagnostics.empty());
        CHECK(alloc_diag.diagnostics.back().message ==
            "allocated requires an allocatable variable, not a construct association");
    }

    auto rejects = [&](const std::string &code) {
        LCompilers::diag::Diagnostics invalid;
        CHECK_FALSE(LCompilers::asr_verify(*tu, true, invalid));
        INFO(invalid.render2());
        REQUIRE(!invalid.diagnostics.empty());
        CHECK(invalid.diagnostics.back().code == code);
    };

    SUBCASE("rejects pointer-typed Association storage") {
        mut_alias->m_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, child_struct_type));
        rejects("asr.verify.association.storage");
    }
    SUBCASE("rejects mutable Association of intent(in) selector") {
        ro_alias->m_intent = ASR::intentType::Local;
        rejects("asr.verify.association.definable");
    }
    SUBCASE("rejects TARGET on Association from non-target selector") {
        ro_alias->m_target_attr = true;
        rejects("asr.verify.association.target");
    }
    SUBCASE("rejects mismatched SELECT TYPE guard") {
        mut_type_stmt->m_sym = other_sym;
        rejects("asr.verify.association.guarded_type");
    }
    SUBCASE("rejects assignment to read-only Association subobject") {
        auto *ro_y = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
            al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, &ro_alias->base)),
            child_y, int4, nullptr));
        auto *one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1, int4));
        Vec<ASR::stmt_t*> body; body.reserve(al, 2);
        body.push_back(al, ro_guard->m_body[0]);
        body.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(
            al, loc, ro_y, one, nullptr, false, false, false, false)));
        ro_guard->m_body = body.p; ro_guard->n_body = body.size();
        rejects("asr.verify.association.definable");
    }
    SUBCASE("rejects read-only Association as intent(out) call actual") {
        auto *ro_y = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
            al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, &ro_alias->base)),
            child_y, int4, nullptr));
        Vec<ASR::call_arg_t> cargs; cargs.reserve(al, 1);
        ASR::call_arg_t carg; carg.loc = loc; carg.m_value = ro_y;
        cargs.push_back(al, carg);
        Vec<ASR::stmt_t*> body; body.reserve(al, 2);
        body.push_back(al, ro_guard->m_body[0]);
        body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
            al, loc, sub_out_int, nullptr, cargs.p, cargs.size(), nullptr, false)));
        ro_guard->m_body = body.p; ro_guard->n_body = body.size();
        rejects("asr.verify.association.definable");
    }
    SUBCASE("rejects Association passed to allocatable dummy") {
        Vec<ASR::call_arg_t> cargs; cargs.reserve(al, 1);
        ASR::call_arg_t carg; carg.loc = loc;
        carg.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, &mut_alias->base));
        cargs.push_back(al, carg);
        Vec<ASR::stmt_t*> body; body.reserve(al, 2);
        body.push_back(al, mut_guard->m_body[0]);
        body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
            al, loc, sub_alloc_child, nullptr, cargs.p, cargs.size(), nullptr, false)));
        mut_guard->m_body = body.p; mut_guard->n_body = body.size();
        rejects("asr.verify.association.actual_attributes");
    }
    SUBCASE("rejects ExplicitDeallocate of Association") {
        Vec<ASR::expr_t*> vars; vars.reserve(al, 1);
        vars.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, &mut_alias->base)));
        Vec<ASR::stmt_t*> body; body.reserve(al, 2);
        body.push_back(al, mut_guard->m_body[0]);
        body.push_back(al, ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
            al, loc, vars.p, vars.size(), nullptr, nullptr)));
        mut_guard->m_body = body.p; mut_guard->n_body = body.size();
        rejects("asr.verify.association.deallocate");
    }
    SUBCASE("rejects Nullify of Association") {
        Vec<ASR::expr_t*> vars; vars.reserve(al, 1);
        vars.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, &mut_alias->base)));
        Vec<ASR::stmt_t*> body; body.reserve(al, 2);
        body.push_back(al, mut_guard->m_body[0]);
        body.push_back(al, ASRUtils::STMT(ASR::make_Nullify_t(
            al, loc, vars.p, vars.size())));
        mut_guard->m_body = body.p; mut_guard->n_body = body.size();
        rejects("asr.verify.association.pointer_attribute");
    }
    SUBCASE("rejects read-only Association in FileRead iostat") {
        auto *ro_y = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
            al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, &ro_alias->base)),
            child_y, int4, nullptr));
        auto *unit = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 10, int4));
        Vec<ASR::stmt_t*> body; body.reserve(al, 2);
        body.push_back(al, ro_guard->m_body[0]);
        body.push_back(al, ASRUtils::STMT(ASR::make_FileRead_t(
            al, loc, 0, unit, nullptr, nullptr, ro_y, nullptr, nullptr,
            nullptr, nullptr, nullptr, 0, nullptr, false, nullptr,
            nullptr, nullptr, nullptr)));
        ro_guard->m_body = body.p; ro_guard->n_body = body.size();
        rejects("asr.verify.association.definable");
    }
}

TEST_CASE("Inherited assignment retains concrete or dynamic binding") {
    namespace ASR = LCompilers::ASR;
    namespace ASRUtils = LCompilers::ASRUtils;
    const std::string source = R"(
module inherited_assignment_m
type, abstract :: base
contains
    procedure(signature), deferred :: assign
    generic :: assignment(=) => assign
end type
abstract interface
    subroutine signature(self, other)
        import base
        class(base), intent(inout) :: self
        class(base), intent(in) :: other
    end subroutine
end interface
type, extends(base) :: child
contains
    procedure :: assign => assign_child
end type
type, extends(child) :: descendant
end type
contains
subroutine assign_child(self, other)
    class(child), intent(inout) :: self
    class(base), intent(in) :: other
end subroutine
end module
)";
    asr_ser(source);
    asr_mod(source);
    Allocator al(1024 * 1024);
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions options;
    auto parsed = LCompilers::LFortran::parse(al, source, diagnostics, options);
    REQUIRE(parsed.ok);
    LCompilers::LocationManager lm;
    auto result = LCompilers::LFortran::ast_to_asr(
        al, *parsed.result, diagnostics, nullptr, false, options, lm);
    INFO(diagnostics.render2());
    REQUIRE(result.ok);
    auto* scope = ASR::down_cast<ASR::Module_t>(
        result.result->m_symtab->get_symbol("inherited_assignment_m"))->m_symtab;
    auto* base = ASR::down_cast<ASR::Struct_t>(scope->get_symbol("base"));
    auto* child = ASR::down_cast<ASR::Struct_t>(scope->get_symbol("child"));
    auto* descendant = ASR::down_cast<ASR::Struct_t>(scope->get_symbol("descendant"));
    auto* override = ASR::down_cast<ASR::Function_t>(scope->get_symbol("assign_child"));
    auto* binding = ASR::down_cast<ASR::StructMethodDeclaration_t>(
        child->m_symtab->get_symbol("assign"));
    auto exact = ASRUtils::resolve_struct_defined_assignment(child, false);
    CHECK(exact.procedure == override);
    CHECK(exact.dispatch_binding == nullptr);
    auto inherited = ASRUtils::resolve_struct_defined_assignment(descendant, false);
    CHECK(inherited.procedure == override);
    CHECK(inherited.dispatch_binding == nullptr);
    auto dynamic = ASRUtils::resolve_struct_defined_assignment(child, true);
    CHECK(dynamic.procedure == override);
    CHECK(dynamic.dispatch_binding == binding);
    auto abstract = ASRUtils::resolve_struct_defined_assignment(base, false);
    CHECK(abstract.procedure == nullptr);
    CHECK(abstract.dispatch_binding == nullptr);
    auto deferred = ASRUtils::resolve_struct_defined_assignment(base, true);
    CHECK(deferred.procedure == ASR::down_cast<ASR::Function_t>(
        scope->get_symbol("signature")));
    REQUIRE(deferred.dispatch_binding);
    CHECK(deferred.dispatch_binding->m_is_deferred);
}

TEST_CASE("Symbol copying remaps complete declarations without capturing host symbols") {
    namespace ASR = LCompilers::ASR;
    namespace ASRUtils = LCompilers::ASRUtils;
    const std::string source = R"(
module copy_declarations_m
implicit none
integer :: host_n
type :: Bounds
    integer :: n
end type
contains
function original(n, a, btext, box) result(r)
    integer, intent(in) :: n(1), a(n(1))
    character(len=n(1)), intent(in) :: btext
    type(Bounds), intent(in) :: box
    integer :: r(n(1)), member(box%n), host_bound(host_n)
    integer, parameter :: zseed = 3, aseed = zseed + 1
    r = a
    block
        integer :: early(n(1))
        early = a
    end block
end function
end module
)";
    Allocator al(1024 * 1024);
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions options;
    auto parsed = LCompilers::LFortran::parse(al, source, diagnostics, options);
    REQUIRE(parsed.ok);
    LCompilers::LocationManager lm;
    auto result = LCompilers::LFortran::ast_to_asr(
        al, *parsed.result, diagnostics, nullptr, false, options, lm);
    REQUIRE(result.ok);
    auto *module = ASR::down_cast<ASR::Module_t>(
        result.result->m_symtab->get_symbol("copy_declarations_m"));
    auto *original = ASR::down_cast<ASR::Function_t>(
        module->m_symtab->get_symbol("original"));
    auto *original_a = ASRUtils::EXPR2VAR(original->m_args[1]);
    original_a->m_codims = al.allocate<ASR::codimension_t>(1);
    original_a->n_codims = 1;
    original_a->m_codims[0].loc = original_a->base.base.loc;
    original_a->m_codims[0].m_start =
        ASR::down_cast<ASR::Array_t>(original_a->m_type)->m_dims[0].m_length;
    original_a->m_codims[0].m_end = nullptr;
    original_a->m_codims[0].m_end_star = ASR::codimension_typeType::CodimensionStar;
    ASRUtils::SymbolDuplicator duplicator(al);
    auto *copy = ASR::down_cast<ASR::Function_t>(
        duplicator.duplicate_Function(original, module->m_symtab));
    copy->m_name = LCompilers::s2c(al, "copied");
    module->m_symtab->add_symbol("copied", &copy->base);
    auto variable = [](LCompilers::SymbolTable *scope, const std::string &name) {
        return ASR::down_cast<ASR::Variable_t>(scope->get_symbol(name));
    };
    auto length = [&](LCompilers::SymbolTable *scope, const std::string &name) {
        return ASR::down_cast<ASR::Array_t>(variable(scope, name)->m_type)->m_dims[0].m_length;
    };
    for (auto *procedure : {original, copy}) {
        auto *scope = procedure->m_symtab;
        auto *n = scope->get_symbol("n");
        for (const std::string name : {"a", "r"}) {
            auto *bound = ASR::down_cast<ASR::ArrayItem_t>(length(scope, name));
            CHECK(ASR::down_cast<ASR::Var_t>(bound->m_v)->m_v == n);
        }
        auto *codim = ASR::down_cast<ASR::ArrayItem_t>(
            variable(scope, "a")->m_codims[0].m_start);
        CHECK(ASR::down_cast<ASR::Var_t>(codim->m_v)->m_v == n);
        auto *text = ASR::down_cast<ASR::String_t>(variable(scope, "btext")->m_type);
        CHECK(ASR::down_cast<ASR::Var_t>(
            ASR::down_cast<ASR::ArrayItem_t>(text->m_len)->m_v)->m_v == n);
        auto *initializer = ASR::down_cast<ASR::IntegerBinOp_t>(
            variable(scope, "aseed")->m_symbolic_value);
        CHECK(ASR::down_cast<ASR::Var_t>(initializer->m_left)->m_v ==
            scope->get_symbol("zseed"));
        auto *member = ASR::down_cast<ASR::StructInstanceMember_t>(length(scope, "member"));
        CHECK(ASR::down_cast<ASR::Var_t>(member->m_v)->m_v == scope->get_symbol("box"));
        CHECK(ASRUtils::symbol_get_past_external(member->m_m) ==
            ASR::down_cast<ASR::Struct_t>(module->m_symtab->get_symbol("bounds"))->
                m_symtab->get_symbol("n"));
        CHECK(ASRUtils::symbol_get_past_external(variable(scope, "box")->m_type_declaration) ==
            module->m_symtab->get_symbol("bounds"));
        CHECK(ASR::down_cast<ASR::Var_t>(length(scope, "host_bound"))->m_v ==
            module->m_symtab->get_symbol("host_n"));
        size_t blocks = 0;
        for (const auto &entry : scope->get_scope()) {
            if (!ASR::is_a<ASR::Block_t>(*entry.second)) continue;
            blocks++;
            auto *block = ASR::down_cast<ASR::Block_t>(entry.second);
            auto *bound = ASR::down_cast<ASR::ArrayItem_t>(length(block->m_symtab, "early"));
            CHECK(ASR::down_cast<ASR::Var_t>(bound->m_v)->m_v == n);
        }
        CHECK(blocks == 1);
    }
    CHECK(copy->m_symtab->get_symbol("n") != original->m_symtab->get_symbol("n"));
    CHECK(LCompilers::asr_verify(*result.result, true, diagnostics));
    LCompilers::SymbolTable symtab(nullptr);
    auto *roundtrip = ASR::down_cast2<ASR::TranslationUnit_t>(
        LCompilers::deserialize_asr(
            al, LCompilers::serialize(*result.result), true, symtab, 0));
    fix_external_symbols(*roundtrip, symtab);
    CHECK(LCompilers::asr_verify(*roundtrip, true, diagnostics));

    auto *destination = al.make_new<LCompilers::SymbolTable>(module->m_symtab);
    duplicator.duplicate_symbol(module->m_symtab->get_symbol("host_n"), destination);
    duplicator.duplicate_SymbolTable(original->m_symtab, destination);
    CHECK(ASR::down_cast<ASR::Var_t>(length(destination, "host_bound"))->m_v ==
        module->m_symtab->get_symbol("host_n"));
    CHECK(destination->get_symbol("host_n") != module->m_symtab->get_symbol("host_n"));
}

TEST_CASE("SymbolDuplicator remaps generic and operator specifics without aliasing") {
    namespace ASR = LCompilers::ASR;
    namespace ASRUtils = LCompilers::ASRUtils;
    const std::string source = R"(
module dup_generic_a
    implicit none
    type :: t
        integer :: x = 0
    end type t
    interface g
        module procedure g0
    end interface g
    interface operator(.op.)
        module procedure op0
    end interface operator(.op.)
contains
    subroutine g0()
    end subroutine g0
    function op0(lhs, rhs) result(res)
        type(t), intent(in) :: lhs, rhs
        type(t) :: res
        res%x = lhs%x + rhs%x
    end function op0
end module dup_generic_a

module dup_generic_b
    implicit none
    abstract interface
        subroutine iface()
            use dup_generic_a
        end subroutine iface
    end interface
end module dup_generic_b
)";
    Allocator al(1024 * 1024);
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions options;
    auto parsed = LCompilers::LFortran::parse(al, source, diagnostics, options);
    REQUIRE(parsed.ok);
    LCompilers::LocationManager lm;
    auto result = LCompilers::LFortran::ast_to_asr(
        al, *parsed.result, diagnostics, nullptr, false, options, lm);
    REQUIRE(result.ok);
    auto *mod_b = ASR::down_cast<ASR::Module_t>(
        result.result->m_symtab->get_symbol("dup_generic_b"));
    auto *orig = ASR::down_cast<ASR::Function_t>(
        mod_b->m_symtab->get_symbol("iface"));
    ASRUtils::SymbolDuplicator duplicator(al);
    auto *copy = ASR::down_cast<ASR::Function_t>(
        duplicator.duplicate_Function(orig, mod_b->m_symtab));
    REQUIRE(copy != nullptr);
    copy->m_name = LCompilers::s2c(al, "iface_copy");
    mod_b->m_symtab->add_symbol("iface_copy", &copy->base);

    auto *orig_g_sym = orig->m_symtab->get_symbol("g");
    auto *copy_g_sym = copy->m_symtab->get_symbol("g");
    REQUIRE(orig_g_sym != nullptr);
    REQUIRE(copy_g_sym != nullptr);
    auto *orig_g = ASR::down_cast<ASR::GenericProcedure_t>(orig_g_sym);
    auto *copy_g = ASR::down_cast<ASR::GenericProcedure_t>(copy_g_sym);
    REQUIRE(orig_g->n_procs == 1);
    REQUIRE(copy_g->n_procs == 1);
    CHECK(orig_g->m_procs != copy_g->m_procs);
    CHECK(ASRUtils::symbol_parent_symtab(orig_g->m_procs[0]) == orig->m_symtab);
    CHECK(ASRUtils::symbol_parent_symtab(copy_g->m_procs[0]) == copy->m_symtab);

    auto *orig_op_sym = orig->m_symtab->get_symbol("~~op");
    auto *copy_op_sym = copy->m_symtab->get_symbol("~~op");
    REQUIRE(orig_op_sym != nullptr);
    REQUIRE(copy_op_sym != nullptr);
    auto *orig_op = ASR::down_cast<ASR::CustomOperator_t>(orig_op_sym);
    auto *copy_op = ASR::down_cast<ASR::CustomOperator_t>(copy_op_sym);
    REQUIRE(orig_op->n_procs == 1);
    REQUIRE(copy_op->n_procs == 1);
    CHECK(orig_op->m_procs != copy_op->m_procs);
    CHECK(ASRUtils::symbol_parent_symtab(orig_op->m_procs[0]) == orig->m_symtab);
    CHECK(ASRUtils::symbol_parent_symtab(copy_op->m_procs[0]) == copy->m_symtab);

    CHECK(LCompilers::asr_verify(*result.result, true, diagnostics));
}

TEST_CASE("ArrayConstant element expressions retain referenced symbols in collectors") {
    namespace ASR = LCompilers::ASR;
    namespace ASRUtils = LCompilers::ASRUtils;
    using LCompilers::s2c;
    using LCompilers::Vec;
    using LCompilers::SymbolTable;
    using LCompilers::Location;
    using LCompilers::LocationManager;

    auto make_minimal_lm = []() {
        LocationManager lm;
        lm.file_ends.push_back(0);
        LocationManager::FileLocations file;
        file.out_start.push_back(0);
        file.in_start.push_back(0);
        file.in_newlines.push_back(0);
        file.in_filename = "test.f90";
        file.current_line = 1;
        file.preprocessor = false;
        file.out_start0.push_back(0);
        file.in_start0.push_back(0);
        file.in_size0.push_back(0);
        file.interval_type0.push_back(0);
        file.in_newlines0.push_back(0);
        lm.files.push_back(file);
        return lm;
    };

    auto make_1d_dims = [](Allocator &al, const Location &loc, ASR::ttype_t *int4, int64_t len) {
        Vec<ASR::dimension_t> dims;
        dims.reserve(al, 1);
        ASR::dimension_t d;
        d.loc = loc;
        d.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1, int4));
        d.m_length = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, len, int4));
        dims.push_back(al, d);
        return dims;
    };

    SUBCASE("LoadedModDirectRefCollector retains loaded module via StructType ArrayConstant") {
        Allocator al(64 * 1024);
        Location loc{};
        SymbolTable::reset_global_counter();
        auto *tu_symtab = al.make_new<SymbolTable>(nullptr);
        auto *mod_symtab = al.make_new<SymbolTable>(tu_symtab);
        auto *struct_symtab = al.make_new<SymbolTable>(mod_symtab);
        auto *prog_symtab = al.make_new<SymbolTable>(tu_symtab);

        ASR::ttype_t *int4 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        auto *x_member = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(
            al, loc, struct_symtab, s2c(al, "x"), nullptr, 0,
            ASR::intentType::Local, nullptr, nullptr,
            ASR::storage_typeType::Default, int4, nullptr,
            ASR::abiType::Source, ASR::accessType::Public,
            ASR::presenceType::Required, false, false, false, nullptr,
            false, false, false, ASR::pass_attrType::NotMethod, nullptr,
            nullptr, 0));
        struct_symtab->add_symbol("x", x_member);

        Vec<ASR::ttype_t*> member_types;
        member_types.reserve(al, 1);
        member_types.push_back(al, int4);
        ASR::ttype_t *struct_type = ASRUtils::TYPE(ASR::make_StructType_t(
            al, loc, member_types.p, member_types.size(), nullptr, 0, true, false));
        Vec<char*> member_names;
        member_names.reserve(al, 1);
        member_names.push_back(al, s2c(al, "x"));

        auto *struct_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Struct_t(
            al, loc, struct_symtab, s2c(al, "s"), struct_type, nullptr, 0,
            member_names.p, member_names.size(), nullptr, 0,
            ASR::abiType::Source, ASR::accessType::Public,
            false, false, false, nullptr, 0, nullptr, nullptr, nullptr, 0));
        mod_symtab->add_symbol("s", struct_sym);

        auto *mod_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Module_t(
            al, loc, mod_symtab, s2c(al, "loaded_m"), nullptr, nullptr, 0,
            /*a_loaded_from_mod=*/true, /*a_intrinsic=*/false, false, false, nullptr));
        tu_symtab->add_symbol("loaded_m", mod_sym);

        Vec<ASR::call_arg_t> sc_args;
        sc_args.reserve(al, 1);
        ASR::call_arg_t arg0;
        arg0.loc = loc;
        arg0.m_value = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 42, int4));
        arg0.m_by_reference = false;
        sc_args.push_back(al, arg0);
        ASR::expr_t *sc = ASRUtils::EXPR(ASR::make_StructConstant_t(
            al, loc, struct_sym, sc_args.p, sc_args.size(), struct_type));

        auto dims = make_1d_dims(al, loc, int4, 1);
        ASR::ttype_t *arr_type = ASRUtils::TYPE(ASR::make_Array_t(
            al, loc, struct_type, dims.p, dims.size(),
            ASR::array_physical_typeType::FixedSizeArray,
            ASR::memory_spaceType::Global));
        ASR::expr_t **elems = al.allocate<ASR::expr_t*>(1);
        elems[0] = sc;
        ASR::expr_t *arr_const = ASRUtils::EXPR(ASR::make_ArrayConstant_t(
            al, loc, static_cast<int64_t>(sizeof(ASR::expr_t*)), elems,
            arr_type, ASR::arraystorageType::ColMajor));

        // The ONLY reference from prog to loaded_m is inside arr_const->m_data.
        ASR::expr_t *one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1, int4));
        ASR::expr_t *arr_size = ASRUtils::EXPR(ASR::make_ArraySize_t(
            al, loc, arr_const, nullptr, int4, one));
        auto *arr_var = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(
            al, loc, prog_symtab, s2c(al, "n"), nullptr, 0,
            ASR::intentType::Local, arr_size, one,
            ASR::storage_typeType::Parameter, int4, nullptr,
            ASR::abiType::Source, ASR::accessType::Public,
            ASR::presenceType::Required, false, false, false, nullptr,
            false, false, false, ASR::pass_attrType::NotMethod, nullptr,
            nullptr, 0));
        prog_symtab->add_symbol("n", arr_var);

        auto *prog_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Program_t(
            al, loc, prog_symtab, s2c(al, "p"), nullptr, 0, nullptr, 0, nullptr));
        tu_symtab->add_symbol("p", prog_sym);
        auto *tu = ASR::down_cast2<ASR::TranslationUnit_t>(ASR::make_TranslationUnit_t(
            al, loc, tu_symtab, nullptr, 0, nullptr));

        LocationManager lm = make_minimal_lm();
        std::string payload = LCompilers::save_asr_object_payload(*tu, lm, 1);

        Allocator al_dst(64 * 1024);
        SymbolTable dst_symtab(nullptr);
        LocationManager dst_lm;
        auto res = LCompilers::load_asr_object_payload(al_dst, payload, dst_symtab, dst_lm);
        REQUIRE(res.ok);
        ASR::symbol_t *loaded_mod = res.result->m_symtab->get_symbol("loaded_m");
        REQUIRE(loaded_mod != nullptr);
        auto *loaded_m = ASR::down_cast<ASR::Module_t>(loaded_mod);
        ASR::symbol_t *loaded_s = loaded_m->m_symtab->get_symbol("s");
        REQUIRE(loaded_s != nullptr);
        auto *loaded_p = ASR::down_cast<ASR::Program_t>(res.result->m_symtab->get_symbol("p"));
        REQUIRE(loaded_p != nullptr);
        auto *loaded_n = ASR::down_cast<ASR::Variable_t>(loaded_p->m_symtab->get_symbol("n"));
        REQUIRE(loaded_n != nullptr);
        auto *loaded_sz = ASR::down_cast<ASR::ArraySize_t>(loaded_n->m_symbolic_value);
        auto *loaded_ac = ASR::down_cast<ASR::ArrayConstant_t>(loaded_sz->m_v);
        auto *loaded_sc = ASR::down_cast<ASR::StructConstant_t>(
            static_cast<ASR::expr_t**>(loaded_ac->m_data)[0]);
        CHECK(loaded_sc->m_dt_sym == loaded_s);
    }

    SUBCASE("LoadedModDirectRefCollector retains loaded module via CPtr ArrayConstant") {
        Allocator al(64 * 1024);
        Location loc{};
        SymbolTable::reset_global_counter();
        auto *tu_symtab = al.make_new<SymbolTable>(nullptr);
        auto *mod_symtab = al.make_new<SymbolTable>(tu_symtab);
        auto *prog_symtab = al.make_new<SymbolTable>(tu_symtab);

        ASR::ttype_t *int4 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        ASR::ttype_t *cptr_t = ASRUtils::TYPE(ASR::make_CPtr_t(
            al, loc, ASR::cptr_kindType::CPointer));
        auto *p_var = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(
            al, loc, mod_symtab, s2c(al, "null_handle"), nullptr, 0,
            ASR::intentType::Local, nullptr, nullptr,
            ASR::storage_typeType::Default, cptr_t, nullptr,
            ASR::abiType::Source, ASR::accessType::Public,
            ASR::presenceType::Required, false, false, false, nullptr,
            false, false, false, ASR::pass_attrType::NotMethod, nullptr,
            nullptr, 0));
        mod_symtab->add_symbol("null_handle", p_var);

        auto *mod_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Module_t(
            al, loc, mod_symtab, s2c(al, "loaded_cptr_m"), nullptr, nullptr, 0,
            /*a_loaded_from_mod=*/true, /*a_intrinsic=*/false, false, false, nullptr));
        tu_symtab->add_symbol("loaded_cptr_m", mod_sym);

        auto dims = make_1d_dims(al, loc, int4, 1);
        ASR::ttype_t *arr_type = ASRUtils::TYPE(ASR::make_Array_t(
            al, loc, cptr_t, dims.p, dims.size(),
            ASR::array_physical_typeType::FixedSizeArray,
            ASR::memory_spaceType::Global));
        ASR::expr_t **elems = al.allocate<ASR::expr_t*>(1);
        elems[0] = ASRUtils::EXPR(ASR::make_Var_t(al, loc, p_var));
        ASR::expr_t *arr_const = ASRUtils::EXPR(ASR::make_ArrayConstant_t(
            al, loc, static_cast<int64_t>(sizeof(ASR::expr_t*)), elems,
            arr_type, ASR::arraystorageType::ColMajor));

        auto *arr_var = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(
            al, loc, prog_symtab, s2c(al, "ptrs"), nullptr, 0,
            ASR::intentType::Local, nullptr, arr_const,
            ASR::storage_typeType::Parameter, arr_type, nullptr,
            ASR::abiType::Source, ASR::accessType::Public,
            ASR::presenceType::Required, false, false, false, nullptr,
            false, false, false, ASR::pass_attrType::NotMethod, nullptr,
            nullptr, 0));
        prog_symtab->add_symbol("ptrs", arr_var);

        auto *prog_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Program_t(
            al, loc, prog_symtab, s2c(al, "p_cptr"), nullptr, 0, nullptr, 0, nullptr));
        tu_symtab->add_symbol("p_cptr", prog_sym);
        auto *tu = ASR::down_cast2<ASR::TranslationUnit_t>(ASR::make_TranslationUnit_t(
            al, loc, tu_symtab, nullptr, 0, nullptr));

        LocationManager lm = make_minimal_lm();
        std::string payload = LCompilers::save_asr_object_payload(*tu, lm, 1);

        Allocator al_dst(64 * 1024);
        SymbolTable dst_symtab(nullptr);
        LocationManager dst_lm;
        auto res = LCompilers::load_asr_object_payload(al_dst, payload, dst_symtab, dst_lm);
        REQUIRE(res.ok);
        ASR::symbol_t *loaded_mod = res.result->m_symtab->get_symbol("loaded_cptr_m");
        REQUIRE(loaded_mod != nullptr);
        auto *loaded_m = ASR::down_cast<ASR::Module_t>(loaded_mod);
        ASR::symbol_t *loaded_handle = loaded_m->m_symtab->get_symbol("null_handle");
        REQUIRE(loaded_handle != nullptr);
        auto *loaded_p = ASR::down_cast<ASR::Program_t>(res.result->m_symtab->get_symbol("p_cptr"));
        REQUIRE(loaded_p != nullptr);
        auto *loaded_arr = ASR::down_cast<ASR::Variable_t>(loaded_p->m_symtab->get_symbol("ptrs"));
        auto *loaded_ac = ASR::down_cast<ASR::ArrayConstant_t>(loaded_arr->m_value);
        auto *loaded_var = ASR::down_cast<ASR::Var_t>(
            static_cast<ASR::expr_t**>(loaded_ac->m_data)[0]);
        CHECK(loaded_var->m_v == loaded_handle);
    }

    SUBCASE("InterfaceRefCollector retains private symbols referenced only inside ArrayConstant") {
        Allocator al(64 * 1024);
        Location loc{};
        SymbolTable::reset_global_counter();
        auto *tu_symtab = al.make_new<SymbolTable>(nullptr);
        auto *mod_symtab = al.make_new<SymbolTable>(tu_symtab);
        auto *struct_symtab = al.make_new<SymbolTable>(mod_symtab);

        ASR::ttype_t *int4 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        ASR::ttype_t *cptr_t = ASRUtils::TYPE(ASR::make_CPtr_t(
            al, loc, ASR::cptr_kindType::CPointer));

        auto *x_member = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(
            al, loc, struct_symtab, s2c(al, "x"), nullptr, 0,
            ASR::intentType::Local, nullptr, nullptr,
            ASR::storage_typeType::Default, int4, nullptr,
            ASR::abiType::Source, ASR::accessType::Public,
            ASR::presenceType::Required, false, false, false, nullptr,
            false, false, false, ASR::pass_attrType::NotMethod, nullptr,
            nullptr, 0));
        struct_symtab->add_symbol("x", x_member);

        Vec<ASR::ttype_t*> member_types;
        member_types.reserve(al, 1);
        member_types.push_back(al, int4);
        ASR::ttype_t *struct_type = ASRUtils::TYPE(ASR::make_StructType_t(
            al, loc, member_types.p, member_types.size(), nullptr, 0, true, false));
        Vec<char*> member_names;
        member_names.reserve(al, 1);
        member_names.push_back(al, s2c(al, "x"));

        // Private struct and private CPtr variable referenced ONLY inside public ArrayConstants.
        auto *secret_struct = ASR::down_cast<ASR::symbol_t>(ASR::make_Struct_t(
            al, loc, struct_symtab, s2c(al, "secret_s"), struct_type, nullptr, 0,
            member_names.p, member_names.size(), nullptr, 0,
            ASR::abiType::Source, ASR::accessType::Private,
            false, false, false, nullptr, 0, nullptr, nullptr, nullptr, 0));
        mod_symtab->add_symbol("secret_s", secret_struct);

        auto *secret_ptr = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(
            al, loc, mod_symtab, s2c(al, "secret_ptr"), nullptr, 0,
            ASR::intentType::Local, nullptr, nullptr,
            ASR::storage_typeType::Default, cptr_t, nullptr,
            ASR::abiType::Source, ASR::accessType::Private,
            ASR::presenceType::Required, false, false, false, nullptr,
            false, false, false, ASR::pass_attrType::NotMethod, nullptr,
            nullptr, 0));
        mod_symtab->add_symbol("secret_ptr", secret_ptr);

        Vec<ASR::call_arg_t> sc_args;
        sc_args.reserve(al, 1);
        ASR::call_arg_t arg0;
        arg0.loc = loc;
        arg0.m_value = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 7, int4));
        arg0.m_by_reference = false;
        sc_args.push_back(al, arg0);
        ASR::expr_t *sc = ASRUtils::EXPR(ASR::make_StructConstant_t(
            al, loc, secret_struct, sc_args.p, sc_args.size(), struct_type));

        auto dims1 = make_1d_dims(al, loc, int4, 1);
        ASR::ttype_t *s_arr_type = ASRUtils::TYPE(ASR::make_Array_t(
            al, loc, struct_type, dims1.p, dims1.size(),
            ASR::array_physical_typeType::FixedSizeArray,
            ASR::memory_spaceType::Global));
        ASR::expr_t **s_elems = al.allocate<ASR::expr_t*>(1);
        s_elems[0] = sc;
        ASR::expr_t *s_arr_const = ASRUtils::EXPR(ASR::make_ArrayConstant_t(
            al, loc, static_cast<int64_t>(sizeof(ASR::expr_t*)), s_elems,
            s_arr_type, ASR::arraystorageType::ColMajor));

        ASR::expr_t *one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1, int4));
        ASR::expr_t *s_arr_size = ASRUtils::EXPR(ASR::make_ArraySize_t(
            al, loc, s_arr_const, nullptr, int4, one));
        auto *pub_structs = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(
            al, loc, mod_symtab, s2c(al, "pub_structs_n"), nullptr, 0,
            ASR::intentType::Local, s_arr_size, one,
            ASR::storage_typeType::Parameter, int4, nullptr,
            ASR::abiType::Source, ASR::accessType::Public,
            ASR::presenceType::Required, false, false, false, nullptr,
            false, false, false, ASR::pass_attrType::NotMethod, nullptr,
            nullptr, 0));
        mod_symtab->add_symbol("pub_structs_n", pub_structs);

        auto dims2 = make_1d_dims(al, loc, int4, 1);
        ASR::ttype_t *p_arr_type = ASRUtils::TYPE(ASR::make_Array_t(
            al, loc, cptr_t, dims2.p, dims2.size(),
            ASR::array_physical_typeType::FixedSizeArray,
            ASR::memory_spaceType::Global));
        ASR::expr_t **p_elems = al.allocate<ASR::expr_t*>(1);
        p_elems[0] = ASRUtils::EXPR(ASR::make_Var_t(al, loc, secret_ptr));
        ASR::expr_t *p_arr_const = ASRUtils::EXPR(ASR::make_ArrayConstant_t(
            al, loc, static_cast<int64_t>(sizeof(ASR::expr_t*)), p_elems,
            p_arr_type, ASR::arraystorageType::ColMajor));

        auto *pub_ptrs = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(
            al, loc, mod_symtab, s2c(al, "pub_ptrs"), nullptr, 0,
            ASR::intentType::Local, nullptr, p_arr_const,
            ASR::storage_typeType::Parameter, p_arr_type, nullptr,
            ASR::abiType::Source, ASR::accessType::Public,
            ASR::presenceType::Required, false, false, false, nullptr,
            false, false, false, ASR::pass_attrType::NotMethod, nullptr,
            nullptr, 0));
        mod_symtab->add_symbol("pub_ptrs", pub_ptrs);

        auto *mod_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Module_t(
            al, loc, mod_symtab, s2c(al, "iface_arr_m"), nullptr, nullptr, 0,
            /*a_loaded_from_mod=*/false, /*a_intrinsic=*/false, false, false, nullptr));
        tu_symtab->add_symbol("iface_arr_m", mod_sym);
        auto *tu = ASR::down_cast2<ASR::TranslationUnit_t>(ASR::make_TranslationUnit_t(
            al, loc, tu_symtab, nullptr, 0, nullptr));

        LocationManager lm = make_minimal_lm();
        std::string modfile = LCompilers::save_modfile(*tu, lm, /*omit_function_bodies=*/true);

        Allocator al_dst(64 * 1024);
        SymbolTable dst_symtab(nullptr);
        LocationManager dst_lm;
        auto res = LCompilers::load_modfile(al_dst, modfile, true, dst_symtab, dst_lm);
        REQUIRE(res.ok);
        auto *loaded_m = ASR::down_cast<ASR::Module_t>(
            res.result->m_symtab->get_symbol("iface_arr_m"));
        REQUIRE(loaded_m != nullptr);
        CHECK(loaded_m->m_symtab->get_symbol("secret_s") != nullptr);
        CHECK(loaded_m->m_symtab->get_symbol("secret_ptr") != nullptr);
    }
}

TEST_CASE("Monolithic ASR object units of a merged section") {
    using namespace LCompilers;

    // The payload of an object file with one program
    auto make_payload = [](const char *name) {
        Allocator al(64 * 1024);
        Location loc{};
        SymbolTable::reset_global_counter();
        auto *tu_symtab = al.make_new<SymbolTable>(nullptr);
        auto *prog_symtab = al.make_new<SymbolTable>(tu_symtab);
        tu_symtab->add_symbol(name, ASR::down_cast<ASR::symbol_t>(
            ASR::make_Program_t(al, loc, prog_symtab, s2c(al, name),
                nullptr, 0, nullptr, 0, nullptr)));
        auto *tu = ASR::down_cast2<ASR::TranslationUnit_t>(ASR::make_TranslationUnit_t(
            al, loc, tu_symtab, nullptr, 0, nullptr));
        LocationManager lm;
        LocationManager::FileLocations fl;
        fl.in_filename = std::string(name) + ".f90";
        lm.files.push_back(fl);
        lm.file_ends.push_back(16);
        return save_asr_object_payload(*tu, lm, 1);
    };
    const std::string first = make_payload("p_first");
    const std::string second = make_payload("p_second");

    auto check_units = [&](const std::string &section) {
        auto res = read_asr_object_units(section);
        REQUIRE(res.ok);
        REQUIRE(res.result.size() == 2);
        CHECK(res.result[0].payload == first);
        CHECK(res.result[1].payload == second);
        REQUIRE(res.result[0].manifest.defined_programs.size() == 1);
        CHECK(res.result[0].manifest.defined_programs[0] == "p_first");
        REQUIRE(res.result[1].manifest.defined_programs.size() == 1);
        CHECK(res.result[1].manifest.defined_programs[0] == "p_second");
    };

    SUBCASE("payloads that follow each other") {
        check_units(first + second);
    }

    SUBCASE("payloads that a linker aligned with zero bytes") {
        check_units(first + std::string(3, '\0') + second + std::string(2, '\0'));
        check_units(std::string(1, '\0') + first + second);
        auto res = read_asr_object_units(first + std::string(3, '\0'));
        REQUIRE(res.ok);
        REQUIRE(res.result.size() == 1);
        CHECK(res.result[0].payload == first);
    }

    SUBCASE("a damaged section is an error") {
        CHECK(!read_asr_object_units(first + second.substr(0, second.size() - 1)).ok);
        CHECK(!read_asr_object_units(first + "x").ok);
        CHECK(!read_asr_object_units(std::string(4, '\0')).ok);
        CHECK(!read_asr_object_units("").ok);
    }
}

TEST_CASE("Monolithic ASR object header neutrality and verify unresolved external arg") {
    using namespace LCompilers;

    SUBCASE("save_asr_object_payload uses neutral LCompilers header") {
        Allocator al(64 * 1024);
        Location loc{};
        SymbolTable::reset_global_counter();
        auto *tu_symtab = al.make_new<SymbolTable>(nullptr);
        auto *prog_symtab = al.make_new<SymbolTable>(tu_symtab);
        auto *prog_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Program_t(
            al, loc, prog_symtab, s2c(al, "p_neutral"), nullptr, 0, nullptr, 0, nullptr));
        tu_symtab->add_symbol("p_neutral", prog_sym);
        auto *tu = ASR::down_cast2<ASR::TranslationUnit_t>(ASR::make_TranslationUnit_t(
            al, loc, tu_symtab, nullptr, 0, nullptr));

        LocationManager lm;
        LocationManager::FileLocations fl;
        fl.in_filename = "neutral.f90";
        lm.files.push_back(fl);
        lm.file_ends.push_back(16);

        std::string payload = LCompilers::save_asr_object_payload(*tu, lm, 1);
        CHECK(payload.find("LCompilers Monolithic ASR Object") != std::string::npos);
        CHECK(payload.find("LFortran Monolithic ASR Object") == std::string::npos);

        auto manifest_res = LCompilers::read_asr_object_manifest(payload);
        REQUIRE(manifest_res.ok);
        REQUIRE(manifest_res.result.defined_programs.size() == 1);
        CHECK(manifest_res.result.defined_programs[0] == "p_neutral");
    }

    SUBCASE("asr_verify handles unresolved ExternalSymbol dummy arg per check_external") {
        Allocator al(64 * 1024);
        Location loc{};
        SymbolTable::reset_global_counter();
        auto *tu_symtab = al.make_new<SymbolTable>(nullptr);
        auto *fn_symtab = al.make_new<SymbolTable>(tu_symtab);

        ASR::ttype_t *int4 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        auto *ext_arg = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
            al, loc, fn_symtab, s2c(al, "x"), /*a_external=*/nullptr,
            s2c(al, "some_mod"), nullptr, 0, s2c(al, "x"), ASR::accessType::Public));
        fn_symtab->add_symbol("x", ext_arg);

        Vec<ASR::expr_t*> args;
        args.reserve(al, 1);
        args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, ext_arg)));

        Vec<ASR::ttype_t*> arg_types;
        arg_types.reserve(al, 1);
        arg_types.push_back(al, int4);

        ASR::ttype_t *fn_type = ASRUtils::TYPE(ASR::make_FunctionType_t(
            al, loc, arg_types.p, arg_types.size(), nullptr,
            ASR::abiType::BindC, ASR::deftypeType::Implementation,
            s2c(al, "c_ext_arg"), false, false, false, false, false,
            nullptr, 0, false, ASR::exec_spaceType::Host));

        auto *fn_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Function_t(
            al, loc, fn_symtab, s2c(al, "f_ext_arg"), fn_type,
            nullptr, 0, args.p, args.size(), nullptr, 0, nullptr,
            ASR::accessType::Public, false, false, nullptr,
            nullptr, nullptr, nullptr));
        tu_symtab->add_symbol("f_ext_arg", fn_sym);

        auto *tu = ASR::down_cast2<ASR::TranslationUnit_t>(ASR::make_TranslationUnit_t(
            al, loc, tu_symtab, nullptr, 0, nullptr));

        diag::Diagnostics diag_false;
        CHECK(LCompilers::asr_verify(*tu, /*check_external=*/false, diag_false));

        diag::Diagnostics diag_true;
        CHECK_FALSE(LCompilers::asr_verify(*tu, /*check_external=*/true, diag_true));
    }
}

TEST_CASE("InterfaceRefCollector retains private same-module symbols referenced via ExternalSymbol") {
    using namespace LCompilers;

    Allocator al(64 * 1024);
    Location loc{};
    SymbolTable::reset_global_counter();
    auto *tu_symtab = al.make_new<SymbolTable>(nullptr);
    auto *mod_symtab = al.make_new<SymbolTable>(tu_symtab);

    // Private abstract interface `f` in `priv_iface_mod`
    auto *iface_symtab = al.make_new<SymbolTable>(mod_symtab);
    ASR::ttype_t *real4 = ASRUtils::TYPE(ASR::make_Real_t(al, loc, 4));
    ASR::ttype_t *complex4 = ASRUtils::TYPE(ASR::make_Complex_t(al, loc, 4));
    auto *arg_x = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(
        al, loc, iface_symtab, s2c(al, "x"), nullptr, 0,
        ASR::intentType::In, nullptr, nullptr, ASR::storage_typeType::Default,
        real4, nullptr, ASR::abiType::Source, ASR::accessType::Private,
        ASR::presenceType::Required, false, false, false, nullptr,
        false, false, false, ASR::pass_attrType::NotMethod, nullptr,
        nullptr, 0));
    auto *arg_r = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(
        al, loc, iface_symtab, s2c(al, "r"), nullptr, 0,
        ASR::intentType::Out, nullptr, nullptr, ASR::storage_typeType::Default,
        complex4, nullptr, ASR::abiType::Source, ASR::accessType::Private,
        ASR::presenceType::Required, false, false, false, nullptr,
        false, false, false, ASR::pass_attrType::NotMethod, nullptr,
        nullptr, 0));
    iface_symtab->add_symbol("x", arg_x);
    iface_symtab->add_symbol("r", arg_r);

    Vec<ASR::expr_t*> iface_args;
    iface_args.reserve(al, 2);
    iface_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, arg_x)));
    iface_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, arg_r)));

    Vec<ASR::ttype_t*> iface_arg_types;
    iface_arg_types.reserve(al, 2);
    iface_arg_types.push_back(al, real4);
    iface_arg_types.push_back(al, complex4);

    ASR::ttype_t *iface_ft = ASRUtils::TYPE(ASR::make_FunctionType_t(
        al, loc, iface_arg_types.p, iface_arg_types.size(), nullptr,
        ASR::abiType::Source, ASR::deftypeType::Interface,
        nullptr, false, false, false, false, false,
        nullptr, 0, false, ASR::exec_spaceType::Host));
    auto *iface_fn = ASR::down_cast<ASR::symbol_t>(ASR::make_Function_t(
        al, loc, iface_symtab, s2c(al, "f"), iface_ft,
        nullptr, 0, iface_args.p, iface_args.size(), nullptr, 0, nullptr,
        ASR::accessType::Private, false, false, nullptr,
        nullptr, nullptr, nullptr));
    mod_symtab->add_symbol("f", iface_fn);

    // Unreferenced private variable that should still be pruned
    auto *unused_priv = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(
        al, loc, mod_symtab, s2c(al, "unused_priv"), nullptr, 0,
        ASR::intentType::Local, nullptr, nullptr, ASR::storage_typeType::Default,
        real4, nullptr, ASR::abiType::Source, ASR::accessType::Private,
        ASR::presenceType::Required, false, false, false, nullptr,
        false, false, false, ASR::pass_attrType::NotMethod, nullptr,
        nullptr, 0));
    mod_symtab->add_symbol("unused_priv", unused_priv);

    // Public struct `my_type` with component `f` referencing `f` via same-module ExternalSymbol `1_f`
    auto *struct_symtab = al.make_new<SymbolTable>(mod_symtab);
    auto *ext_iface = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
        al, loc, struct_symtab, s2c(al, "1_f"), iface_fn,
        s2c(al, "priv_iface_mod"), nullptr, 0, s2c(al, "f"),
        ASR::accessType::Public));
    struct_symtab->add_symbol("1_f", ext_iface);

    ASR::ttype_t *ptr_iface_ft = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, iface_ft));
    auto *comp_f = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(
        al, loc, struct_symtab, s2c(al, "f"), nullptr, 0,
        ASR::intentType::Local, nullptr, nullptr, ASR::storage_typeType::Default,
        ptr_iface_ft, ext_iface, ASR::abiType::Source, ASR::accessType::Public,
        ASR::presenceType::Required, false, false, false, nullptr,
        false, false, false, ASR::pass_attrType::NoPass, nullptr,
        nullptr, 0));
    struct_symtab->add_symbol("f", comp_f);

    Vec<ASR::ttype_t*> member_types;
    member_types.reserve(al, 1);
    member_types.push_back(al, ptr_iface_ft);
    ASR::ttype_t *struct_type = ASRUtils::TYPE(ASR::make_StructType_t(
        al, loc, member_types.p, member_types.size(), nullptr, 0, true, false));
    Vec<char*> members;
    members.reserve(al, 1);
    members.push_back(al, s2c(al, "f"));
    auto *struct_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Struct_t(
        al, loc, struct_symtab, s2c(al, "my_type"), struct_type,
        nullptr, 0, members.p, members.size(), nullptr, 0,
        ASR::abiType::Source, ASR::accessType::Public,
        false, false, false, nullptr, 0, nullptr, nullptr, nullptr, 0, nullptr));
    mod_symtab->add_symbol("my_type", struct_sym);

    auto *mod_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Module_t(
        al, loc, mod_symtab, s2c(al, "priv_iface_mod"), nullptr, nullptr, 0,
        false, false, false, false, nullptr));
    tu_symtab->add_symbol("priv_iface_mod", mod_sym);
    auto *tu = ASR::down_cast2<ASR::TranslationUnit_t>(ASR::make_TranslationUnit_t(
        al, loc, tu_symtab, nullptr, 0, nullptr));

    LocationManager lm;
    lm.file_ends.push_back(0);
    LocationManager::FileLocations file;
    file.out_start.push_back(0);
    file.in_start.push_back(0);
    file.in_newlines.push_back(0);
    file.in_filename = "priv_iface_mod.f90";
    file.current_line = 1;
    file.preprocessor = false;
    file.out_start0.push_back(0);
    file.in_start0.push_back(0);
    file.in_size0.push_back(0);
    file.interval_type0.push_back(0);
    file.in_newlines0.push_back(0);
    lm.files.push_back(file);

    std::string modfile = LCompilers::save_modfile(*tu, lm, /*omit_function_bodies=*/true);

    Allocator al_dst(64 * 1024);
    SymbolTable dst_symtab(nullptr);
    LocationManager dst_lm;
    auto res = LCompilers::load_modfile(al_dst, modfile, true, dst_symtab, dst_lm);
    REQUIRE(res.ok);
    LCompilers::fix_external_symbols(*res.result, dst_symtab);

    auto *loaded_m = ASR::down_cast<ASR::Module_t>(
        res.result->m_symtab->get_symbol("priv_iface_mod"));
    REQUIRE(loaded_m != nullptr);
    ASR::symbol_t *loaded_f = loaded_m->m_symtab->get_symbol("f");
    REQUIRE(loaded_f != nullptr);
    CHECK(loaded_m->m_symtab->get_symbol("unused_priv") == nullptr);

    auto *loaded_struct = ASR::down_cast<ASR::Struct_t>(
        loaded_m->m_symtab->get_symbol("my_type"));
    REQUIRE(loaded_struct != nullptr);
    auto *loaded_ext = ASR::down_cast<ASR::ExternalSymbol_t>(
        loaded_struct->m_symtab->get_symbol("1_f"));
    REQUIRE(loaded_ext != nullptr);
    CHECK(loaded_ext->m_external == loaded_f);
}
