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
            // Variable_t parameter stores both m_symbolic_value and m_value.
            REQUIRE(count == 2);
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
        // Variable_t parameter stores both m_symbolic_value and m_value.
        REQUIRE(count == 2);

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
