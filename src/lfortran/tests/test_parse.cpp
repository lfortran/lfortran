#include <tests/doctest.h>

#include <iostream>
#include <sstream>
#include <chrono>
#include <string>
#include <utility>
#include <vector>

#include <lfortran/parser/parser.h>
#include <lfortran/parser/parser.tab.hh>
#include <fstream>
#include <lfortran/parser/preprocessor.h>
#include <libasr/bigint.h>

using LCompilers::LFortran::parse;
using LCompilers::TRY;
using LCompilers::Result;
using LCompilers::LFortran::lex_int;
using LCompilers::LFortran::AST::ast_t;
using LCompilers::LFortran::AST::expr_t;
using LCompilers::LFortran::AST::Name_t;
using LCompilers::LFortran::AST::BaseWalkVisitor;

using LCompilers::BigInt::is_int_ptr;
using LCompilers::BigInt::ptr_to_int;
using LCompilers::BigInt::int_to_ptr;
using LCompilers::BigInt::string_to_largeint;
using LCompilers::BigInt::largeint_to_string;
using LCompilers::BigInt::MAX_SMALL_INT;
using LCompilers::BigInt::MIN_SMALL_INT;

// Print any vector like iterable to a string
template <class T>
inline std::ostream &print_vec(std::ostream &out, T &d)
{
    out << "[";
    for (auto p = d.begin(); p != d.end(); p++) {
        if (p != d.begin())
            out << ", ";
        out << *p;
    }
    out << "]";
    return out;
}


namespace doctest {
    // Convert std::vector<T> to string for doctest
    template<typename T> struct StringMaker<std::vector<T>> {
        static String convert(const std::vector<T> &value) {
            std::ostringstream oss;
            print_vec(oss, value);
            return oss.str().c_str();
        }
    };
}


class CountVisitor : public BaseWalkVisitor<CountVisitor>
{
    int c_;
public:
    CountVisitor() : c_{0} {}
    void visit_Name(const Name_t & /* x */) { c_ += 1; }
    int get_count() {
        return c_;
    }
};

int count(const ast_t &b) {
    CountVisitor v;
    v.visit_ast(b);
    return v.get_count();
}

class TokenizerError0 {
};

std::vector<int> tokens(Allocator &al, const std::string &input) {
    LCompilers::diag::Diagnostics diagnostics;
    auto res = LCompilers::LFortran::tokens(al, input, diagnostics, nullptr, nullptr, false);
    if (res.ok) {
        return res.result;
    } else {
        throw TokenizerError0();
    }
}

TEST_CASE("Test longer parser (N = 500)") {
    int N;
    N = 500;
    std::string text;
    std::string t0 = "(a*z+3+2*x + 3*y - x/(z**2-4) - x**(y**z))";
    text.reserve(22542);
    text = t0;
    //std::cout << "Construct" << std::endl;
    for (int i = 0; i < N; i++) {
        text.append(" * " + t0);
    }
    Allocator al(1024*1024);
    //std::cout << "Parse" << std::endl;
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions co;
    co.interactive = true;
    //auto t1 = std::chrono::high_resolution_clock::now();
    auto result = TRY(parse(al, text, diagnostics, co))->m_items[0];
    //auto t2 = std::chrono::high_resolution_clock::now();
    //std::cout << std::chrono::duration_cast<std::chrono::milliseconds>(t2 - t1)
    //                .count() << "ms" << std::endl;
    int c = count(*result);
    /*
    std::cout << "Count: " << c << std::endl;
    std::cout << "String size (bytes):      " << text.size() << std::endl;
    std::cout << "Allocator usage (bytes): " << al.size_current() << std::endl;
    */
    CHECK(c == 4509);
}

TEST_CASE("Test lex_int") {
    unsigned char *s;
    uint64_t u;
    LCompilers::Str suffix;

    // Test ints
    s = (unsigned char*)"15";
    CHECK(strlen((char*)s) == 2);
    REQUIRE(lex_int(s, s+strlen((char*)s), u, suffix));
    CHECK(u == 15);
    CHECK(suffix.str() == "");

    s = (unsigned char*)"1";
    REQUIRE(lex_int(s, s+strlen((char*)s), u, suffix));
    CHECK(u == 1);
    CHECK(suffix.str() == "");

    s = (unsigned char*)"9223372036854775807"; // 2^63-1
    REQUIRE(lex_int(s, s+strlen((char*)s), u, suffix));
    CHECK(u == 9223372036854775807LL);
    CHECK(suffix.str() == "");

    s = (unsigned char*)"9223372036854775808"; // 2^63
    REQUIRE(lex_int(s, s+strlen((char*)s), u, suffix));
    CHECK(u == 9223372036854775808ULL);
    CHECK(suffix.str() == "");

    s = (unsigned char*)"18446744073709551615"; // 2^64-1
    REQUIRE(lex_int(s, s+strlen((char*)s), u, suffix));
    CHECK(u == 18446744073709551615ULL);
    CHECK(suffix.str() == "");

    s = (unsigned char*)"18446744073709551616"; // 2^64
    REQUIRE(!lex_int(s, s+strlen((char*)s), u, suffix));

    // Suffixes
    s = (unsigned char*)"15_int64";
    REQUIRE(lex_int(s, s+strlen((char*)s), u, suffix));
    CHECK(u == 15);
    CHECK(suffix.str() == "int64");

    s = (unsigned char*)"1234_int64_15_3";
    REQUIRE(lex_int(s, s+strlen((char*)s), u, suffix));
    CHECK(u == 1234);
    CHECK(suffix.str() == "int64_15_3");
}

TEST_CASE("Test Big Int") {
    int64_t i;
    void *p, *p2;

    /* Integer tests */
    i = 0;
    CHECK(!is_int_ptr(i));

    i = 5;
    CHECK(!is_int_ptr(i));

    i = -5;
    CHECK(!is_int_ptr(i));

    // Largest integer that is allowed is 2^62-1
    i = 4611686018427387903LL;
    CHECK(i == MAX_SMALL_INT);
    CHECK(!is_int_ptr(i)); // this is an integer
    i = 4611686018427387904LL;
    CHECK(is_int_ptr(i)); // this is a pointer

    // Smallest integer that is allowed is -2^63
    i = std::numeric_limits<int64_t>::min();
    CHECK(i == MIN_SMALL_INT);
    CHECK(!is_int_ptr(i)); // this is an integer
    i = std::numeric_limits<int64_t>::max(); // Above MAX_SMALL_INT
    CHECK(is_int_ptr(i)); // this is a pointer

    /* Pointer tests */
    // Smallest pointer value is 0 (nullptr)
    p = nullptr;
    i = ptr_to_int(p);
    CHECK(is_int_ptr(i));
    p2 = int_to_ptr(i);
    CHECK(p == p2);

    // Second smallest pointer value aligned to 4 is 4
    p = (void*)4;
    i = ptr_to_int(p);
    CHECK(is_int_ptr(i));
    p2 = int_to_ptr(i);
    CHECK(p == p2);

    // Maximum pointer value aligned to 4 is (2^64-1)-3
    p = (void*)18446744073709551612ULL;
    i = ptr_to_int(p);
    CHECK(is_int_ptr(i));
    p2 = int_to_ptr(i);
    CHECK(p == p2);

    /* Big int tests */
    Allocator al(1024);
    LCompilers::Str s;
    char *cs;

    s.from_str(al, "123");
    i = string_to_largeint(al, s);
    CHECK(is_int_ptr(i));
    cs = largeint_to_string(i);
    CHECK(std::string(cs) == "123");

    s.from_str(al, "123567890123456789012345678901234567890");
    i = string_to_largeint(al, s);
    CHECK(is_int_ptr(i));
    cs = largeint_to_string(i);
    CHECK(std::string(cs) == "123567890123456789012345678901234567890");
}

TEST_CASE("Test LCompilers::Vec") {
    Allocator al(1024);
    LCompilers::Vec<int> v;

    v.reserve(al, 2);
    CHECK(v.size() == 0);
    CHECK(v.capacity() == 2);

    v.push_back(al, 1);
    CHECK(v.size() == 1);
    CHECK(v.capacity() == 2);
    CHECK(v.p[0] == 1);
    CHECK(v[0] == 1);

    v.push_back(al, 2);
    CHECK(v.size() == 2);
    CHECK(v.capacity() == 2);
    CHECK(v.p[0] == 1);
    CHECK(v.p[1] == 2);
    CHECK(v[0] == 1);
    CHECK(v[1] == 2);

    v.push_back(al, 3);
    CHECK(v.size() == 3);
    CHECK(v.capacity() == 4);
    CHECK(v.p[0] == 1);
    CHECK(v.p[1] == 2);
    CHECK(v.p[2] == 3);
    CHECK(v[0] == 1);
    CHECK(v[1] == 2);
    CHECK(v[2] == 3);

    v.push_back(al, 4);
    CHECK(v.size() == 4);
    CHECK(v.capacity() == 4);
    CHECK(v.p[0] == 1);
    CHECK(v.p[1] == 2);
    CHECK(v.p[2] == 3);
    CHECK(v.p[3] == 4);
    CHECK(v[0] == 1);
    CHECK(v[1] == 2);
    CHECK(v[2] == 3);
    CHECK(v[3] == 4);

    v.push_back(al, 5);
    CHECK(v.size() == 5);
    CHECK(v.capacity() == 8);
    CHECK(v.p[0] == 1);
    CHECK(v.p[1] == 2);
    CHECK(v.p[2] == 3);
    CHECK(v.p[3] == 4);
    CHECK(v.p[4] == 5);
    CHECK(v[0] == 1);
    CHECK(v[1] == 2);
    CHECK(v[2] == 3);
    CHECK(v[3] == 4);
    CHECK(v[4] == 5);


    std::vector<int> sv = v.as_vector();
    CHECK(sv.size() == 5);
    CHECK(&(sv[0]) != &(v.p[0]));
    CHECK(sv[0] == 1);
    CHECK(sv[1] == 2);
    CHECK(sv[2] == 3);
    CHECK(sv[3] == 4);
    CHECK(sv[4] == 5);
}

TEST_CASE("LFortran::Vec iterators") {
    Allocator al(1024);
    LCompilers::Vec<int> v;

    v.reserve(al, 2);
    v.push_back(al, 1);
    v.push_back(al, 2);
    v.push_back(al, 3);
    v.push_back(al, 4);

    // Check reference (auto)
    int i = 0;
    for (auto &a : v) {
        i += a;
    }
    CHECK(i == 10);

    // Check reference (must be const)
    i = 0;
    for (const int &a : v) {
        i += a;
    }
    CHECK(i == 10);

    // Check direct type (auto)
    i = 0;
    for (auto a : v) {
        i += a;
    }
    CHECK(i == 10);

    // Check direct type (const)
    i = 0;
    for (const int a : v) {
        i += a;
    }
    CHECK(i == 10);

    // Check direct type (non const)
    i = 0;
    for (int a : v) {
        i += a;
    }
    CHECK(i == 10);
}

TEST_CASE("Test LCompilers::Str") {
    Allocator al(1024);
    LCompilers::Str s;
    const char *data = "Some string.";

    s.p = const_cast<char*>(data);
    s.n = 2;
    CHECK(s.size() == 2);
    CHECK(s.p == data);
    CHECK(s.str() == "So");

    std::string scopy = s.str();
    CHECK(s.p != &scopy[0]);
    CHECK(scopy == "So");
    CHECK(scopy[0] == 'S');
    CHECK(scopy[1] == 'o');
    CHECK(scopy[2] == '\x00');

    char *copy = s.c_str(al);
    CHECK(s.p != copy);
    CHECK(copy[0] == 'S');
    CHECK(copy[1] == 'o');
    CHECK(copy[2] == '\x00');
}

TEST_CASE("Test LFortran::Allocator") {
    Allocator al(32);
    // Size is what we asked (32) plus alignment (8) = 40
    CHECK(al.size_total() == 40);

    // Fits in the pre-allocated chunk
    al.alloc(32);
    CHECK(al.size_total() == 40);

    // Chunk doubles
    al.alloc(32);
    CHECK(al.size_total() == 80);

    // Chunk doubles
    al.alloc(90);
    CHECK(al.size_total() == 160);

    // We asked more than can fit in the doubled chunk (2*160),
    // so the chunk will be equal to what we asked (1024) plus alignment (8)
    al.alloc(1024);
    CHECK(al.size_total() == 1032);
}

TEST_CASE("Test LFortran::Allocator 2") {
    Allocator al(32);
    int *p = al.allocate<int>();
    p[0] = 5;

    p = al.allocate<int>(3);
    p[0] = 1;
    p[1] = 2;
    p[2] = 3;

    std::vector<int> *v = al.make_new<std::vector<int>>(5);
    CHECK(v->size() == 5);
    // Must manually call the destructor:
    v->~vector<int>();
}

using tt = yytokentype;

TEST_CASE("Tokenizer") {
    Allocator al(1024);
    std::string s;
    std::vector<int> ref;
    std::vector<LCompilers::LFortran::YYSTYPE> stypes;
    LCompilers::diag::Diagnostics diagnostics;

    s = R"(subroutine
    x = y
    x = 2*y
    subroutine)";
    ref = {
        tt::KW_SUBROUTINE,
        tt::TK_NEWLINE,
        tt::TK_NAME,
        tt::TK_EQUAL,
        tt::TK_NAME,
        tt::TK_NEWLINE,
        tt::TK_NAME,
        tt::TK_EQUAL,
        tt::TK_INTEGER,
        tt::TK_STAR,
        tt::TK_NAME,
        tt::TK_NEWLINE,
        tt::KW_SUBROUTINE,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2*x**3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_STAR,
        tt::TK_NAME,
        tt::TK_POW,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "(2*x**3)";
    ref = {
        tt::TK_LPAREN,
        tt::TK_INTEGER,
        tt::TK_STAR,
        tt::TK_NAME,
        tt::TK_POW,
        tt::TK_INTEGER,
        tt::TK_RPAREN,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2*x";
    ref = {
        tt::TK_INTEGER,
        tt::TK_STAR,
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    // `?` is a token of its own since Fortran 2023 added conditional
    // expressions (6.2.1, 10.1.2.3)
    s = "(x ? 1 : 0)";
    ref = {
        tt::TK_LPAREN,
        tt::TK_NAME,
        tt::TK_QUESTION,
        tt::TK_INTEGER,
        tt::TK_COLON,
        tt::TK_INTEGER,
        tt::TK_RPAREN,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    // `.nil.` is a token of its own (6.2.1), not a defined operator
    s = "(x ? y : .nil.)";
    ref = {
        tt::TK_LPAREN,
        tt::TK_NAME,
        tt::TK_QUESTION,
        tt::TK_NAME,
        tt::TK_COLON,
        tt::TK_NIL,
        tt::TK_RPAREN,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2*@";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);

    s = "2*#";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);

    s = "2*$";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);

    s = "2*^";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);

    s = "2*&";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);

    s = "2*~";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);

    s = "2*`";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);

    s = "2*\\";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);

    s = "2*4294967295"; // 2**32-1, works everywhere
    ref = {
        tt::TK_INTEGER,
        tt::TK_STAR,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(TRY(tokens(al, s, diagnostics, &stypes, nullptr, false)) == ref);
    CHECK(stypes[0].int_suffix.int_n.n == 2);
    unsigned long nref = 4294967295U;
    CHECK(stypes[2].int_suffix.int_n.n == nref);

    s = "2*18446744073709551616"; // 2**64, too large, will throw an exception
    stypes.clear();
    CHECK(TRY(tokens(al, s, diagnostics, &stypes, nullptr, false)) == ref);
    LCompilers::BigInt::BigInt n = stypes[2].int_suffix.int_n;
    CHECK(n.is_large());
    CHECK(n.str() == "18446744073709551616");

    // The tokenizer will only go to the first null character
    s = "2*x\0yyyyy";
    ref = {
        tt::TK_INTEGER,
        tt::TK_STAR,
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);
    s = "2*x yyyyy";
    ref = {
        tt::TK_INTEGER,
        tt::TK_STAR,
        tt::TK_NAME,
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2*x\n**3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_STAR,
        tt::TK_NAME,
        tt::TK_NEWLINE,
        tt::TK_POW,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(
    x = 1
    x = y

    x = 2*y
    )";
    ref = {
        tt::TK_NEWLINE,
        tt::TK_NAME,
        tt::TK_EQUAL,
        tt::TK_INTEGER,
        tt::TK_NEWLINE,

        tt::TK_NAME,
        tt::TK_EQUAL,
        tt::TK_NAME,
        tt::TK_NEWLINE,
        tt::TK_NEWLINE,

        tt::TK_NAME,
        tt::TK_EQUAL,
        tt::TK_INTEGER,
        tt::TK_STAR,
        tt::TK_NAME,
        tt::TK_NEWLINE,

        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "x = 1; x = y;;x = 2*y";
    ref = {
        tt::TK_NAME,
        tt::TK_EQUAL,
        tt::TK_INTEGER,
        tt::TK_SEMICOLON,

        tt::TK_NAME,
        tt::TK_EQUAL,
        tt::TK_NAME,
        tt::TK_SEMICOLON,
        tt::TK_SEMICOLON,

        tt::TK_NAME,
        tt::TK_EQUAL,
        tt::TK_INTEGER,
        tt::TK_STAR,
        tt::TK_NAME,

        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "\n2*x\n\n;;\n**3\n";
    ref = {
        tt::TK_NEWLINE,
        tt::TK_INTEGER,
        tt::TK_STAR,
        tt::TK_NAME,
        tt::TK_NEWLINE,
        tt::TK_NEWLINE,
        tt::TK_SEMICOLON,
        tt::TK_SEMICOLON,
        tt::TK_NEWLINE,
        tt::TK_POW,
        tt::TK_INTEGER,
        tt::TK_NEWLINE,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "exit subroutine";
    ref = {
        tt::KW_EXIT,
        tt::KW_SUBROUTINE,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "Exit Subroutine";
    ref = {
        tt::KW_EXIT,
        tt::KW_SUBROUTINE,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "EXIT SUBROUTINE";
    ref = {
        tt::KW_EXIT,
        tt::KW_SUBROUTINE,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "exIT SuBrOuTiNe";
    ref = {
        tt::KW_EXIT,
        tt::KW_SUBROUTINE,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "exITt SuBrOuTiNe";
    ref = {
        tt::TK_NAME,
        tt::KW_SUBROUTINE,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "exitsubroutine";
    ref = {
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "x 2";
    ref = {
        tt::TK_NAME,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "x2";
    ref = {
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    // An integer followed by a name at the start of a line is a statement
    // label, both at the start of the input and after a newline.
    s = "2 x";
    ref = {
        tt::TK_LABEL,
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "\n2 x";
    ref = {
        tt::TK_NEWLINE,
        tt::TK_LABEL,
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2x";
    ref = {
        tt::TK_INTEGER,
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "x_2";
    ref = {
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "x_";
    ref = {
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "_x";
    ref = {
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "not";
    ref = {
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = ".not.";
    ref = {
        tt::TK_NOT,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = ".nnot.";
    ref = {
        tt::TK_DEF_OP,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2.nnot.3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_DEF_OP,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2 .nnot. 3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_DEF_OP,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2.not.3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_NOT,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2 .not. 3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_NOT,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2..nnot..3";
    ref = {
        tt::TK_REAL,
        tt::TK_DEF_OP,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2. .nnot. .3";
    ref = {
        tt::TK_REAL,
        tt::TK_DEF_OP,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2 == 3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_EQ,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2==3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_EQ,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2 .eq. 3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_EQ,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2.eq.3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_EQ,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2.==.3";
    ref = {
        tt::TK_REAL,
        tt::TK_EQ,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2..eq..3";
    ref = {
        tt::TK_REAL,
        tt::TK_EQ,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2..eq.3.";
    ref = {
        tt::TK_REAL,
        tt::TK_EQ,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2._dp.eq.3._dp";
    ref = {
        tt::TK_REAL,
        tt::TK_EQ,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2. .not. .3";
    ref = {
        tt::TK_REAL,
        tt::TK_NOT,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2..nnot..3";
    ref = {
        tt::TK_REAL,
        tt::TK_DEF_OP,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2..not..3";
    ref = {
        tt::TK_REAL,
        tt::TK_NOT,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2.e.3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_DEF_OP,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "2.e5.3";
    ref = {
        tt::TK_REAL,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "nnot";
    ref = {
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "1+1.0+2";
    ref = {
        tt::TK_INTEGER,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "1+1d0+2";
    ref = {
        tt::TK_INTEGER,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "1D-5+1.e12+2.E-10+1.E+10+1e10";
    ref = {
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "3 + .3 + .3e-3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "3 + 3. + 3.e-3";
    ref = {
        tt::TK_INTEGER,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "3_i + 3._dp + 3.e-3_dp + 0.3_dp + 1e5_dp";
    ref = {
        tt::TK_INTEGER,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = "3_4 + 3._8 + 3.e-3_8 + 0.3_8 + 1e5_8";
    ref = {
        tt::TK_INTEGER,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::TK_PLUS,
        tt::TK_REAL,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = ".true. .and. .false.";
    ref = {
        tt::TK_TRUE,
        tt::TK_AND,
        tt::TK_FALSE,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = ".true._lp .and. .false._8";
    ref = {
        tt::TK_TRUE,
        tt::TK_AND,
        tt::TK_FALSE,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = ".true._lp .and._lp .false._8";
    ref = {
        tt::TK_TRUE,
        tt::TK_AND,
        tt::TK_NAME,
        tt::TK_FALSE,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = ".true. _lp .and. _lp .false. _8";
    ref = {
        tt::TK_TRUE,
        tt::TK_NAME,
        tt::TK_AND,
        tt::TK_NAME,
        tt::TK_FALSE,
        tt::TK_NAME,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = ".and .false.";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);

    s = "and. .false.";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);

    s = R"(print *, "ok", 3)";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, "o'k", 3)";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, "o''k", 3)";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, "o'x'k", 3)";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, "o,""k", 3)";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, "o,""k", "s""")";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, 'ok', 3)";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, 'o"k', 3)";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, 'o""k', 3)";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, 'o"x"k', 3)";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, 'o,''k', 3)";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_INTEGER,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, 'o,''k', 's''')";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, "o,""k", "s''""''")";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, somekind_"o,""k", otherKind_"s''""''")";
    ref = {
        tt::KW_PRINT,
        tt::TK_STAR,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::TK_COMMA,
        tt::TK_STRING,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(print *, "o,'"k", "s''""''")";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);

    s = R"(x ")";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);

    s = R"(x ')";
    CHECK_THROWS_AS(tokens(al, s), TokenizerError0);


    s = R"(if (x) then
               y = 5
           end if)";
    ref = {
        tt::KW_IF, tt::TK_LPAREN, tt::TK_NAME, tt::TK_RPAREN, tt::KW_THEN, tt::TK_NEWLINE,
        tt::TK_NAME, tt::TK_EQUAL, tt::TK_INTEGER, tt::TK_NEWLINE,
        tt::KW_END_IF,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(if (x) then
               y = 5
           enD  iF)";
    ref = {
        tt::KW_IF, tt::TK_LPAREN, tt::TK_NAME, tt::TK_RPAREN, tt::KW_THEN, tt::TK_NEWLINE,
        tt::TK_NAME, tt::TK_EQUAL, tt::TK_INTEGER, tt::TK_NEWLINE,
        tt::KW_END_IF,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);

    s = R"(if (x) then
               y = 5
           endif)";
    ref = {
        tt::KW_IF, tt::TK_LPAREN, tt::TK_NAME, tt::TK_RPAREN, tt::KW_THEN, tt::TK_NEWLINE,
        tt::TK_NAME, tt::TK_EQUAL, tt::TK_INTEGER, tt::TK_NEWLINE,
        tt::KW_ENDIF,
        tt::END_OF_FILE,
    };
    CHECK(tokens(al, s) == ref);
}

TEST_CASE("Every token converts to text") {
    // The interactive prompt and --show-tokens convert every token with
    // token2text(). UMINUS is the first precedence-only symbol after the
    // tokens declared in parser.yy.
    using LCompilers::LFortran::token2text;
    CHECK(token2text(tt::END_OF_FILE) == "end of file");
    for (int token = tt::TK_NEWLINE; token < tt::UMINUS; token++) {
        CAPTURE(token);
        CHECK_NOTHROW(token2text(token));
    }
    CHECK(token2text(tt::TK_XOR) == ".xor.");
    CHECK(token2text(tt::KW_BYTE) == "byte");
    CHECK(token2text(tt::KW_IN_OUT) == "in out");
    CHECK(token2text(tt::KW_DOUBLE_COMPLEX) == "doublecomplex");
}

#define cast(type, p) (LCompilers::LFortran::AST::type##_t*) (p)

TEST_CASE("Location") {
    std::string input = R"(subroutine f
    x = y
    x = 213*yz
    end subroutine)";

    Allocator al(1024*1024);
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions co;
    co.interactive = true;
    LCompilers::LFortran::AST::ast_t* result = TRY(parse(al, input, diagnostics, co))->m_items[0];
    CHECK(result->loc.first == 0);
    CHECK(result->loc.last == 55);
    auto sub = cast(Subroutine, result);
    auto stmt = cast(Assignment, sub->m_items[1]);
    CHECK(stmt->base.base.loc.first == 27);
    CHECK(stmt->base.base.loc.last == 36);
    auto m = cast(BinOp, stmt->m_value);
    CHECK(m->base.base.loc.first == 31);
    CHECK(m->base.base.loc.last == 36);
    auto i = cast(Num, m->m_left);
    CHECK(i->m_n == 213);
    CHECK(i->base.base.loc.first == 31);
    CHECK(i->base.base.loc.last == 33);
    auto sym = cast(Name, m->m_right);
    CHECK(std::string(sym->m_id) == "yz");
    CHECK(sym->base.base.loc.first == 35);
    CHECK(sym->base.base.loc.last == 36);
    auto sym2 = cast(Name, stmt->m_target);
    CHECK(std::string(sym2->m_id) == "x");
    CHECK(sym2->base.base.loc.first == 27);
    CHECK(sym2->base.base.loc.last == 27);

    input = R"(function f()
    x = y
    x = 213*yz
    end function)";
    result = TRY(parse(al, input, diagnostics, co))->m_items[0];
    CHECK(result->loc.first == 0);
    CHECK(result->loc.last == 53);

    input = R"(program f
    x = y
    x = 213*yz
    end program)";
    result = TRY(parse(al, input, diagnostics, co))->m_items[0];
    CHECK(result->loc.first == 0);
    CHECK(result->loc.last == 49);
}

TEST_CASE("Errors") {
    Allocator al(1024*1024);
    std::string input;
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions co;
    co.interactive = true;

    input = "(2+3+";
    Result<LCompilers::LFortran::AST::TranslationUnit_t*> res = parse(al, input, diagnostics, co);
    CHECK(res.ok == false);
    REQUIRE(diagnostics.diagnostics.size() >= 1);
    CHECK(diagnostics.diagnostics[0].stage == LCompilers::diag::Stage::Parser);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.first == 5);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.last == 5);
    diagnostics.diagnostics.clear();


    input = R"(function f()
    x = y
    x = 213*yz+*
    end function)";
    res = parse(al, input, diagnostics, co);
    CHECK(res.ok == false);
    REQUIRE(diagnostics.diagnostics.size() >= 1);
    CHECK(diagnostics.diagnostics[0].stage == LCompilers::diag::Stage::Parser);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.first == 38);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.last == 38);
    diagnostics.diagnostics.clear();

    input = R"(function f()
    x = y
    x = 213-*yz
    end function)";
    res = parse(al, input, diagnostics, co);
    CHECK(res.ok == false);
    REQUIRE(diagnostics.diagnostics.size() >= 1);
    CHECK(diagnostics.diagnostics[0].stage == LCompilers::diag::Stage::Parser);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.first == 35);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.last == 35);
    diagnostics.diagnostics.clear();

    input = R"(function f()
    x = y xxy xx
    x = 213*yz
    end function)";
    res = parse(al, input, diagnostics, co);
    CHECK(res.ok == false);
    REQUIRE(diagnostics.diagnostics.size() >= 1);
    CHECK(diagnostics.diagnostics[0].stage == LCompilers::diag::Stage::Parser);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.first == 23);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.last == 25);
    diagnostics.diagnostics.clear();

    input = "1 + .notx.";
    res = parse(al, input, diagnostics, co);
    CHECK(res.ok == false);
    REQUIRE(diagnostics.diagnostics.size() >= 1);
    CHECK(diagnostics.diagnostics[0].stage == LCompilers::diag::Stage::Parser);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.first == 10);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.last == 10);
    diagnostics.diagnostics.clear();

    input = "1 + x allocate y";
    res = parse(al, input, diagnostics, co);
    CHECK(res.ok == false);
    REQUIRE(diagnostics.diagnostics.size() >= 1);
    CHECK(diagnostics.diagnostics[0].stage == LCompilers::diag::Stage::Parser);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.first == 6);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.last == 13);
    diagnostics.diagnostics.clear();

    input = "1 @ x allocate y";
    res = parse(al, input, diagnostics, co);
    CHECK(res.ok == false);
    REQUIRE(diagnostics.diagnostics.size() >= 1);
    CHECK(diagnostics.diagnostics[0].stage == LCompilers::diag::Stage::Tokenizer);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.first == 2);
    CHECK(diagnostics.diagnostics[0].labels[0].spans[0].loc.last == 2);
    diagnostics.diagnostics.clear();
}

// A bare ALLOCATE or DEALLOCATE at interactive top level is that statement.
// The same name in an expression is still a call.
TEST_CASE("Interactive allocate statement") {
    Allocator al(1024*1024);
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions co;
    co.interactive = true;

    auto parse_ok = [&](const std::string &input) {
        diagnostics.diagnostics.clear();
        Result<LCompilers::LFortran::AST::TranslationUnit_t*> res =
            parse(al, input, diagnostics, co);
        REQUIRE(res.ok);
        return res.result;
    };

    LCompilers::LFortran::AST::TranslationUnit_t* tu = parse_ok("allocate(a(1))\n");
    REQUIRE(tu->n_items == 1);
    REQUIRE(tu->m_items[0]->type == LCompilers::LFortran::AST::astType::decl_stmt);
    CHECK(LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Allocate_t>(
        *LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::decl_stmt_t>(
            tu->m_items[0])));

    tu = parse_ok("deallocate(a)\n");
    REQUIRE(tu->n_items == 1);
    REQUIRE(tu->m_items[0]->type == LCompilers::LFortran::AST::astType::decl_stmt);
    CHECK(LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Deallocate_t>(
        *LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::decl_stmt_t>(
            tu->m_items[0])));

    tu = parse_ok("y = allocate(2)\n");
    REQUIRE(tu->n_items == 1);
    REQUIRE(tu->m_items[0]->type == LCompilers::LFortran::AST::astType::decl_stmt);
    auto *asg = LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::Assignment_t>(
        LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::decl_stmt_t>(
            tu->m_items[0]));
    REQUIRE(LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::FuncCallOrArray_t>(
        *asg->m_value));
    CHECK(std::string(LCompilers::LFortran::AST::down_cast<
        LCompilers::LFortran::AST::FuncCallOrArray_t>(asg->m_value)->m_func) == "allocate");

    tu = parse_ok("program p\nallocate(a(1))\ndeallocate(a)\nend program\n");
    REQUIRE(tu->n_items == 1);
    auto *prog = LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::Program_t>(
        LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::mod_t>(tu->m_items[0]));
    REQUIRE(prog->n_items == 2);
    CHECK(LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Allocate_t>(
        *prog->m_items[0]));
    CHECK(LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Deallocate_t>(
        *prog->m_items[1]));
}

// A bare I/O statement at interactive top level is that statement, not a call
// to an undeclared function. A keyword used as a name in an expression stays a
// call.
TEST_CASE("Interactive I/O statement") {
    Allocator al(1024*1024);
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::CompilerOptions co;
    co.interactive = true;

    auto parse_ok = [&](const std::string &input) {
        diagnostics.diagnostics.clear();
        Result<LCompilers::LFortran::AST::TranslationUnit_t*> res =
            parse(al, input, diagnostics, co);
        REQUIRE(res.ok);
        return res.result;
    };

    using K = LCompilers::LFortran::AST::decl_stmtType;
    const std::vector<std::pair<std::string, K>> cases = {
        {"open(newunit=u, file=\"x\")\n", K::Open},
        {"open(unit=10, file=\"x\", status=\"replace\")\n", K::Open},
        {"close(u)\n", K::Close},
        {"rewind(u)\n", K::Rewind},
        {"backspace(u)\n", K::Backspace},
        {"endfile(u)\n", K::Endfile},
        {"flush(u)\n", K::Flush},
        {"inquire(unit=u, opened=ok)\n", K::Inquire},
        {"nullify(p)\n", K::Nullify},
        {"write(u, *)\n", K::Write},
        {"write(u, \"(A)\") \"text\"\n", K::Write},
        {"read(u, *)\n", K::Read},
    };
    for (auto &c : cases) {
        auto *tu = parse_ok(c.first);
        INFO(c.first);
        REQUIRE(tu->n_items == 1);
        REQUIRE(tu->m_items[0]->type == LCompilers::LFortran::AST::astType::decl_stmt);
        CHECK(LCompilers::LFortran::AST::down_cast<
            LCompilers::LFortran::AST::decl_stmt_t>(tu->m_items[0])->type == c.second);
    }

    auto *tu = parse_ok("y = open(x)\n");
    REQUIRE(tu->n_items == 1);
    REQUIRE(tu->m_items[0]->type == LCompilers::LFortran::AST::astType::decl_stmt);
    auto *asg = LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::Assignment_t>(
        LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::decl_stmt_t>(
            tu->m_items[0]));
    REQUIRE(LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::FuncCallOrArray_t>(
        *asg->m_value));
    CHECK(std::string(LCompilers::LFortran::AST::down_cast<
        LCompilers::LFortran::AST::FuncCallOrArray_t>(asg->m_value)->m_func) == "open");

    tu = parse_ok("program p\nopen(unit=10, file=\"x\")\nclose(10)\nend program\n");
    REQUIRE(tu->n_items == 1);
    auto *prog = LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::Program_t>(
        LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::mod_t>(tu->m_items[0]));
    REQUIRE(prog->n_items == 2);
    CHECK(LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Open_t>(
        *prog->m_items[0]));
    CHECK(LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Close_t>(
        *prog->m_items[1]));
}

TEST_CASE("cpp: an unterminated literal in a macro argument list") {
    // The apostrophe starts a character literal that ends at the end of the
    // input. The bytes after the terminating '\0', still in the string's
    // buffer, would close the argument list if they were read.
    std::vector<std::string> sources = {
        "#define f(a) a\nx = f(1 + & ! it's\n  2)\n",
        "#define f(a) a\nx = f((1 + & ! it's\n  2))\n",
    };
    for (const std::string &source : sources) {
        INFO(source);
        std::string input = source + std::string(1, '\0') + "))\n";
        input.resize(source.size());
        LCompilers::CompilerOptions compiler_options;
        LCompilers::LFortran::CPreprocessor cpp(compiler_options);
        LCompilers::LocationManager lm;
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = "input.F90";
        lm.files.push_back(fl);
        lm.file_ends.push_back(input.size());
        LCompilers::diag::Diagnostics diagnostics;
        Result<std::string> res = cpp.run(input, lm, cpp.macro_definitions,
            diagnostics);
        CHECK(!res.ok);
        CHECK(diagnostics.diagnostics.size() == 1);
        if (!diagnostics.diagnostics.empty()) {
            CHECK(diagnostics.diagnostics[0].stage
                == LCompilers::diag::Stage::CPreprocessor);
        }
    }
}

TEST_CASE("cpp: -D options are the same for every preprocessed file") {
    // `lfortran --cpp -DX=2 a.F90 b.F90` preprocesses each file with a new
    // CPreprocessor made from the same compiler options
    LCompilers::CompilerOptions compiler_options;
    compiler_options.c_preprocessor_macro_options = {{false, "X=2"},
        {false, "Y"}};
    for (int i = 0; i < 2; i++) {
        INFO(i);
        LCompilers::LFortran::CPreprocessor cpp(compiler_options);
        CHECK(cpp.macro_definitions["X"].expansion == "2");
        CHECK(cpp.macro_definitions["Y"].expansion == "1");
    }
    REQUIRE(compiler_options.c_preprocessor_macro_options.size() == 2);
    CHECK(compiler_options.c_preprocessor_macro_options[0].text == "X=2");
    CHECK(compiler_options.c_preprocessor_macro_options[1].text == "Y");
}

TEST_CASE("cpp: -D and -U options apply in command line order") {
    LCompilers::CompilerOptions compiler_options;
    compiler_options.c_preprocessor_macro_options = {{false, "A"},
        {true, "A"}, {true, "B"}, {false, "B=2"}, {false, "C=1"},
        {true, " /* c */ C=1 "}, {false, "F(a)=a"}, {true, "F(a)"},
        {true, "__LFORTRAN__"}, {true, "__LINE__"}, {true, "__DATE__"},
        {false, "__FILE__=1"}, {true, "__FILE__"}, {false, "__TIME__=12"}};
    LCompilers::LFortran::CPreprocessor cpp(compiler_options);
    CHECK(cpp.macro_definitions.count("A") == 0);
    CHECK(cpp.macro_definitions["B"].expansion == "2");
    CHECK(cpp.macro_definitions.count("C") == 0);
    CHECK(cpp.macro_definitions.count("F") == 0);
    CHECK(cpp.macro_definitions.count("__LFORTRAN__") == 0);
    CHECK(cpp.macro_definitions.count("__LINE__") == 0);
    CHECK(cpp.macro_definitions.count("__DATE__") == 0);
    CHECK(cpp.macro_definitions.count("__FILE__") == 0);
    // -D overrides a predefined macro, as in cpp
    CHECK(cpp.macro_definitions["__TIME__"].expansion == "12");
    CHECK(cpp.macro_definitions.count("__VERSION__") == 1);
}

TEST_CASE("cpp: _OPENMP predefined macro") {
    {
        LCompilers::CompilerOptions compiler_options;
        LCompilers::LFortran::CPreprocessor cpp(compiler_options);
        CHECK(cpp.macro_definitions.count("_OPENMP") == 0);
    }
    {
        LCompilers::CompilerOptions compiler_options;
        compiler_options.openmp = true;
        LCompilers::LFortran::CPreprocessor cpp(compiler_options);
        REQUIRE(cpp.macro_definitions.count("_OPENMP") == 1);
        CHECK(cpp.macro_definitions["_OPENMP"].expansion == "201511");
    }
    {
        LCompilers::CompilerOptions compiler_options;
        compiler_options.openmp = true;
        compiler_options.c_preprocessor_macro_options = {{true, "_OPENMP"}};
        LCompilers::LFortran::CPreprocessor cpp(compiler_options);
        CHECK(cpp.macro_definitions.count("_OPENMP") == 0);
    }
    {
        LCompilers::CompilerOptions compiler_options;
        compiler_options.openmp = true;
        compiler_options.c_preprocessor_macro_options = {{false, "_OPENMP=201811"}};
        LCompilers::LFortran::CPreprocessor cpp(compiler_options);
        REQUIRE(cpp.macro_definitions.count("_OPENMP") == 1);
        CHECK(cpp.macro_definitions["_OPENMP"].expansion == "201811");
    }
}

TEST_CASE("cpp: unified macro expander and directive edge cases") {
    auto preprocess = [](const std::string &source,
            const std::vector<LCompilers::CPreprocessorMacroOption> &opts = {}) {
        LCompilers::CompilerOptions compiler_options;
        compiler_options.c_preprocessor_macro_options = opts;
        LCompilers::LFortran::CPreprocessor cpp(compiler_options);
        LCompilers::LocationManager lm;
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = "input.F90";
        lm.files.push_back(fl);
        lm.file_ends.push_back(source.size());
        LCompilers::diag::Diagnostics diagnostics;
        Result<std::string> res = cpp.run(source, lm, diagnostics);
        return std::make_pair(res, diagnostics);
    };

    // Object-like macro with ## pastes in #if expressions as well as source text
    {
        auto r = preprocess(
            "#define ab 42\n#define CAT a ## b\n#if CAT == 42\nx = CAT\n#endif\n");
        REQUIRE(r.first.ok);
        CHECK(r.first.result.find("x = 42") != std::string::npos);
    }

    // Zero-parameter function-like macro accepts form feed / vertical tab in ()
    {
        auto r = preprocess("#define Z() 7\nx = Z(\f\v)\n");
        REQUIRE(r.first.ok);
        CHECK(r.first.result.find("x = 7") != std::string::npos);
    }

    // -D and -U report unterminated comments
    {
        auto r_d = preprocess("end\n", {{false, "/* unterminated"}});
        CHECK(!r_d.first.ok);
        CHECK(!r_d.second.diagnostics.empty());

        auto r_u = preprocess("end\n", {{true, "/* unterminated"}});
        CHECK(!r_u.first.ok);
        CHECK(!r_u.second.diagnostics.empty());
    }

    // #line with __LINE__ inside a macro body uses the directive's line, not body offset
    {
        auto r = preprocess(
            "#define X(a, b) b\n"
            "#define L X(1234567890, __LINE__)\n"
            "#line L\n"
            "x = __LINE__\n");
        REQUIRE(r.first.ok);
        CHECK(r.first.result.find("#line  3\n") != std::string::npos);
        CHECK(r.first.result.find("x = 3") != std::string::npos);
    }

    // Macros inside Fortran `!` comments in macro arguments are not expanded
    {
        auto r = preprocess(
            "#define F(x) x\n"
            "#define BAR 999\n"
            "#define M(y) y\n"
            "x = F(1 & ! BAR\n"
            "      + 2)\n"
            "y = F(1 & ! comment M\n"
            "      + (2))\n");
        REQUIRE(r.first.ok);
        CHECK(r.first.result.find("! BAR") != std::string::npos);
        CHECK(r.first.result.find("999") == std::string::npos);
        CHECK(r.first.result.find("! comment M") != std::string::npos);
    }

    // Nested macros inside macro expansions beginning with directive sentinels
    // (`!$OMP`, `!$omp`, `!$`, `!$ACC`) are rescanned, while plain `!` comments,
    // trailing inline `!` comments, and `!$Id:` comments are not expanded.
    {
        auto r = preprocess(
            "#define STRIP(x) UNWRAP x\n"
            "#define UNWRAP(content) content\n"
            "#define SIMD_CLAUSE(clauses) !$OMP SIMD STRIP(clauses)\n"
            "#define SIMD_LOWER(clauses) !$omp simd STRIP(clauses)\n"
            "#define OMP_PREFIX !$OMP\n"
            "#define SIMD_NESTED(clauses) OMP_PREFIX SIMD STRIP(clauses)\n"
            "#define COND_STMT(x) !$ x\n"
            "#define ACC_LOOP(clauses) !$ACC LOOP STRIP(clauses)\n"
            "#define BAD 999\n"
            "#define SIMD_TRAIL(clauses) !$OMP SIMD STRIP(clauses) ! BAD\n"
            "#define PLAIN_CMT ! BAD\n"
            "#define RCS_CMT !$Id: BAD\n"
            "SIMD_CLAUSE((PRIVATE(k)))\n"
            "SIMD_CLAUSE((PRIVATE(j, k) REDUCTION(+:s)))\n"
            "SIMD_LOWER((PRIVATE(k)))\n"
            "SIMD_NESTED((PRIVATE(k)))\n"
            "COND_STMT(n = BAD)\n"
            "ACC_LOOP((PRIVATE(k)))\n"
            "SIMD_TRAIL((PRIVATE(k)))\n"
            "PLAIN_CMT\n"
            "RCS_CMT\n");
        REQUIRE(r.first.ok);
        CHECK(r.first.result.find("!$OMP SIMD PRIVATE(k)\n") != std::string::npos);
        CHECK(r.first.result.find("!$OMP SIMD PRIVATE(j, k) REDUCTION(+:s)\n") != std::string::npos);
        CHECK(r.first.result.find("!$omp simd PRIVATE(k)\n") != std::string::npos);
        CHECK(r.first.result.find("!$ n = 999\n") != std::string::npos);
        CHECK(r.first.result.find("!$ACC LOOP PRIVATE(k)\n") != std::string::npos);
        CHECK(r.first.result.find("!$OMP SIMD PRIVATE(k) ! BAD\n") != std::string::npos);
        CHECK(r.first.result.find("! BAD\n") != std::string::npos);
        CHECK(r.first.result.find("!$Id: BAD\n") != std::string::npos);
        CHECK(r.first.result.find("STRIP(") == std::string::npos);
    }

    // /* comment */ between function-like macro name and '(' is skipped
    {
        auto r = preprocess(
            "#define F(x) (x + 1)\n"
            "#define ID F\n"
            "x = F /* comment */ (1)\n"
            "y = ID /* comment */ (1)\n");
        REQUIRE(r.first.ok);
        CHECK(r.first.result.find("x = (1 + 1)") != std::string::npos);
        CHECK(r.first.result.find("y = (1 + 1)") != std::string::npos);
    }

    // Null directive '#' at EOF without trailing newline is dropped
    {
        auto r = preprocess("x = 1\n#");
        REQUIRE(r.first.ok);
        CHECK(r.first.result.find('#') == std::string::npos);
    }

    // Fixed-form column-1 comment on line 1 after a UTF-8 BOM
    {
        LCompilers::CompilerOptions compiler_options;
        compiler_options.fixed_form = true;
        LCompilers::LFortran::CPreprocessor cpp(compiler_options);
        std::string source = "\xEF\xBB\xBF" "C don't expand\n      x = 1\n";
        LCompilers::LocationManager lm;
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = "input.F";
        lm.files.push_back(fl);
        lm.file_ends.push_back(source.size());
        LCompilers::diag::Diagnostics diagnostics;
        Result<std::string> res = cpp.run(source, lm, diagnostics);
        REQUIRE(res.ok);
        CHECK(res.result.find("C don't expand") != std::string::npos);
    }

    // #include inside macro arguments feeds included tokens into the argument
    // and keeps LocationManager intervals monotonic
    {
        std::filesystem::path tmp_dir = std::filesystem::temp_directory_path();
        std::filesystem::path hdr = tmp_dir / "lfortran_cpp_arg_inc_test.h";
        {
            std::ofstream out(hdr, std::ios::binary);
            out << "40 + 2\n";
        }
        LCompilers::CompilerOptions compiler_options;
        compiler_options.po.include_dirs.push_back(tmp_dir);
        LCompilers::LFortran::CPreprocessor cpp(compiler_options);
        std::string source =
            "#define F(x) (x)\n"
            "x = F(\n"
            "#include \"lfortran_cpp_arg_inc_test.h\"\n"
            ")\n";
        LCompilers::LocationManager lm;
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = "input.F90";
        lm.files.push_back(fl);
        lm.file_ends.push_back(source.size());
        LCompilers::diag::Diagnostics diagnostics;
        Result<std::string> res = cpp.run(source, lm, diagnostics);
        std::error_code ec;
        std::filesystem::remove(hdr, ec);
        REQUIRE(res.ok);
        CHECK(res.result.find("x = ( 40 + 2 )") != std::string::npos);
        const auto &in_starts = lm.files.back().in_start0;
        for (size_t i = 1; i < in_starts.size(); i++) {
            CHECK(in_starts[i] >= in_starts[i - 1]);
        }
    }

    // Indented conditionals inside macro arguments
    {
        auto r = preprocess(
            "#define F(x) (x)\n"
            "x = F(\n"
            "#if 0\n"
            "  /* comment\n"
            "  #endif\n"
            "  */\n"
            "  #else\n"
            "  42\n"
            "  #endif\n"
            ")\n");
        REQUIRE(r.first.ok);
        CHECK(r.first.result.find("42") != std::string::npos);
    }

    // Failed #include inside macro arguments reports only the header error
    {
        std::filesystem::path tmp_dir = std::filesystem::temp_directory_path();
        std::filesystem::path hdr = tmp_dir / "lfortran_cpp_arg_err_test.h";
        {
            std::ofstream out(hdr, std::ios::binary);
            out << "#error boom_in_arg\n";
        }
        LCompilers::CompilerOptions compiler_options;
        compiler_options.po.include_dirs.push_back(tmp_dir);
        LCompilers::LFortran::CPreprocessor cpp(compiler_options);
        std::string source =
            "#define F(x) (x)\n"
            "x = F(\n"
            "#include \"lfortran_cpp_arg_err_test.h\"\n"
            ")\n";
        LCompilers::LocationManager lm;
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = "input.F90";
        lm.files.push_back(fl);
        lm.file_ends.push_back(source.size());
        LCompilers::diag::Diagnostics diagnostics;
        Result<std::string> res = cpp.run(source, lm, diagnostics);
        std::error_code ec;
        std::filesystem::remove(hdr, ec);
        CHECK(!res.ok);
        REQUIRE(diagnostics.diagnostics.size() == 1);
        CHECK(diagnostics.diagnostics[0].message.find("boom_in_arg") != std::string::npos);
    }

    // '/*' inside Fortran '!' comment in macro argument is not a C comment
    {
        auto r = preprocess(
            "#define F(x) (x)\n"
            "x = F(1 & ! /* not a C comment\n"
            "      + 2)\n");
        REQUIRE(r.first.ok);
        CHECK(r.first.result.find("! /* not a C comment") != std::string::npos);
    }

    // Rewritten multiline #line does not inject spurious pending newlines into -E
    {
        auto r = preprocess(
            "#line /*\n"
            "comment\n"
            "*/ 100 \"foo.f90\"\n"
            "integer :: a = 1\n"
            "integer :: b = 2\n");
        REQUIRE(r.first.ok);
        CHECK(r.first.result.find("integer :: a = 1\ninteger :: b = 2\n") != std::string::npos);
    }
}

TEST_CASE("OpenMP and pragma directives with CRLF line endings") {
    Allocator al(64 * 1024);
    LCompilers::CompilerOptions co;
    co.openmp = true;

    std::string source =
        "program p\r\n"
        "  integer :: i, a(4)\r\n"
        "!$omp threadprivate(i)\r\n"
        "!LF$ attributes simd :: a\r\n"
        "!$omp parallel do\r\n"
        "  do i = 1, 4\r\n"
        "    a(i) = i\r\n"
        "  end do\r\n"
        "!$omp end parallel do\r\n"
        "!$omp parallel &\r\n"
        "!$omp& do private(i)\r\n"
        "  do i = 1, 4\r\n"
        "    a(i) = i\r\n"
        "  end do\r\n"
        "!$omp end parallel &\r\n"
        "!$omp& do\r\n"
        "end program\r\n";

    LCompilers::diag::Diagnostics diagnostics;
    Result<LCompilers::LFortran::AST::TranslationUnit_t*> res =
        parse(al, source, diagnostics, co);
    REQUIRE(res.ok);
    REQUIRE(res.result->n_items == 1);
    auto *prog = LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::Program_t>(
        LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::mod_t>(
            res.result->m_items[0]));

    std::vector<LCompilers::LFortran::AST::DeclarationPragma_t*> decl_pragmas;
    std::vector<LCompilers::LFortran::AST::Pragma_t*> pragmas;
    for (size_t i = 0; i < prog->n_items; i++) {
        auto *stmt = prog->m_items[i];
        if (LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::DeclarationPragma_t>(*stmt)) {
            decl_pragmas.push_back(
                LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::DeclarationPragma_t>(stmt));
        } else if (LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Pragma_t>(*stmt)) {
            pragmas.push_back(
                LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::Pragma_t>(stmt));
        }
    }

    REQUIRE(decl_pragmas.size() == 2);
    CHECK(std::string(decl_pragmas[0]->m_text) == "!$omp threadprivate(i)");
    CHECK(std::string(decl_pragmas[1]->m_text) == "attributes simd :: a");

    REQUIRE(pragmas.size() == 4);
    CHECK(!pragmas[0]->m_end);
    CHECK(std::string(pragmas[0]->m_construct_name) == "parallel do");
    CHECK(pragmas[0]->n_clauses == 0);

    CHECK(pragmas[1]->m_end);
    CHECK(std::string(pragmas[1]->m_construct_name) == "parallel do");
    CHECK(pragmas[1]->n_clauses == 0);

    CHECK(!pragmas[2]->m_end);
    CHECK(std::string(pragmas[2]->m_construct_name) == "parallel do");
    REQUIRE(pragmas[2]->n_clauses == 1);
    CHECK(std::string(LCompilers::LFortran::AST::down_cast<
        LCompilers::LFortran::AST::String_t>(pragmas[2]->m_clauses[0])->m_s) == "private(i)");

    CHECK(pragmas[3]->m_end);
    CHECK(std::string(pragmas[3]->m_construct_name) == "parallel do");
    CHECK(pragmas[3]->n_clauses == 0);
}

TEST_CASE("Fixed-form OpenMP directives and conditional compilation") {
    std::string source =
        "      program p\r\n"
        "      integer n, k\r\n"
        "!$omp threadprivate(n)\r\n"
        "      n = 0\r\n"
        "c$omp parallel num_threads(2) ! trailing comment\r\n"
        "c     intervening comment\r\n"
        "\r\n"
        "c$omp& reduction(+:n)\r\n"
        "      n = n + 1\r\n"
        "*$OMP0END PARALLEL\r\n"
        "!$    k = 1\r\n"
        "c$    k = k + 2\r\n"
        "*$   &+ 3\r\n"
        "c$Id: ignored_comment\r\n"
        "  !$  k = 999\r\n"
        "      end\r\n";

    // With --openmp enabled: directives and conditional lines are parsed
    {
        Allocator al(64 * 1024);
        LCompilers::CompilerOptions co;
        co.fixed_form = true;
        co.openmp = true;
        LCompilers::LocationManager lm;
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = "input.f";
        lm.files.push_back(fl);
        lm.file_ends.push_back(source.size());
        LCompilers::diag::Diagnostics diagnostics;
        std::vector<std::filesystem::path> include_dirs;
        Result<std::string> prescanned = LCompilers::LFortran::prescan(
            source, lm, co.fixed_form, co.fixed_form_line_length,
            co.openmp, co.c_preprocessor, include_dirs, diagnostics);
        REQUIRE(prescanned.ok);
        const auto &out_starts = lm.files.back().out_start;
        for (size_t i = 1; i < out_starts.size(); i++) {
            CHECK(out_starts[i] >= out_starts[i - 1]);
        }
        Result<LCompilers::LFortran::AST::TranslationUnit_t*> res =
            parse(al, prescanned.result, diagnostics, co);
        REQUIRE(res.ok);
        REQUIRE(res.result->n_items == 1);
        auto *prog = LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::Program_t>(
            LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::mod_t>(
                res.result->m_items[0]));

        std::vector<LCompilers::LFortran::AST::DeclarationPragma_t*> decl_pragmas;
        std::vector<LCompilers::LFortran::AST::Pragma_t*> pragmas;
        size_t n_assignments = 0;
        for (size_t i = 0; i < prog->n_items; i++) {
            auto *stmt = prog->m_items[i];
            if (LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::DeclarationPragma_t>(*stmt)) {
                decl_pragmas.push_back(
                    LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::DeclarationPragma_t>(stmt));
            } else if (LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Pragma_t>(*stmt)) {
                pragmas.push_back(
                    LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::Pragma_t>(stmt));
            } else if (LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Assignment_t>(*stmt)) {
                n_assignments++;
            }
        }
        REQUIRE(decl_pragmas.size() == 1);
        CHECK(std::string(decl_pragmas[0]->m_text) == "!$omp threadprivate(n)");
        REQUIRE(pragmas.size() == 2);
        CHECK(!pragmas[0]->m_end);
        CHECK(std::string(pragmas[0]->m_construct_name) == "parallel");
        REQUIRE(pragmas[0]->n_clauses == 2);
        CHECK(std::string(LCompilers::LFortran::AST::down_cast<
            LCompilers::LFortran::AST::String_t>(pragmas[0]->m_clauses[0])->m_s) == "num_threads(2)");
        CHECK(std::string(LCompilers::LFortran::AST::down_cast<
            LCompilers::LFortran::AST::String_t>(pragmas[0]->m_clauses[1])->m_s) == "reduction(+:n)");
        CHECK(pragmas[1]->m_end);
        CHECK(std::string(pragmas[1]->m_construct_name) == "parallel");
        // n = 0, n = n + 1, k = 1, k = k + 2 + 3 (indented !$ and c$Id ignored)
        CHECK(n_assignments == 4);
    }

    // With --openmp disabled: all OpenMP directives and conditional lines are comments
    {
        Allocator al(64 * 1024);
        LCompilers::CompilerOptions co;
        co.fixed_form = true;
        co.openmp = false;
        LCompilers::LocationManager lm;
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = "input.f";
        lm.files.push_back(fl);
        lm.file_ends.push_back(source.size());
        LCompilers::diag::Diagnostics diagnostics;
        std::vector<std::filesystem::path> include_dirs;
        Result<std::string> prescanned = LCompilers::LFortran::prescan(
            source, lm, co.fixed_form, co.fixed_form_line_length,
            co.openmp, co.c_preprocessor, include_dirs, diagnostics);
        REQUIRE(prescanned.ok);
        Result<LCompilers::LFortran::AST::TranslationUnit_t*> res =
            parse(al, prescanned.result, diagnostics, co);
        REQUIRE(res.ok);
        auto *prog = LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::Program_t>(
            LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::mod_t>(
                res.result->m_items[0]));

        size_t n_pragmas = 0;
        size_t n_assignments = 0;
        for (size_t i = 0; i < prog->n_items; i++) {
            auto *stmt = prog->m_items[i];
            if (LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::DeclarationPragma_t>(*stmt)
                    || LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Pragma_t>(*stmt)) {
                n_pragmas++;
            } else if (LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Assignment_t>(*stmt)) {
                n_assignments++;
            }
        }
        CHECK(n_pragmas == 0);
        // Only n = 0 and n = n + 1
        CHECK(n_assignments == 2);
    }

    // CPreprocessor expands macros in fixed-form OpenMP lines only when --openmp is set
    {
        std::string cpp_src =
            "#define NT 2\n"
            "#define BAD 99\n"
            "      program p\n"
            "!$omp parallel num_threads(NT) ! BAD\n"
            "c$omp& reduction(+:n)\n"
            "*$    k = NT\n"
            "c$Id: BAD\n"
            "  !$  k = BAD\n"
            "      end\n";
        for (bool omp : {true, false}) {
            LCompilers::CompilerOptions co;
            co.fixed_form = true;
            co.openmp = omp;
            LCompilers::LFortran::CPreprocessor cpp(co);
            LCompilers::LocationManager lm;
            LCompilers::LocationManager::FileLocations fl;
            fl.in_filename = "input.F";
            lm.files.push_back(fl);
            lm.file_ends.push_back(cpp_src.size());
            LCompilers::diag::Diagnostics diagnostics;
            Result<std::string> res = cpp.run(cpp_src, lm, diagnostics);
            REQUIRE(res.ok);
            if (omp) {
                CHECK(res.result.find("!$omp parallel num_threads(2) ! BAD") != std::string::npos);
                CHECK(res.result.find("*$    k = 2") != std::string::npos);
            } else {
                CHECK(res.result.find("!$omp parallel num_threads(NT) ! BAD") != std::string::npos);
                CHECK(res.result.find("*$    k = NT") != std::string::npos);
            }
            CHECK(res.result.find("c$Id: BAD") != std::string::npos);
            CHECK(res.result.find("  !$  k = BAD") != std::string::npos);
            CHECK(res.result.find("99") == std::string::npos);
        }
    }

    // Unsupported compiler directive hints (!dir$/!dec$/!gcc$) between OpenMP
    // directive lines act like comments and preserve the continuation, while a
    // supported compiler directive (!dir$ ignore_tkr) is emitted separately.
    {
        std::string dir_src =
            "      subroutine s(a, n)\n"
            "      integer a, n\n"
            "!dir$ ignore_tkr a\n"
            "c$omp parallel num_threads(2)\n"
            "!dir$ unroll\n"
            "!dec$ ivdep\n"
            "  !gcc$ ivdep\n"
            "c$omp& reduction(+:n)\n"
            "      n = n + a\n"
            "c$omp end parallel\n"
            "      end\n";
        Allocator al(64 * 1024);
        LCompilers::CompilerOptions co;
        co.fixed_form = true;
        co.openmp = true;
        LCompilers::LocationManager lm;
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = "input.f";
        lm.files.push_back(fl);
        lm.file_ends.push_back(dir_src.size());
        LCompilers::diag::Diagnostics diagnostics;
        std::vector<std::filesystem::path> include_dirs;
        Result<std::string> prescanned = LCompilers::LFortran::prescan(
            dir_src, lm, co.fixed_form, co.fixed_form_line_length,
            co.openmp, co.c_preprocessor, include_dirs, diagnostics);
        REQUIRE(prescanned.ok);
        const auto &out_starts = lm.files.back().out_start;
        for (size_t i = 1; i < out_starts.size(); i++) {
            CHECK(out_starts[i] >= out_starts[i - 1]);
        }
        Result<LCompilers::LFortran::AST::TranslationUnit_t*> res =
            parse(al, prescanned.result, diagnostics, co);
        REQUIRE(res.ok);
        REQUIRE(res.result->n_items == 1);
        auto *sub = LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::Subroutine_t>(
            LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::program_unit_t>(
                res.result->m_items[0]));

        std::vector<LCompilers::LFortran::AST::DeclarationPragma_t*> decl_pragmas;
        std::vector<LCompilers::LFortran::AST::Pragma_t*> pragmas;
        for (size_t i = 0; i < sub->n_items; i++) {
            auto *stmt = sub->m_items[i];
            if (LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::DeclarationPragma_t>(*stmt)) {
                decl_pragmas.push_back(
                    LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::DeclarationPragma_t>(stmt));
            } else if (LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Pragma_t>(*stmt)) {
                pragmas.push_back(
                    LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::Pragma_t>(stmt));
            }
        }
        REQUIRE(decl_pragmas.size() == 1);
        CHECK(decl_pragmas[0]->m_type == LCompilers::LFortran::AST::pragma_typeType::DirPragma);
        CHECK(std::string(decl_pragmas[0]->m_text) == "ignore_tkr a");
        REQUIRE(pragmas.size() == 2);
        CHECK(!pragmas[0]->m_end);
        CHECK(std::string(pragmas[0]->m_construct_name) == "parallel");
        REQUIRE(pragmas[0]->n_clauses == 2);
        CHECK(std::string(LCompilers::LFortran::AST::down_cast<
            LCompilers::LFortran::AST::String_t>(pragmas[0]->m_clauses[0])->m_s) == "num_threads(2)");
        CHECK(std::string(LCompilers::LFortran::AST::down_cast<
            LCompilers::LFortran::AST::String_t>(pragmas[0]->m_clauses[1])->m_s) == "reduction(+:n)");
        CHECK(pragmas[1]->m_end);
        CHECK(std::string(pragmas[1]->m_construct_name) == "parallel");
    }

    // Emitting a supported compiler directive clears in_omp_directive so a
    // subsequent OpenMP continuation line is not appended onto it.
    {
        std::string sep_src =
            "      subroutine s(a)\n"
            "      integer a\n"
            "!$omp threadprivate(a)\n"
            "!dir$ ignore_tkr a\n"
            "c$omp& extra\n"
            "      end\n";
        LCompilers::CompilerOptions co;
        co.fixed_form = true;
        co.openmp = true;
        LCompilers::LocationManager lm;
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = "input.f";
        lm.files.push_back(fl);
        lm.file_ends.push_back(sep_src.size());
        LCompilers::diag::Diagnostics diagnostics;
        std::vector<std::filesystem::path> include_dirs;
        Result<std::string> prescanned = LCompilers::LFortran::prescan(
            sep_src, lm, co.fixed_form, co.fixed_form_line_length,
            co.openmp, co.c_preprocessor, include_dirs, diagnostics);
        REQUIRE(prescanned.ok);
        CHECK(prescanned.result.find("!dir$ ignore_tkr a\n") != std::string::npos);
        CHECK(prescanned.result.find("extra") == std::string::npos);
    }
}
