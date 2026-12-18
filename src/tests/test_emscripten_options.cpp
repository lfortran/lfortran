#include <tests/doctest.h>
#include <bin/lfortran_command_line_parser.h>
#include <bin/emscripten_link_options.h>

#include <cstdio>

using LCompilers::CommandLineInterface::LFortranCommandLineParser;
using LCompilers::CommandLineInterface::emscripten_link_options;

TEST_CASE("--fast-safe keeps optimizations and runtime checks")
{
    const char *safe[] = {"lfortran", "--fast-safe", "input.f90"};
    LFortranCommandLineParser safe_parser(3, safe);
    REQUIRE_NOTHROW(safe_parser.parse());
    CHECK(safe_parser.opts.compiler_options.po.fast);
    CHECK(safe_parser.opts.compiler_options.po.fast_safe);
    CHECK(safe_parser.opts.compiler_options.po.bounds_checking);
    CHECK(!safe_parser.opts.compiler_options.po.assume_no_runtime_errors());

    const char *fast[] = {"lfortran", "--fast", "input.f90"};
    LFortranCommandLineParser fast_parser(3, fast);
    REQUIRE_NOTHROW(fast_parser.parse());
    CHECK(fast_parser.opts.compiler_options.po.fast);
    CHECK(!fast_parser.opts.compiler_options.po.fast_safe);
    CHECK(!fast_parser.opts.compiler_options.po.bounds_checking);
    CHECK(fast_parser.opts.compiler_options.po.assume_no_runtime_errors());

    const char *both[] = {"lfortran", "--fast", "--fast-safe", "input.f90"};
    LFortranCommandLineParser both_parser(4, both);
    CHECK_THROWS_WITH_AS(both_parser.parse(),
        "error: --fast and --fast-safe cannot be used together",
        LCompilers::LCompilersException);

    const char *fast_checks[] = {"lfortran", "--fast",
        "--array-bounds-checking", "input.f90"};
    LFortranCommandLineParser fast_checks_parser(4, fast_checks);
    REQUIRE_NOTHROW(fast_checks_parser.parse());
    CHECK(fast_checks_parser.opts.compiler_options.po.fast);
    CHECK(fast_checks_parser.opts.compiler_options.po.bounds_checking);
    CHECK(fast_checks_parser.opts.compiler_options.po.assume_no_runtime_errors());

    const char *safe_off[] = {"lfortran", "--fast-safe",
        "--no-array-bounds-checking", "input.f90"};
    LFortranCommandLineParser safe_off_parser(4, safe_off);
    REQUIRE_NOTHROW(safe_off_parser.parse());
    CHECK(safe_off_parser.opts.compiler_options.po.fast_safe);
    CHECK(!safe_off_parser.opts.compiler_options.po.bounds_checking);

    const char *conflict[] = {"lfortran", "--array-bounds-checking",
        "--no-array-bounds-checking", "input.f90"};
    LFortranCommandLineParser conflict_parser(4, conflict);
    CHECK_THROWS_WITH_AS(conflict_parser.parse(),
        "error: --array-bounds-checking and --no-array-bounds-checking"
        " cannot be used together",
        LCompilers::LCompilersException);
}

TEST_CASE("-D and -U options are kept in command line order")
{
    const char *argv[] = {"lfortran", "--cpp", "-DX", "-UX", "-U", "Y",
        "input.f90", "-D", "Y=2", "-UZ", "-DX"};
    LFortranCommandLineParser parser(11, argv);
    REQUIRE_NOTHROW(parser.parse());
    const std::vector<LCompilers::CPreprocessorMacroOption> &options
        = parser.opts.compiler_options.c_preprocessor_macro_options;
    REQUIRE(options.size() == 6);
    const bool undefine[] = {false, true, true, false, true, false};
    const char *text[] = {"X", "X", "Y", "Y=2", "Z", "X"};
    for (size_t i = 0; i < options.size(); i++) {
        INFO(i);
        CHECK(options[i].undefine == undefine[i]);
        CHECK(options[i].text == text[i]);
    }
}

TEST_CASE("Emscripten settings accept attached and separated arguments")
{
    const char *argv[] = {"lfortran", "--target=wasm32-unknown-emscripten",
        "-sMODULARIZE", "-s", "EXPORT_ES6=1", "-sSTACK_SIZE=64mb",
        "-sEXPORTED_RUNTIME_METHODS=['ccall','cwrap']",
        "-sEXPORT_NAME=\"my module\"", "input.f90", "-o", "app.js"};
    LFortranCommandLineParser parser(sizeof(argv) / sizeof(argv[0]), argv);
    REQUIRE_NOTHROW(parser.parse());
    CHECK(parser.opts.arg_files == std::vector<std::string>{"input.f90"});
    CHECK(parser.opts.compiler_options.arg_o == "app.js");
    CHECK(parser.opts.emscripten_settings == std::vector<std::string>{
        "MODULARIZE", "EXPORT_ES6=1", "STACK_SIZE=64mb",
        "EXPORTED_RUNTIME_METHODS=['ccall','cwrap']", "EXPORT_NAME=\"my module\""});
}

TEST_CASE("Emscripten settings do not consume compile-only inputs")
{
    const char *argv[] = {"lfortran", "-c",
        "--target=wasm32-unknown-emscripten", "-s", "MODULARIZE", "input.f90"};
    LFortranCommandLineParser parser(sizeof(argv) / sizeof(argv[0]), argv);
    REQUIRE_NOTHROW(parser.parse());
    CHECK(parser.opts.arg_c);
    CHECK(parser.opts.arg_files == std::vector<std::string>{"input.f90"});
    CHECK(parser.opts.emscripten_settings == std::vector<std::string>{"MODULARIZE"});
}

TEST_CASE("Emscripten settings require an Emscripten LLVM target")
{
    const char *invalid[][4] = {
        {"lfortran", "-sMODULARIZE", "input.f90", "--static"},
        {"lfortran", "-sMODULARIZE", "--target=wasm32-wasi", "input.f90"},
        {"lfortran", "-sMODULARIZE", "--target=x86_64-pc-linux-gnu", "input.f90"},
        {"lfortran", "-sMODULARIZE", "--target=wasm32-unknown-emscripten", "--backend=c"},
        {"lfortran", "-sMODULARIZE", "--target=wasm32-unknown-emscripten", "--backend=wasm"}
    };
    for (const auto &argv : invalid) {
        LFortranCommandLineParser parser(4, argv);
        CHECK_THROWS_WITH_AS(parser.parse(),
            "error: -s settings require an LLVM-based backend and an emscripten target",
            LCompilers::LCompilersException);
    }
    const char *argv[] = {"lfortran", "--target=wasm32-unknown-emscripten",
        "--backend=mlir", "-sMODULARIZE"};
    LFortranCommandLineParser parser(4, argv);
    CHECK_NOTHROW(parser.parse());
}

TEST_CASE("Emscripten settings keep linker arguments separate")
{
    const char *argv[] = {"lfortran", "--target=wasm32-unknown-emscripten",
        "-sMODULARIZE", "-Wl,--export=main", "-s", "EXPORT_ES6",
        "--linker-arg=-sTEST", "input.f90"};
    LFortranCommandLineParser parser(sizeof(argv) / sizeof(argv[0]), argv);
    REQUIRE_NOTHROW(parser.parse());
    CHECK(parser.opts.linker_args ==
        std::vector<std::string>{"--export=main", "-sTEST"});
    CHECK(parser.opts.emscripten_settings ==
        std::vector<std::string>{"MODULARIZE", "EXPORT_ES6"});
    const char *missing[] = {"lfortran", "--target=wasm32-unknown-emscripten", "-s"};
    LFortranCommandLineParser missing_parser(3, missing);
    CHECK_THROWS_AS(missing_parser.parse(), CLI::ArgumentMismatch);
}

TEST_CASE("Emscripten settings reach the link command in order without shell splitting")
{
    std::vector<const char *> argv = {"lfortran", "--target=wasm32-unknown-emscripten",
        "-sMODULARIZE", "-s", "EXPORT_ES6", "-sSTACK_SIZE=64mb",
        "-sEXPORTED_RUNTIME_METHODS=['ccall','cwrap']",
        "-sEXPORT_NAME=\"my module\"", "-sSTACK_SIZE=96mb",
        "-sTEST=$HOME;`echo wrong`\\", "input.f90"};
    SUBCASE("normal") {}
    SUBCASE("fast") { argv.push_back("--fast"); }
    SUBCASE("Fortran 2023") { argv.push_back("--std=f23"); }
    LFortranCommandLineParser parser(argv.size(), argv.data());
    REQUIRE_NOTHROW(parser.parse());
    const std::string options = emscripten_link_options(parser.opts.emscripten_settings);
#if !defined(_WIN32) && !defined(__EMSCRIPTEN__)
    // Exercise the same shell decoding as the driver's system() call, without an SDK.
    FILE *pipe = popen(("printf '%s\\n'" + options).c_str(), "r");
    REQUIRE(pipe != nullptr);
    std::string output;
    char buffer[256];
    while (fgets(buffer, sizeof(buffer), pipe)) {
        output += buffer;
    }
    CHECK(pclose(pipe) == 0);
    CHECK(output ==
        "--target=wasm32-unknown-emscripten\n-sSTACK_SIZE=50mb\n-sINITIAL_MEMORY=256mb\n"
        "-sMODULARIZE\n-sEXPORT_ES6\n-sSTACK_SIZE=64mb\n"
        "-sEXPORTED_RUNTIME_METHODS=['ccall','cwrap']\n"
        "-sEXPORT_NAME=\"my module\"\n-sSTACK_SIZE=96mb\n-sTEST=$HOME;`echo wrong`\\\n");
#elif defined(_WIN32)
    CHECK(options.find("\"-sEXPORT_NAME=\\\"my module\\\"\"") != std::string::npos);
    CHECK(options.find("\"-sEXPORTED_RUNTIME_METHODS=['ccall','cwrap']\"") != std::string::npos);
#else
    CHECK(options.find(" '-sEXPORT_NAME=\"my module\"'") != std::string::npos);
#endif
}

namespace {

using LCompilers::LinkInput;
using LCompilers::CommandLineInterface::LFortranCommandLineOpts;

LFortranCommandLineOpts parse_ok(std::vector<const char *> argv)
{
    argv.insert(argv.begin(), "lfortran");
    LFortranCommandLineParser parser(argv.size(), argv.data());
    REQUIRE_NOTHROW(parser.parse());
    return parser.opts;
}

std::string parse_error(std::vector<const char *> argv)
{
    argv.insert(argv.begin(), "lfortran");
    LFortranCommandLineParser parser(argv.size(), argv.data());
    try {
        parser.parse();
    } catch (const LCompilers::LCompilersException &e) {
        return e.what();
    }
    return "";
}

}

TEST_CASE("Retired -W and -f spellings are rejected with their replacements")
{
    struct Case {
        const char *option;
        const char *message;
    };
    const Case cases[] = {
        {"-Wall", "error: unsupported option '-Wall'; use '--warnings' instead"},
        {"-Wextra", "error: unsupported option '-Wextra'; use "
            "'--warnings=extra' instead"},
        {"-Werror", "error: unsupported option '-Werror'; use "
            "'--warnings-as-errors' instead"},
        {"-Wno-error", "error: unsupported option '-Wno-error'; use "
            "'--no-warnings-as-errors' instead"},
        {"-Werror=implicit-save", "error: unsupported option "
            "'-Werror=implicit-save'; use "
            "'--warnings-as-errors=implicit-save' instead"},
        {"-Werror=unknown-flag", "error: unsupported option "
            "'-Werror=unknown-flag'; use '--warnings-as-errors=NAME' instead; "
            "see '--help=warnings' for the names"},
        {"-Wno-error=", "error: unsupported option '-Wno-error='; use "
            "'--no-warnings-as-errors=NAME' instead; see '--help=warnings' "
            "for the names"},
        {"-Wno-implicit-save", "error: unsupported option "
            "'-Wno-implicit-save'; use '--no-warnings=implicit-save' instead"},
        {"-Wimplicit-save", "error: unsupported option '-Wimplicit-save'; "
            "use '--warnings=implicit-save' instead"},
        {"-Wunused", "error: unsupported option '-Wunused'; see "
            "'--help=warnings' for the warning options and use "
            "'--linker-arg=ARG' for the linker"},
        {"-ffixed-line-length-80", "error: unsupported option "
            "'-ffixed-line-length-80'; use '--fixed-line-length=80' instead"},
        {"-ffixed-line-length-0", "error: unsupported option "
            "'-ffixed-line-length-0'; use '--fixed-line-length=none' instead"},
        {"-ffixed-line-length-none", "error: unsupported option "
            "'-ffixed-line-length-none'; use '--fixed-line-length=none' instead"},
        {"-fopenmp", "error: unsupported option '-fopenmp'"},
        {"--mcmodel=medium", "error: unsupported option '--mcmodel=medium'; "
            "use '--code-model=medium' instead"},
    };
    for (const auto &c : cases) {
        CAPTURE(c.option);
        CHECK(parse_error({c.option, "-c", "input.f90"}) == c.message);
    }
    CHECK(parse_error({"-W", "error=unknown-flag", "-c", "input.f90"})
        == "error: unsupported option '-W' with a separate argument");
    CHECK(parse_error({"-f", "PIC", "-c", "input.f90"})
        == "error: unsupported option '-f' with a separate argument");
    CHECK(parse_error({"-Wl", "-c", "input.f90"})
        == "error: missing linker arguments in '-Wl'; use "
            "'--linker-arg=ARG' for each argument");
}

TEST_CASE("Warning options select warnings by name or group")
{
    using LCompilers::WarningControl;
    using LCompilers::WarningControlKind;
    auto parser = parse_ok({"--warnings", "--no-warnings=extra",
        "--warnings-as-errors=implicit-save", "--no-warnings-as-errors",
        "--warnings=all", "-c", "input.f90"});
    const std::vector<WarningControl> &controls
        = parser.compiler_options.warning_controls;
    REQUIRE(controls.size() == 5);
    CHECK(controls[0].kind == WarningControlKind::Show);
    CHECK(controls[0].selector.empty());
    CHECK(controls[1].kind == WarningControlKind::Hide);
    CHECK(controls[1].selector == "extra");
    CHECK(controls[2].kind == WarningControlKind::Error);
    CHECK(controls[2].selector == "implicit-save");
    CHECK(controls[3].kind == WarningControlKind::NoError);
    CHECK(controls[3].selector.empty());
    CHECK(controls[4].selector == "all");
    CHECK(parser.arg_files == std::vector<std::string>{"input.f90"});

    // A global selector does not take the next argument
    auto separate = parse_ok({"--no-warnings", "input.f90"});
    CHECK(separate.arg_files == std::vector<std::string>{"input.f90"});
    REQUIRE(separate.compiler_options.warning_controls.size() == 1);
    CHECK(separate.compiler_options.warning_controls[0].kind
        == WarningControlKind::Hide);

    CHECK(parse_error({"--warnings=unused", "input.f90"})
        == "error: unknown warning 'unused' in '--warnings=unused'; see "
            "'--help=warnings'");
    CHECK(parse_error({"--no-warnings-as-errors=x", "input.f90"})
        == "error: unknown warning 'x' in '--no-warnings-as-errors=x'; see "
            "'--help=warnings'");
    CHECK(parse_error({"--warnings-as-errors=", "input.f90"})
        == "error: missing warning name in '--warnings-as-errors='; see "
            "'--help=warnings'");
}

TEST_CASE("The language server's arguments are in command line order")
{
    using LCompilers::WarningName;
    // The language server passes its flags and then the file
    for (bool shown : {false, true}) {
        std::vector<std::string> args = {"--warnings=implicit-save",
            "--no-warnings=implicit-save", "-DA", "-UA", "input.f90"};
        if (shown) std::swap(args[0], args[1]);
        LFortranCommandLineParser parser(args);
        REQUIRE_NOTHROW(parser.parse());
        CHECK(LCompilers::warning_enabled(
            parser.opts.compiler_options.warning_controls,
            WarningName::ImplicitSave, false) == shown);
        const auto &macros
            = parser.opts.compiler_options.c_preprocessor_macro_options;
        REQUIRE(macros.size() == 2);
        CHECK(!macros[0].undefine);
        CHECK(macros[1].undefine);
        CHECK(parser.opts.arg_files == std::vector<std::string>{"input.f90"});
    }
}

TEST_CASE("Temporary spellings warn by default or on request")
{
    const std::vector<const char *> warned = {"--march=native",
        "--mcpu=native", "--mtune=native",
        "--disable-implicit-argument-casting", "--disable-realloc-lhs-arrays",
        "-fdefault-real-8", "-fdefault-double-8", "--generate-object-code"};
    const std::vector<const char *> deferred = {"-fPIC", "-fPIE",
        "-Wl,-rpath,/opt/lib", "-fdefault-integer-8",
        "--disable-implicit-typing"};
    std::vector<const char *> all = warned;
    all.insert(all.end(), deferred.begin(), deferred.end());
    // Each old name is diagnosed once
    all.push_back("--march=x86-64");
    all.push_back("input.f90");

    auto by_default = parse_ok(all);
    REQUIRE(by_default.option_warnings.size() == warned.size());
    CHECK(by_default.option_warnings[0] == "warning: '--march=native' "
        "is deprecated; use '--arch=native' instead "
        "[--warnings=deprecated-option]");
    CHECK(by_default.option_warnings[6] == "warning: "
        "'-fdefault-double-8' is deprecated and has no effect; omit it "
        "(double precision already stays kind 8, even with "
        "'--default-real-kind=8') [--warnings=deprecated-option]");
    CHECK(by_default.option_warnings[7] == "warning: "
        "'--generate-object-code' is deprecated; use '--separate-compilation' "
        "instead [--warnings=deprecated-option]");

    std::vector<const char *> opted_in = all;
    opted_in.push_back("--warnings=deprecated-option");
    auto requested = parse_ok(opted_in);
    REQUIRE(requested.option_warnings.size()
        == warned.size() + deferred.size());
    CHECK(requested.option_warnings[10] == "warning: "
        "'-Wl,-rpath,/opt/lib' is deprecated; use '--linker-arg=-rpath "
        "--linker-arg=/opt/lib' instead [--warnings=deprecated-option]");
    CHECK(requested.option_warnings[12] == "warning: "
        "'--disable-implicit-typing' is deprecated; use "
        "'--no-implicit-typing' instead [--warnings=deprecated-option]");

    for (const char *hide : {"--no-warnings", "--no-warnings=deprecated-option",
            "--no-warnings=extra"}) {
        std::vector<const char *> hidden = all;
        hidden.push_back(hide);
        CHECK(parse_ok(hidden).option_warnings.empty());
    }
    // A name beats a group, and a group beats the global setting
    std::vector<const char *> specific = opted_in;
    specific.push_back("--no-warnings");
    specific.push_back("--no-warnings=extra");
    CHECK(parse_ok(specific).option_warnings.size()
        == warned.size() + deferred.size());

    std::vector<const char *> promoted = warned;
    promoted.push_back("--warnings-as-errors=deprecated-option");
    promoted.push_back("input.f90");
    std::string error = parse_error(promoted);
    CHECK(error.rfind("error: '--march=native' is deprecated; use "
        "'--arch=native' instead [--warnings-as-errors=deprecated-option]\n",
        0) == 0);
    // Deferred spellings stay accepted in warnings-as-errors builds
    CHECK(parse_ok({"-fPIC", "--warnings-as-errors", "input.f90"})
        .option_warnings.empty());

    // Option values and linker payloads are not options
    CHECK(parse_ok({"-o", "-fPIC", "-DNAME=-fPIC", "--cpp", "-c",
        "input.f90"}).option_warnings.empty());
    CHECK(parse_ok({"--linker-arg=-fPIC", "--linker-arg", "--march=native",
        "input.f90"}).option_warnings.empty());
}

TEST_CASE("Old and new spellings feed the same settings")
{
    auto kinds = parse_ok({"-fdefault-integer-8", "-fdefault-real-8",
        "input.f90"});
    auto new_kinds = parse_ok({"--default-integer-kind=8",
        "--default-real-kind", "8", "input.f90"});
    for (auto *p : {&kinds, &new_kinds}) {
        const auto &co = p->compiler_options;
        CHECK(co.po.default_integer_kind == 8);
        CHECK(co.po.default_real_kind == 8);
        CHECK(co.po.default_double_kind == 8);
        CHECK(co.descriptor_index_64);
        CHECK(co.po.descriptor_index_64);
    }
    // The last setting wins across spellings
    auto back = parse_ok({"-fdefault-integer-8", "--default-integer-kind=4",
        "input.f90"});
    CHECK(back.compiler_options.po.default_integer_kind == 4);
    CHECK(!back.compiler_options.descriptor_index_64);
    CHECK(parse_error({"--default-real-kind=16", "input.f90"})
        == "error: invalid value '16' in '--default-real-kind'; valid values "
            "are: 4, 8");

    auto target = parse_ok({"--march", "x86-64", "--cpu=haswell",
        "--mtune=generic", "--tune", "znver1", "input.f90"});
    CHECK(target.compiler_options.march == "x86-64");
    CHECK(target.compiler_options.mcpu == "haswell");
    CHECK(target.compiler_options.mtune == "znver1");
    CHECK(target.tune_values
        == std::vector<std::string>{"generic", "znver1"});
    CHECK(parse_error({"--arch=", "input.f90"})
        == "error: missing value in '--arch='");

    using LCompilers::RelocationModel;
    CHECK(parse_ok({"input.f90"}).compiler_options.relocation_model
        == RelocationModel::Default);
    CHECK(parse_ok({"-fPIC", "input.f90"}).compiler_options
        .relocation_model == RelocationModel::PIC);
    CHECK(parse_ok({"--pic", "-fPIE", "input.f90"}).compiler_options
        .relocation_model == RelocationModel::PIE);
    CHECK(parse_ok({"-fPIE", "--pic", "input.f90"}).compiler_options
        .relocation_model == RelocationModel::PIC);
    // A false value turns off only its own mode
    for (auto argv : std::vector<std::vector<const char *>>{
            {"--pie=false", "input.f90"}, {"--pie=0", "input.f90"},
            {"--pie", "--pie=false", "input.f90"},
            {"--pic", "--pic=no", "input.f90"}}) {
        CHECK(parse_ok(argv).compiler_options.relocation_model
            == RelocationModel::Default);
    }
    CHECK(parse_ok({"--pie", "--pic=false", "input.f90"}).compiler_options
        .relocation_model == RelocationModel::PIE);
    CHECK(parse_ok({"--pic", "--pie=false", "input.f90"}).compiler_options
        .relocation_model == RelocationModel::PIC);
    CHECK(parse_ok({"--pic", "--pie=true", "input.f90"}).compiler_options
        .relocation_model == RelocationModel::PIE);
    CHECK(parse_error({"--pie=", "input.f90"})
        == "error: missing value in '--pie='");
    CHECK(parse_error({"--pie", "--pic=", "input.f90"})
        == "error: missing value in '--pic='");

    // Explicit settings override the `--std` preset in either order
    for (auto argv : std::vector<std::vector<const char *>>{
            {"--std=f23", "--disable-implicit-typing", "input.f90"},
            {"--no-implicit-typing", "--std=f23", "input.f90"}}) {
        CHECK(!parse_ok(argv).compiler_options.implicit_typing);
    }
    CHECK(!parse_ok({"--disable-implicit-argument-casting", "--std=f23",
        "input.f90"}).compiler_options.implicit_argument_casting);
    CHECK(parse_ok({"--std=lf", "--implicit-typing", "input.f90"})
        .compiler_options.implicit_typing);
    CHECK(!parse_ok({"--realloc-lhs-arrays", "--disable-realloc-lhs-arrays",
        "input.f90"}).compiler_options.po.realloc_lhs_arrays);
    CHECK(parse_ok({"--no-realloc-lhs-arrays", "--realloc-lhs-arrays",
        "input.f90"}).compiler_options.po.realloc_lhs_arrays);
    CHECK(parse_ok({"--generate-object-code", "input.f90"})
        .compiler_options.separate_compilation);
}

TEST_CASE("Boolean options take the last explicit value across spellings")
{
    struct Pair {
        const char *canonical;
        const char *old;
        bool (*value)(const LFortranCommandLineOpts &);
    };
    const Pair pairs[] = {
        {"--no-implicit-typing", "--disable-implicit-typing",
            [](const LFortranCommandLineOpts &o) {
                return o.compiler_options.implicit_typing; }},
        {"--no-implicit-argument-casting", "--disable-implicit-argument-casting",
            [](const LFortranCommandLineOpts &o) {
                return o.compiler_options.implicit_argument_casting; }},
        {"--no-realloc-lhs-arrays", "--disable-realloc-lhs-arrays",
            [](const LFortranCommandLineOpts &o) {
                return o.compiler_options.po.realloc_lhs_arrays; }},
    };
    for (const Pair &p : pairs) {
        std::string canonical_false = std::string(p.canonical) + "=false";
        std::string old_false = std::string(p.old) + "=false";
        for (const char *first : {p.canonical, p.old}) {
            CAPTURE(first);
            // A final explicit false of the negative option allows it
            CHECK(p.value(parse_ok({"--std=f23", first,
                canonical_false.c_str(), "input.f90"})));
            CHECK(!p.value(parse_ok({"--std=f23",
                canonical_false.c_str(), first, "input.f90"})));
        }
        for (const std::string &first : {canonical_false, old_false}) {
            CAPTURE(first);
            CHECK(!p.value(parse_ok({"--std=f23",
                first.c_str(), p.canonical, "input.f90"})));
            CHECK(!p.value(parse_ok({"--std=f23",
                first.c_str(), p.old, "input.f90"})));
            CHECK(p.value(parse_ok({"--std=f23", p.old,
                first.c_str(), "input.f90"})));
        }
    }

    auto separate = [](std::vector<const char *> argv) {
        argv.push_back("input.f90");
        return parse_ok(argv).compiler_options.separate_compilation;
    };
    CHECK(!separate({"--generate-object-code", "--separate-compilation=false"}));
    CHECK(!separate({"--separate-compilation", "--generate-object-code=0"}));
    CHECK(!separate({"--separate-compilation", "--separate-compilation=no"}));
    CHECK(separate({"--separate-compilation=false", "--generate-object-code"}));
    CHECK(separate({"--generate-object-code=0", "--separate-compilation"}));
    // An explicit setting overrides the `--std=legacy` preset in either order
    CHECK(!separate({"--std=legacy", "--separate-compilation=false"}));
    CHECK(!separate({"--generate-object-code=false", "--std=legacy"}));
    CHECK(separate({"--std=legacy"}));

    // The replacement keeps an explicit value
    auto hint = parse_ok({"--warnings=deprecated-option",
        "--disable-implicit-typing=false", "--generate-object-code=0",
        "input.f90"});
    REQUIRE(hint.option_warnings.size() == 2);
    CHECK(hint.option_warnings[0] == "warning: "
        "'--disable-implicit-typing=false' is deprecated; use "
        "'--no-implicit-typing=false' instead [--warnings=deprecated-option]");
    CHECK(hint.option_warnings[1] == "warning: "
        "'--generate-object-code=0' is deprecated; use "
        "'--separate-compilation=0' instead [--warnings=deprecated-option]");
}

TEST_CASE("Explicit language settings override the --std preset in either order")
{
    using Options = LCompilers::CompilerOptions;
    struct Setting {
        const char *option;
        bool Options::*value;
        // The values of the `--std=f23` and `--std=legacy` presets
        bool f23;
        bool legacy;
    };
    const Setting settings[] = {
        {"--fixed-form", &Options::fixed_form, false, true},
        {"--implicit-interface", &Options::implicit_interface, true, true},
        {"--print-leading-space", &Options::print_leading_space, true, true},
        {"--logical-casting", &Options::logical_casting, false, false},
        {"--legacy-array-sections", &Options::legacy_array_sections,
            false, true},
    };
    for (const Setting &s : settings) {
        CAPTURE(s.option);
        CHECK(parse_ok({"--std=f23", "input.f90"}).compiler_options.*s.value
            == s.f23);
        CHECK(parse_ok({"--std=legacy", "input.f90"}).compiler_options
            .*s.value == s.legacy);
        for (const char *std : {"--std=lf", "--std=f23", "--std=legacy"}) {
            CAPTURE(std);
            for (bool explicit_value : {false, true}) {
                std::string option = std::string(s.option)
                    + (explicit_value ? "=true" : "=false");
                CHECK(parse_ok({std, option.c_str(), "input.f90"})
                    .compiler_options.*s.value == explicit_value);
                CHECK(parse_ok({option.c_str(), std, "input.f90"})
                    .compiler_options.*s.value == explicit_value);
            }
            CHECK(parse_ok({s.option, std, "input.f90"})
                .compiler_options.*s.value);
        }
    }
}

TEST_CASE("Every value of a boolean option is validated")
{
    for (const char *name : {"--implicit-typing", "--no-implicit-typing",
            "--disable-implicit-typing", "--implicit-argument-casting",
            "--no-implicit-argument-casting",
            "--disable-implicit-argument-casting", "--realloc-lhs-arrays",
            "--no-realloc-lhs-arrays", "--disable-realloc-lhs-arrays",
            "--style-suggestions", "--no-style-suggestions",
            "--separate-compilation", "--generate-object-code", "--pic",
            "--pie", "--fixed-form", "--fast"}) {
        CAPTURE(name);
        for (const char *value : {"bogus", "1junk", "0junk", "2"}) {
            std::string option = std::string(name) + "=" + value;
            std::string message = "error: invalid value '"
                + std::string(value) + "' in '" + option
                + "'; use true or false";
            CAPTURE(value);
            // Wherever it is, and whatever follows
            CHECK(parse_error({option.c_str(), "-c", "input.f90"}) == message);
            CHECK(parse_error({option.c_str(), name, "-c", "input.f90"})
                == message);
            CHECK(parse_error({name, option.c_str(), "-c", "input.f90"})
                == message);
        }
        std::string empty = std::string(name) + "=";
        CHECK(parse_error({empty.c_str(), name, "-c", "input.f90"})
            == "error: missing value in '" + empty + "'");
        for (const char *value : {"true", "false", "1", "0", "yes", "no",
                "on", "off", "TRUE", "False"}) {
            std::string option = std::string(name) + "=" + value;
            CAPTURE(value);
            parse_ok({option.c_str(), "-c", "input.f90"});
        }
    }
    using LCompilers::RelocationModel;
    CHECK(parse_ok({"--pie", "--pic=off", "input.f90"}).compiler_options
        .relocation_model == RelocationModel::PIE);
    CHECK(parse_ok({"--pie=yes", "input.f90"}).compiler_options
        .relocation_model == RelocationModel::PIE);
    // Options that take a string are not boolean
    CHECK(parse_ok({"--linker=gcc", "input.f90"}).linker == "gcc");
}

TEST_CASE("Linker inputs keep their command line order")
{
    auto parser = parse_ok({"-Wl,--whole-archive", "a.o", "-L", "lib",
        "-lprobe", "--linker-arg=--no-whole-archive", "b.o",
        "-Wl,-rpath,/opt/lib", "-o", "out"});
    using Kind = LinkInput::Kind;
    const std::vector<std::pair<Kind, std::string>> expected = {
        {Kind::LinkerArg, "--whole-archive"}, {Kind::File, "a.o"},
        {Kind::LibraryDir, "lib"}, {Kind::Library, "probe"},
        {Kind::LinkerArg, "--no-whole-archive"}, {Kind::File, "b.o"},
        {Kind::LinkerArg, "-rpath"}, {Kind::LinkerArg, "/opt/lib"}};
    REQUIRE(parser.link_inputs.size() == expected.size());
    for (size_t i = 0; i < expected.size(); i++) {
        CHECK(parser.link_inputs[i].kind == expected[i].first);
        CHECK(parser.link_inputs[i].value == expected[i].second);
    }
    CHECK(parse_error({"--linker-arg=", "a.o"})
        == "error: missing value in '--linker-arg='");

    // The operand of a linker option is the next linker argument, never a file
    auto rpath = parse_ok({"--linker-arg=-rpath", "--linker-arg=a.o", "b.o"});
    REQUIRE(rpath.link_inputs.size() == 3);
    CHECK(rpath.link_inputs[1].kind == Kind::LinkerArg);
    CHECK(rpath.link_inputs[2].kind == Kind::File);
    CHECK(parse_ok({"-Wl,-L", "--linker-arg=lib", "a.o"}).link_inputs.size()
        == 3);
    for (auto argv : std::vector<std::vector<const char *>>{
            {"--linker-arg=-rpath", "a.o"}, {"-Wl,-rpath", "a.o"},
            {"a.o", "-Wl,-rpath"}, {"--linker-arg=-rpath", "-lm", "a.o"}}) {
        CHECK(parse_error(argv) == "error: missing operand of linker option "
            "'-rpath'; pass it with another '--linker-arg'");
    }
    CHECK(parse_error({"--linker-arg=-L", "a.o"}) == "error: missing operand "
        "of linker option '-L'; pass it with another '--linker-arg'");
    CHECK(parse_error({"--linker-arg=--sysroot", "a.o"}) == "error: missing "
        "operand of linker option '--sysroot'; pass it with another "
        "'--linker-arg'");
    // A longer name follows one dash or two
    for (const char *option : {"--trace-symbol", "-trace-symbol", "-y",
            "--exclude-libs", "--init", "-init", "-Map", "--Map",
            "--rpath-link", "-dT"}) {
        std::string forwarded = std::string("--linker-arg=") + option;
        CAPTURE(option);
        CHECK(parse_error({forwarded.c_str(), "a.o"}) == "error: missing "
            "operand of linker option '" + std::string(option) + "'; pass "
            "it with another '--linker-arg'");
        CHECK(parse_ok({forwarded.c_str(), "--linker-arg=-pie", "a.o"})
            .link_inputs.size() == 3);
    }
    // GNU ld 2.46.1 options that LLD does not have, after `-Wl,` too
    for (const char *option : {"--fuse-ld", "--flto-partition",
            "--ctf-share-types", "--hash-size", "--max-cache-size",
            "-orphan-handling", "--out-implib"}) {
        CAPTURE(option);
        std::string message = "error: missing operand of linker option '"
            + std::string(option) + "'; pass it with another '--linker-arg'";
        std::string forwarded = std::string("--linker-arg=") + option;
        std::string wl = std::string("-Wl,") + option;
        CHECK(parse_error({forwarded.c_str(), "a.o"}) == message);
        CHECK(parse_error({wl.c_str(), "a.o"}) == message);
        CHECK(parse_error({"a.o", wl.c_str()}) == message);
        std::string wl_operand = wl + ",bfd";
        CHECK(parse_ok({wl_operand.c_str(), "a.o"}).link_inputs.size() == 3);
    }
    // Linkers differ in whether these take the next argument: GNU ld takes
    // `-format` for `-f ormat` and `-export-dynamic-symbol` for
    // `-e xport-dynamic-symbol`, as does LLD 11 for the latter, so the next
    // argument is an option in one linker and an operand in another
    for (const char *option : {"-format", "-export-dynamic-symbol",
            "-fuse-ld", "-out-implib", "-error-limit", "-hash-size"}) {
        CAPTURE(option);
        std::string message = "error: linkers differ in whether linker "
            "option '" + std::string(option) + "' takes an operand; write '-"
            + std::string(option) + "'";
        std::string wl = std::string("-Wl,") + option;
        std::string forwarded = std::string("--linker-arg=") + option;
        CHECK(parse_error({wl.c_str(), "a.o"}) == message);
        CHECK(parse_error({"a.o", forwarded.c_str()}) == message);
        std::string masked = wl + ",--trace-symbol";
        CHECK(parse_error({masked.c_str(), "a.o"}) == message);
        CHECK(parse_error({forwarded.c_str(), "--linker-arg=--trace-symbol",
            "a.o"}) == message);
        std::string complete = masked + ",probe";
        CHECK(parse_ok({complete.c_str(), "a.o"}).link_inputs.size() == 4);
        std::string operand = wl + ",x,--trace-symbol,probe";
        CHECK(parse_ok({operand.c_str(), "a.o"}).link_inputs.size() == 5);
    }
    for (const char *option : {"--format", "--export-dynamic-symbol"}) {
        CAPTURE(option);
        std::string wl = std::string("-Wl,") + option + ",--trace-symbol";
        CHECK(parse_ok({wl.c_str(), "a.o"}).link_inputs.size() == 3);
    }
    // GNU ld takes an abbreviation of a long name, after one dash or two
    struct Abbreviation {
        const char *option;
        const char *full;
    };
    for (const Abbreviation &a : std::vector<Abbreviation>{
            {"--trace-sym", "'--trace-symbol'"},
            {"-trace-sym", "'--trace-symbol'"}, {"--sonam", "'--soname'"},
            {"-ent", "'--entry'"}, {"--fuse", "'--fuse-ld'"},
            {"-j", "'--just-symbols'"}, {"--outp", "'--output'"},
            {"-ou", "'--out-implib'"}, {"--Ma", "'--Map'"},
            {"--rpat", "'--rpath' or '--rpath-link'"},
            {"-ex", "'--exclude-libs'"},
            {"--re", "'--remap-inputs', '--remap-inputs-file', "
                "'--require-defined' or '--retain-symbols-file'"}}) {
        CAPTURE(a.option);
        std::string message = "error: linker option '" + std::string(a.option)
            + "' may abbreviate " + a.full + ", which "
            + (std::string(a.full).find(" or ") == std::string::npos
                ? "takes" : "take") + " an operand; write the full name";
        std::string forwarded = std::string("--linker-arg=") + a.option;
        std::string wl = std::string("-Wl,") + a.option;
        CHECK(parse_error({forwarded.c_str(), "a.o"}) == message);
        CHECK(parse_error({wl.c_str(), "a.o"}) == message);
        CHECK(parse_error({"a.o", wl.c_str()}) == message);
        CHECK(parse_ok({forwarded.c_str(), "--linker-arg=x", "a.o"})
            .link_inputs.size() == 3);
    }
    // GNU ld need not take an abbreviation for an option with an operand, so
    // an option after it takes its own
    std::string un = "error: linker option '--un' may abbreviate "
        "'--undefined' or '--unresolved-symbols', which take an operand; "
        "write the full name";
    CHECK(parse_error({"-Wl,--un,--trace-symbol", "a.o"}) == un);
    CHECK(parse_error({"--linker-arg=--un", "--linker-arg=--trace-symbol",
        "a.o"}) == un);
    CHECK(parse_error({"-Wl,--trace-sym,-rpath", "a.o"}) == "error: linker "
        "option '--trace-sym' may abbreviate '--trace-symbol', which takes "
        "an operand; write the full name");
    CHECK(parse_ok({"-Wl,--un,--trace-symbol,probe", "a.o"}).link_inputs
        .size() == 4);
    CHECK(parse_error({"-Wl,--un,x,-rpath", "a.o"}) == un);
    CHECK(parse_error({"-Wl,--trace-symbol,--un,-rpath", "a.o"})
        == "error: missing operand of linker option '-rpath'; pass it with "
        "another '--linker-arg'");
    // Exact names and the arguments GNU ld does not take as an abbreviation
    for (const char *option : {"--trace", "-trace", "--export-dynamic",
            "--exp", "-exp", "--version", "-dy", "-flto", "-form", "-li",
            "-library-p", "-outp", "-of", "-Bstatic", "-lm", "-t", "-M",
            "--as-needed", "-zdefs"}) {
        CAPTURE(option);
        std::string wl = std::string("-Wl,") + option;
        CHECK(parse_error({wl.c_str(), "a.o"}) == "");
    }
    // `-output` is `-o utput`
    CHECK(parse_ok({"--linker-arg=-output", "a.o"}).link_inputs.size() == 2);
    // GNU ld takes the size of `-G` only if it is a number; otherwise `-G`
    // links a shared object and the next argument is not its operand
    for (auto argv : std::vector<std::vector<const char *>>{
            {"-Wl,-G", "a.o"}, {"a.o", "-Wl,-G"}, {"--linker-arg=-G", "a.o"},
            {"-Wl,-G,-pie", "a.o"}, {"-Wl,-G,8", "a.o"},
            {"-Wl,-G,0x10", "a.o"}}) {
        CAPTURE(argv[0]);
        CHECK(parse_error(argv) == "");
    }
    for (auto argv : std::vector<std::vector<const char *>>{
            {"-Wl,-G,-rpath", "a.o"}, {"-Wl,-G", "-Wl,-rpath", "a.o"},
            {"--linker-arg=-G", "--linker-arg=-rpath", "a.o"}}) {
        CAPTURE(argv[0]);
        CHECK(parse_error(argv) == "error: missing operand of linker option "
            "'-rpath'; pass it with another '--linker-arg'");
    }
    CHECK(parse_error({"-Wl,-G,8,-rpath", "a.o"}) == "error: missing operand "
        "of linker option '-rpath'; pass it with another '--linker-arg'");
    // Arguments after the linker's own `--` are not options
    CHECK(parse_ok({"--linker-arg=--", "--linker-arg=-rpath", "a.o"})
        .link_inputs.size() == 3);

    // `-Wl,` cannot express an empty argument
    for (const char *wl : {"-Wl,,", "-Wl,,--no-as-needed", "-Wl,-rpath,",
            "-Wl,a,,b"}) {
        CHECK(parse_error({wl, "a.o"}) == "error: empty linker argument in '"
            + std::string(wl) + "'; use '--linker-arg=ARG' for each argument");
    }
}

TEST_CASE("Input files are the arguments as given, in command line order")
{
    using Kind = LinkInput::Kind;
    // CLI11 would take `[a,b]` for the files `a` and `b`, and `[]` for none
    auto parser = parse_ok({"-Wl,--whole-archive", "[a,b]", "x.o",
        "--linker-arg=--no-whole-archive", "[c]", "--", "[]", "-o"});
    const std::vector<std::pair<Kind, std::string>> expected = {
        {Kind::LinkerArg, "--whole-archive"}, {Kind::File, "[a,b]"},
        {Kind::File, "x.o"}, {Kind::LinkerArg, "--no-whole-archive"},
        {Kind::File, "[c]"}, {Kind::File, "[]"}, {Kind::File, "-o"}};
    REQUIRE(parser.link_inputs.size() == expected.size());
    for (size_t i = 0; i < expected.size(); i++) {
        CHECK(parser.link_inputs[i].kind == expected[i].first);
        CHECK(parser.link_inputs[i].value == expected[i].second);
    }
    CHECK(parser.arg_files == std::vector<std::string>{"[a,b]", "x.o", "[c]",
        "[]", "-o"});
    CHECK(parse_ok({"--version", "--", "[]"}).arg_files
        == std::vector<std::string>{"[]"});
    // CLI11 takes an argument such as `-1.o` or `-.o` for a file, as it
    // does the rest `-1.o` of the cluster `-c1.o`
    auto literal = parse_ok({"-1.o", "-.o", "--", "[alias.o]"});
    CHECK(literal.arg_files == std::vector<std::string>{"-1.o", "-.o",
        "[alias.o]"});
    REQUIRE(literal.link_inputs.size() == 3);
    CHECK(literal.link_inputs[0].kind == Kind::File);
    CHECK(literal.link_inputs[0].value == "-1.o");
    CHECK(literal.link_inputs[2].value == "[alias.o]");
    auto cluster = parse_ok({"-c1.o", "[b.o]"});
    CHECK(cluster.arg_c);
    CHECK(cluster.arg_files == std::vector<std::string>{"-1.o", "[b.o]"});
}

TEST_CASE("A WebAssembly or MSVC link keeps the inputs in command line order")
{
    auto inputs = parse_ok({"-Wl,--export=f", "a.o", "-L", "lib", "-lm",
        "-Wl,--whole-archive", "libb.a", "--linker-arg=--no-whole-archive",
        "c.o", "-Wl,-z,stack-size=4096", "-o", "out"}).link_inputs;
    using LCompilers::quote_path;
    auto q = [](const std::string &s) { return " " + quote_path(s); };
    CHECK(LCompilers::driver_link_args(inputs, true)
        == q("a.o") + q("libb.a") + q("c.o"));
    CHECK(LCompilers::wasm_link_args(inputs, "rt/runtime.o")
        == q("-Wl,--export=f") + q("a.o") + q("-Llib") + q("-lm")
        + q("-Wl,--whole-archive") + q("libb.a") + q("-Wl,--no-whole-archive")
        + q("c.o") + q("-Wl,-z") + q("-Wl,stack-size=4096") + " rt/runtime.o");

    auto msvc = parse_ok({"--linker-arg=/DEBUG", "main.obj", "-Lwinlib",
        "-lthing", "-lother.lib", "-Wl,/OPT:REF", "helper.obj", "-o",
        "out.exe"}).link_inputs;
    auto m = [](const std::string &s) { return quote_path(s) + " "; };
    CHECK(LCompilers::msvc_link_args(msvc) == m("/DEBUG") + m("main.obj")
        + "/LIBPATH:" + m("winlib") + m("thing.lib") + m("other.lib")
        + m("/OPT:REF") + m("helper.obj"));
}

TEST_CASE("Option values and clustered short options end where CLI11 ends them")
{
    // The value of `-o` in a cluster is the next argument, whatever it is
    for (const char *output : {"--warnings=", "--cpu=", "--linker-arg=", "-f",
            "-W", "--"}) {
        auto opts = parse_ok({"-co", output, "input.f90"});
        CHECK(opts.arg_c);
        CHECK(opts.compiler_options.arg_o == output);
        CHECK(opts.arg_files == std::vector<std::string>{"input.f90"});
    }
    CHECK(parse_ok({"-c", "-o", "--warnings=", "input.f90"}).compiler_options.arg_o
        == "--warnings=");
    CHECK(parse_error({"-co", "--", "--warnings=", "input.f90"})
        == "error: missing warning name in '--warnings='; see '--help=warnings'");
    CHECK(parse_error({"-co", "kernel", "--warnings=", "input.f90"})
        == "error: missing warning name in '--warnings='; see '--help=warnings'");
    CHECK(parse_error({"-cf", "PIC", "input.f90"})
        == "error: unsupported option '-f' with a separate argument");
    CHECK(parse_error({"-cW", "l,-rpath,/opt", "input.f90"})
        == "error: unsupported option '-W' with a separate argument");
    // After `--` every argument is a file
    auto files = parse_ok({"-c", "--", "--warnings=", "-fPIC"});
    CHECK(files.arg_files == std::vector<std::string>{"--warnings=", "-fPIC"});
}

TEST_CASE("Compiler options after fmt or pywrap are validated")
{
    struct Case {
        std::vector<const char *> options;
        const char *message;
    };
    const Case cases[] = {
        {{"--warnings="}, "error: missing warning name in '--warnings='; "
            "see '--help=warnings'"},
        {{"--pic="}, "error: missing value in '--pic='"},
        {{"--fixed-line-length=", "72"},
            "error: missing value in '--fixed-line-length='"},
        {{"--fast=1junk"},
            "error: invalid value '1junk' in '--fast=1junk'; use true or false"},
        {{"-f", "PIC"},
            "error: unsupported option '-f' with a separate argument"},
        {{"--no-warnings={}"}, "error: unknown warning '{}' in "
            "'--no-warnings={}'; see '--help=warnings'"},
    };
    for (const char *subcommand : {"fmt", "pywrap"}) {
        for (const auto &c : cases) {
            CAPTURE(subcommand);
            CAPTURE(c.options[0]);
            std::vector<const char *> before = c.options;
            before.push_back(subcommand);
            before.push_back("input.f90");
            CHECK(parse_error(before) == c.message);
            std::vector<const char *> after = {subcommand};
            after.insert(after.end(), c.options.begin(), c.options.end());
            after.push_back("input.f90");
            CHECK(parse_error(after) == c.message);
        }
    }
    // The options of the subcommand and their values are not compiler options
    auto fmt = parse_ok({"fmt", "-i", "--spaces", "2", "input.f90"});
    CHECK(fmt.arg_fmt_inplace);
    CHECK(fmt.arg_fmt_file == "input.f90");
    CHECK(parse_ok({"pywrap", "--array-order", "--warnings=", "input.f90"})
        .arg_pywrap_array_order == "--warnings=");
    auto fixed = parse_ok({"fmt", "--fixed-form", "-i", "input.f90"});
    CHECK(fixed.compiler_options.fixed_form);
    CHECK(parse_ok({"kernel", "-f", "--warnings="}).arg_kernel_f
        == "--warnings=");
    CHECK(parse_ok({"fmt", "--", "--warnings="}).arg_fmt_file
        == "--warnings=");
}

TEST_CASE("A subcommand rejects the arguments after `--` that follows its file")
{
    for (const char *subcommand : {"fmt", "pywrap", "mod"}) {
        // Parsing a help option prints the help and exits the process, so
        // test_warning_controls_output.py checks those
        for (const char *word : {"--no-warnings", "--warnings=",
                "-fdefault-real-8", "--pic=", "other.f90"}) {
            CAPTURE(subcommand);
            CAPTURE(word);
            std::vector<const char *> argv = {"lfortran", subcommand,
                "input.f90", "--", word};
            LFortranCommandLineParser parser(argv.size(), argv.data());
            CHECK_THROWS_AS(parser.parse(), CLI::ExtrasError);
        }
    }
    // CLI11 takes `-1.f90` for the file of the subcommand
    for (const char *subcommand : {"fmt", "pywrap", "mod"}) {
        CAPTURE(subcommand);
        std::vector<const char *> argv = {"lfortran", subcommand, "-1.f90",
            "--", "--no-warnings"};
        LFortranCommandLineParser parser(argv.size(), argv.data());
        CHECK_THROWS_AS(parser.parse(), CLI::ExtrasError);
    }
    CHECK(parse_ok({"fmt", "-1.f90"}).arg_fmt_file == "-1.f90");
    // `--` before the file or at the end leaves the file to the subcommand
    CHECK(parse_ok({"fmt", "--", "-input.f90"}).arg_fmt_file == "-input.f90");
    CHECK(parse_ok({"fmt", "input.f90", "--"}).arg_fmt_file == "input.f90");
    CHECK(parse_ok({"fmt", "-i", "--", "input.f90"}).arg_fmt_inplace);
}

TEST_CASE("Compiler options after a subcommand's `++` are validated")
{
    // CLI11 returns to the main command at a `++` in place of an option
    for (const char *option : {"--no-warnings=", "--no-warnings={}",
            "--no-warnings-as-errors=", "--no-warnings-as-errors={}",
            "--fast=1junk", "--pic="}) {
        CAPTURE(option);
        std::string message = parse_error({option, "-c", "input.f90"});
        CHECK(message != "");
        CHECK(parse_error({"mod", "--show-asr", "input.mod", "++", option})
            == message);
        CHECK(parse_error({"fmt", "input.f90", "++", option}) == message);
    }
    auto mod = parse_ok({"mod", "input.mod", "++", "--no-color",
        "--no-warnings=deprecated-option"});
    CHECK(mod.arg_mod_file == "input.mod");
    CHECK(mod.arg_no_color);
    // After `--`, or as a file of the main command, `++` is a file
    CHECK(parse_ok({"fmt", "--", "++"}).arg_fmt_file == "++");
    CHECK(parse_ok({"-c", "++"}).arg_files == std::vector<std::string>{"++"});
}

TEST_CASE("CLI11's empty value {} is not a warning selector")
{
    for (const char *name : {"--warnings", "--no-warnings",
            "--warnings-as-errors", "--no-warnings-as-errors"}) {
        std::string option = std::string(name) + "={}";
        CAPTURE(option);
        CHECK(parse_error({option.c_str(), "-c", "input.f90"})
            == "error: unknown warning '{}' in '" + option
                + "'; see '--help=warnings'");
    }
}

TEST_CASE("-O takes exactly one level from 1 to 3")
{
    for (const char *level : {"1", "2", "3"}) {
        std::string attached = std::string("-O") + level;
        auto a = parse_ok({attached.c_str(), "-c", "input.f90"});
        auto b = parse_ok({"-O", level, "-c", "input.f90"});
        CHECK(a.O_flags == std::vector<std::string>{level});
        CHECK(b.O_flags == a.O_flags);
        CHECK(b.arg_files == std::vector<std::string>{"input.f90"});
    }
    for (auto argv : std::vector<std::vector<const char *>>{
            {"-c", "-O"}, {"-c", "-O", "input.f90"}, {"-c", "-Oinput.f90"},
            {"-O0", "input.f90"}, {"-O4", "input.f90"},
            {"-Obad", "-O3", "input.f90"}}) {
        argv.insert(argv.begin(), "lfortran");
        LFortranCommandLineParser parser(argv.size(), argv.data());
        CHECK_THROWS_AS(parser.parse(), CLI::ParseError);
    }
}

TEST_CASE("--code-model option")
{
    {
        const char *argv[] = {"lfortran", "input.f90"};
        LFortranCommandLineParser parser(2, argv);
        REQUIRE_NOTHROW(parser.parse());
        CHECK(parser.opts.compiler_options.code_model
            == LCompilers::CodeModel::Default);
    }

    struct Case {
        const char *flag;
        LCompilers::CodeModel expected;
    };
    const Case cases[] = {
        {"--code-model=tiny", LCompilers::CodeModel::Tiny},
        {"--code-model=small", LCompilers::CodeModel::Small},
        {"--code-model=kernel", LCompilers::CodeModel::Kernel},
        {"--code-model=medium", LCompilers::CodeModel::Medium},
        {"--code-model=large", LCompilers::CodeModel::Large},
    };
    for (const auto &c : cases) {
        const char *argv[] = {"lfortran", "-c", c.flag, "input.f90"};
        LFortranCommandLineParser parser(4, argv);
        REQUIRE_NOTHROW(parser.parse());
        CHECK(parser.opts.arg_c);
        CHECK(parser.opts.arg_files == std::vector<std::string>{"input.f90"});
        CHECK(parser.opts.compiler_options.code_model == c.expected);
    }

    {
        const char *argv[] = {"lfortran", "--code-model", "medium", "input.f90"};
        LFortranCommandLineParser parser(4, argv);
        REQUIRE_NOTHROW(parser.parse());
        CHECK(parser.opts.compiler_options.code_model
            == LCompilers::CodeModel::Medium);
    }

    {
        const char *argv[] = {"lfortran", "--code-model=small",
            "--code-model=medium", "input.f90"};
        LFortranCommandLineParser parser(4, argv);
        REQUIRE_NOTHROW(parser.parse());
        CHECK(parser.opts.compiler_options.code_model
            == LCompilers::CodeModel::Medium);
    }

    {
        const char *argv[] = {"lfortran", "--code-model=medium",
            "--code-model=small", "input.f90"};
        LFortranCommandLineParser parser(4, argv);
        REQUIRE_NOTHROW(parser.parse());
        CHECK(parser.opts.compiler_options.code_model
            == LCompilers::CodeModel::Small);
        // Every value is kept so that the driver validates each of them
        CHECK(parser.opts.code_model_values == std::vector<LCompilers::CodeModel>{
            LCompilers::CodeModel::Medium, LCompilers::CodeModel::Small});
    }

    {
        const char *argv[] = {"lfortran", "--code-model=invalid", "input.f90"};
        LFortranCommandLineParser parser(3, argv);
        CHECK_THROWS_WITH_AS(parser.parse(),
            "unsupported code model 'invalid'; valid values are: tiny, small, "
            "kernel, medium, large",
            LCompilers::LCompilersException);
    }

    {
        const char *argv[] = {"lfortran", "--code-model", "", "input.f90"};
        LFortranCommandLineParser parser(4, argv);
        CHECK_THROWS_WITH_AS(parser.parse(),
            "missing code model value in `--code-model`; valid values are: "
            "tiny, small, kernel, medium, large",
            LCompilers::LCompilersException);
    }

    {
        const char *argv[] = {"lfortran", "-mcmodel=small", "input.f90"};
        LFortranCommandLineParser parser(3, argv);
        CHECK_THROWS_AS(parser.parse(), CLI::ExtrasError);
    }

    {
        const char *argv[] = {"lfortran", "--backend=c", "--code-model=small",
            "input.f90"};
        LFortranCommandLineParser parser(4, argv);
        CHECK_THROWS_WITH_AS(parser.parse(),
            "`--code-model` requires an LLVM-based backend",
            LCompilers::LCompilersException);
    }
}
