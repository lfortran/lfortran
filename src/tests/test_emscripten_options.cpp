#include <tests/doctest.h>
#include <bin/lfortran_command_line_parser.h>
#include <bin/emscripten_link_options.h>
#include <libasr/diagnostics.h>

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

TEST_CASE("Emscripten settings keep generic linker flags separate")
{
    const char *argv[] = {"lfortran", "--target=wasm32-unknown-emscripten",
        "-sMODULARIZE", "-Wl,--export=main", "-s", "EXPORT_ES6", "-W-sTEST",
        "input.f90"};
    LFortranCommandLineParser parser(sizeof(argv) / sizeof(argv[0]), argv);
    REQUIRE_NOTHROW(parser.parse());
    CHECK(parser.opts.linker_flags ==
        std::vector<std::string>{"l,--export=main", "-sTEST"});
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

TEST_CASE("Unknown -Werror= and -Wno-error= warning names are rejected")
{
    for (const char *mode : {static_cast<const char *>(nullptr), "--fast", "--std=f23"}) {
        std::vector<const char *> argv = {
            "lfortran", "-Werror=unknown-flag", "-c", "input.f90", "-o", "input.o"};
        if (mode != nullptr) {
            argv.push_back(mode);
        }
        LFortranCommandLineParser parser(argv.size(), argv.data());
        CHECK_THROWS_WITH_AS(parser.parse(),
            "error: unknown warning option '-Wunknown-flag' in '-Werror=unknown-flag'",
            LCompilers::LCompilersException);
    }

    const char *empty_werror[] = {
        "lfortran", "-Werror=", "-c", "input.f90", "-o", "input.o"};
    LFortranCommandLineParser empty_werror_parser(6, empty_werror);
    CHECK_THROWS_WITH_AS(empty_werror_parser.parse(),
        "error: missing warning name in '-Werror='",
        LCompilers::LCompilersException);

    const char *unknown_wno_error[] = {
        "lfortran", "-Wno-error=unknown-flag", "-c", "input.f90", "-o", "input.o"};
    LFortranCommandLineParser wno_error_parser(6, unknown_wno_error);
    CHECK_THROWS_WITH_AS(wno_error_parser.parse(),
        "error: unknown warning option '-Wunknown-flag' in '-Wno-error=unknown-flag'",
        LCompilers::LCompilersException);

    const char *empty_wno_error[] = {
        "lfortran", "-Wno-error=", "-c", "input.f90", "-o", "input.o"};
    LFortranCommandLineParser empty_wno_error_parser(6, empty_wno_error);
    CHECK_THROWS_WITH_AS(empty_wno_error_parser.parse(),
        "error: missing warning name in '-Wno-error='",
        LCompilers::LCompilersException);

    const char *separated_werror[] = {
        "lfortran", "-W", "error=unknown-flag", "-c", "input.f90"};
    LFortranCommandLineParser separated_parser(5, separated_werror);
    CHECK_THROWS_WITH_AS(separated_parser.parse(),
        "error: unknown warning option '-Wunknown-flag' in '-Werror=unknown-flag'",
        LCompilers::LCompilersException);

    const char *mixed_with_linker[] = {
        "lfortran", "-Wl,-rpath,/tmp", "-Werror=unknown-flag", "input.f90"};
    LFortranCommandLineParser mixed_parser(4, mixed_with_linker);
    CHECK_THROWS_WITH_AS(mixed_parser.parse(),
        "error: unknown warning option '-Wunknown-flag' in '-Werror=unknown-flag'",
        LCompilers::LCompilersException);

    const char *valid[] = {
        "lfortran", "-Wl,-rpath,/tmp", "-Wl,--as-needed",
        "-Wall", "-Wextra", "-Wno-unused", "-Werror", "-Wno-error",
        "-c", "input.f90"};
    LFortranCommandLineParser valid_parser(
        sizeof(valid) / sizeof(valid[0]), valid);
    REQUIRE_NOTHROW(valid_parser.parse());
    CHECK(valid_parser.opts.linker_flags == std::vector<std::string>{
        "l,-rpath,/tmp", "l,--as-needed",
        "all", "extra", "no-unused", "error", "no-error"});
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

    // Linker arguments and files stay in command line order
    auto rpath = parse_ok({"--linker-arg=-rpath", "--linker-arg=a.o", "b.o"});
    REQUIRE(rpath.link_inputs.size() == 3);
    CHECK(rpath.link_inputs[0].kind == Kind::LinkerArg);
    CHECK(rpath.link_inputs[1].kind == Kind::LinkerArg);
    CHECK(rpath.link_inputs[2].kind == Kind::File);
    CHECK(parse_ok({"-Wl,-L", "--linker-arg=lib", "a.o"}).link_inputs.size()
        == 3);

    // `-Wl` / `-Wl,` must supply non-empty arguments
    for (const char *wl : {"-Wl", "-Wl,"}) {
        CHECK(parse_error({wl, "a.o"}) == "error: missing linker arguments in '"
            + std::string(wl) + "'; use '--linker-arg=ARG' for each argument");
    }

    // `-Wl,` cannot express an empty argument
    for (const char *wl : {"-Wl,,", "-Wl,,--no-as-needed", "-Wl,-rpath,",
            "-Wl,a,,b"}) {
        CHECK(parse_error({wl, "a.o"}) == "error: empty linker argument in '"
            + std::string(wl) + "'; use '--linker-arg=ARG' for each argument");
    }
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

TEST_CASE("--mcmodel option")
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
        {"--mcmodel=tiny", LCompilers::CodeModel::Tiny},
        {"--mcmodel=small", LCompilers::CodeModel::Small},
        {"--mcmodel=kernel", LCompilers::CodeModel::Kernel},
        {"--mcmodel=medium", LCompilers::CodeModel::Medium},
        {"--mcmodel=large", LCompilers::CodeModel::Large},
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
        const char *argv[] = {"lfortran", "--mcmodel", "medium", "input.f90"};
        LFortranCommandLineParser parser(4, argv);
        REQUIRE_NOTHROW(parser.parse());
        CHECK(parser.opts.compiler_options.code_model
            == LCompilers::CodeModel::Medium);
    }

    {
        const char *argv[] = {"lfortran", "--mcmodel=small", "--mcmodel=medium",
            "input.f90"};
        LFortranCommandLineParser parser(4, argv);
        REQUIRE_NOTHROW(parser.parse());
        CHECK(parser.opts.compiler_options.code_model
            == LCompilers::CodeModel::Medium);
    }

    {
        const char *argv[] = {"lfortran", "--mcmodel=medium", "--mcmodel=small",
            "input.f90"};
        LFortranCommandLineParser parser(4, argv);
        REQUIRE_NOTHROW(parser.parse());
        CHECK(parser.opts.compiler_options.code_model
            == LCompilers::CodeModel::Small);
    }

    {
        const char *argv[] = {"lfortran", "--mcmodel=invalid", "input.f90"};
        LFortranCommandLineParser parser(3, argv);
        CHECK_THROWS_WITH_AS(parser.parse(),
            "unsupported code model 'invalid'; valid values are: tiny, small, "
            "kernel, medium, large",
            LCompilers::LCompilersException);
    }

    {
        const char *argv[] = {"lfortran", "--mcmodel", "", "input.f90"};
        LFortranCommandLineParser parser(4, argv);
        CHECK_THROWS_WITH_AS(parser.parse(),
            "missing code model value in `--mcmodel`; valid values are: tiny, "
            "small, kernel, medium, large",
            LCompilers::LCompilersException);
    }

    {
        const char *argv[] = {"lfortran", "-mcmodel=small", "input.f90"};
        LFortranCommandLineParser parser(3, argv);
        CHECK_THROWS_AS(parser.parse(), CLI::ExtrasError);
    }

    {
        const char *argv[] = {"lfortran", "--backend=c", "--mcmodel=small",
            "input.f90"};
        LFortranCommandLineParser parser(4, argv);
        CHECK_THROWS_WITH_AS(parser.parse(),
            "`--mcmodel` requires an LLVM-based backend",
            LCompilers::LCompilersException);
    }
}

TEST_CASE("--pic, --pie, -fPIC, and -fPIE select the relocation model")
{
    using LCompilers::RelocationModel;
    auto parse_reloc = [](std::vector<const char *> args) {
        std::vector<const char *> argv = {"lfortran"};
        argv.insert(argv.end(), args.begin(), args.end());
        LFortranCommandLineParser parser(static_cast<int>(argv.size()), argv.data());
        REQUIRE_NOTHROW(parser.parse());
        return parser.opts.compiler_options.relocation_model;
    };

    CHECK(parse_reloc({"input.f90"}) == RelocationModel::Default);
    CHECK(parse_reloc({"--pic", "input.f90"}) == RelocationModel::PIC);
    CHECK(parse_reloc({"--pie", "input.f90"}) == RelocationModel::PIE);
    CHECK(parse_reloc({"-fPIC", "input.f90"}) == RelocationModel::PIC);
    CHECK(parse_reloc({"-fPIE", "input.f90"}) == RelocationModel::PIE);

    // Last-wins semantics across --pic, --pie, -fPIC, and -fPIE
    CHECK(parse_reloc({"--pic", "--pie", "input.f90"}) == RelocationModel::PIE);
    CHECK(parse_reloc({"--pie", "--pic", "input.f90"}) == RelocationModel::PIC);
    CHECK(parse_reloc({"--pic", "-fPIE", "input.f90"}) == RelocationModel::PIE);
    CHECK(parse_reloc({"-fPIE", "--pic", "input.f90"}) == RelocationModel::PIC);
    CHECK(parse_reloc({"-fPIC", "-fPIE", "input.f90"}) == RelocationModel::PIE);
    CHECK(parse_reloc({"-fPIE", "-fPIC", "input.f90"}) == RelocationModel::PIC);
    CHECK(parse_reloc({"-fPIC", "--pie", "-fdefault-integer-8", "input.f90"})
        == RelocationModel::PIE);

    // Explicit boolean false values disable the corresponding flag
    CHECK(parse_reloc({"--pie=false", "input.f90"}) == RelocationModel::Default);
    CHECK(parse_reloc({"--pie=0", "input.f90"}) == RelocationModel::Default);
    CHECK(parse_reloc({"--pie", "--pie=false", "input.f90"}) == RelocationModel::Default);
    CHECK(parse_reloc({"--pic", "--pic=no", "input.f90"}) == RelocationModel::Default);
    CHECK(parse_reloc({"--pie", "--pic=false", "input.f90"}) == RelocationModel::PIE);
    CHECK(parse_reloc({"--pic", "--pie=false", "input.f90"}) == RelocationModel::PIC);
    CHECK(parse_reloc({"--pic", "--pie=true", "input.f90"}) == RelocationModel::PIE);
}

TEST_CASE("Warning control precedence and option suffixes")
{
    using LCompilers::WarningControl;
    using LCompilers::WarningControlKind;
    using LCompilers::WarningName;
    using LCompilers::warning_enabled;
    using LCompilers::warning_is_error;
    using LCompilers::warning_option_suffix;

    // Empty controls follow default_enabled and never promote to error.
    const std::vector<WarningControl> empty;
    CHECK(warning_enabled(empty, WarningName::Unnamed, true));
    CHECK(!warning_enabled(empty, WarningName::Unnamed, false));
    CHECK(warning_enabled(empty, WarningName::ImplicitSave, true));
    CHECK(!warning_enabled(empty, WarningName::ImplicitSave, false));
    CHECK(warning_enabled(empty, WarningName::DeprecatedOption, true));
    CHECK(!warning_enabled(empty, WarningName::DeprecatedOption, false));
    CHECK(!warning_is_error(empty, WarningName::Unnamed));
    CHECK(!warning_is_error(empty, WarningName::ImplicitSave));
    CHECK(!warning_is_error(empty, WarningName::DeprecatedOption));

    // Global --warnings restores default_enabled; --no-warnings hides all.
    const std::vector<WarningControl> global_show = {
        {WarningControlKind::Show, ""},
    };
    CHECK(warning_enabled(global_show, WarningName::DeprecatedOption, true));
    CHECK(!warning_enabled(global_show, WarningName::DeprecatedOption, false));

    const std::vector<WarningControl> global_hide_then_show = {
        {WarningControlKind::Hide, ""},
        {WarningControlKind::Show, ""},
    };
    CHECK(warning_enabled(global_hide_then_show, WarningName::ImplicitSave, true));
    CHECK(!warning_enabled(global_hide_then_show, WarningName::DeprecatedOption, false));

    // Group overrides global regardless of order, and enables default_enabled=false.
    const std::vector<WarningControl> group_vs_global = {
        {WarningControlKind::Show, "all"},
        {WarningControlKind::Hide, ""},
    };
    CHECK(warning_enabled(group_vs_global, WarningName::Unnamed, true));
    CHECK(warning_enabled(group_vs_global, WarningName::ImplicitSave, false));
    CHECK(warning_enabled(group_vs_global, WarningName::DeprecatedOption, false));

    const std::vector<WarningControl> extra_only = {
        {WarningControlKind::Hide, ""},
        {WarningControlKind::Show, "extra"},
    };
    CHECK(!warning_enabled(extra_only, WarningName::Unnamed, true));
    CHECK(!warning_enabled(extra_only, WarningName::ImplicitSave, true));
    CHECK(warning_enabled(extra_only, WarningName::DeprecatedOption, false));

    // Same-specificity groups follow last-one-wins.
    const std::vector<WarningControl> all_then_no_extra = {
        {WarningControlKind::Show, "all"},
        {WarningControlKind::Hide, "extra"},
    };
    CHECK(warning_enabled(all_then_no_extra, WarningName::ImplicitSave, true));
    CHECK(!warning_enabled(all_then_no_extra, WarningName::DeprecatedOption, true));

    // Specific selector overrides both global and group regardless of order.
    const std::vector<WarningControl> specific_vs_group = {
        {WarningControlKind::Hide, "implicit-save"},
        {WarningControlKind::Show, "all"},
        {WarningControlKind::Show, ""},
    };
    CHECK(!warning_enabled(specific_vs_group, WarningName::ImplicitSave, true));
    CHECK(warning_enabled(specific_vs_group, WarningName::DeprecatedOption, false));

    const std::vector<WarningControl> specific_show_vs_hide = {
        {WarningControlKind::Show, "deprecated-option"},
        {WarningControlKind::Hide, "extra"},
        {WarningControlKind::Hide, ""},
    };
    CHECK(warning_enabled(specific_show_vs_hide, WarningName::DeprecatedOption, false));

    // Same-specificity selector follows last-one-wins.
    const std::vector<WarningControl> specific_flip = {
        {WarningControlKind::Hide, "implicit-save"},
        {WarningControlKind::Show, "implicit-save"},
    };
    CHECK(warning_enabled(specific_flip, WarningName::ImplicitSave, false));

    // warning_is_error precedence: selector (3) > group (2) > global (1).
    const std::vector<WarningControl> error_precedence = {
        {WarningControlKind::NoError, "deprecated-option"},
        {WarningControlKind::Error, "extra"},
        {WarningControlKind::NoError, "all"},
        {WarningControlKind::Error, ""},
    };
    CHECK(!warning_is_error(error_precedence, WarningName::DeprecatedOption));
    CHECK(!warning_is_error(error_precedence, WarningName::ImplicitSave));
    CHECK(!warning_is_error(error_precedence, WarningName::Unnamed));

    const std::vector<WarningControl> error_group_over_global = {
        {WarningControlKind::Error, "extra"},
        {WarningControlKind::NoError, ""},
    };
    CHECK(warning_is_error(error_group_over_global, WarningName::DeprecatedOption));
    CHECK(!warning_is_error(error_group_over_global, WarningName::ImplicitSave));

    const std::vector<WarningControl> error_selector_over_group = {
        {WarningControlKind::Error, "implicit-save"},
        {WarningControlKind::NoError, "all"},
    };
    CHECK(warning_is_error(error_selector_over_group, WarningName::ImplicitSave));
    CHECK(!warning_is_error(error_selector_over_group, WarningName::DeprecatedOption));

    // is_warning_selector and unknown selector handling.
    CHECK(LCompilers::is_warning_selector("implicit-save"));
    CHECK(LCompilers::is_warning_selector("deprecated-option"));
    CHECK(LCompilers::is_warning_selector("all"));
    CHECK(LCompilers::is_warning_selector("extra"));
    CHECK(!LCompilers::is_warning_selector(""));
    CHECK(!LCompilers::is_warning_selector("unknown-warning"));
    const std::vector<WarningControl> unknown_only = {
        {WarningControlKind::Hide, "unknown-warning"},
        {WarningControlKind::Error, "unknown-warning"},
    };
    CHECK(warning_enabled(unknown_only, WarningName::ImplicitSave, true));
    CHECK(!warning_is_error(unknown_only, WarningName::ImplicitSave));

    // warning_option_suffix for named and unnamed warnings.
    CHECK(warning_option_suffix(WarningName::Unnamed, false) == "");
    CHECK(warning_option_suffix(WarningName::Unnamed, true)
        == " [--warnings-as-errors]");
    CHECK(warning_option_suffix(WarningName::ImplicitSave, false)
        == " [--warnings=implicit-save]");
    CHECK(warning_option_suffix(WarningName::ImplicitSave, true)
        == " [--warnings-as-errors=implicit-save]");
    CHECK(warning_option_suffix(WarningName::DeprecatedOption, false)
        == " [--warnings=deprecated-option]");
    CHECK(warning_option_suffix(WarningName::DeprecatedOption, true)
        == " [--warnings-as-errors=deprecated-option]");
}

TEST_CASE("Diagnostics::apply_warning_controls suppresses, promotes, and is idempotent")
{
    using LCompilers::WarningControl;
    using LCompilers::WarningControlKind;
    using LCompilers::WarningName;
    using LCompilers::diag::Diagnostic;
    using LCompilers::diag::Diagnostics;
    using LCompilers::diag::Level;
    using LCompilers::diag::Stage;

    Diagnostics diags;
    LCompilers::Location loc{};
    diags.semantic_warning_label("implicit save", {loc}, "here", WarningName::ImplicitSave);
    Diagnostic w_dep("old option", Level::Warning, Stage::Semantic);
    w_dep.warning_name = WarningName::DeprecatedOption;
    diags.add(w_dep);
    Diagnostic w_opt_in("opt-in warning", Level::Warning, Stage::Semantic);
    w_opt_in.warning_name = WarningName::DeprecatedOption;
    w_opt_in.default_enabled = false;
    diags.add(w_opt_in);
    Diagnostic w_keep("kept warning", Level::Warning, Stage::Semantic);
    w_keep.warning_name = WarningName::Unnamed;
    diags.add(w_keep);
    diags.add(Diagnostic("style hint", Level::Style, Stage::Semantic));

    const std::vector<WarningControl> controls = {
        {WarningControlKind::Hide, "deprecated-option"},
        {WarningControlKind::Error, "implicit-save"},
    };
    CHECK(diags.apply_warning_controls(controls) == 1);
    REQUIRE(diags.diagnostics.size() == 3);
    CHECK(diags.diagnostics[0].level == Level::Error);
    CHECK(diags.diagnostics[0].message == "implicit save [--warnings-as-errors=implicit-save]");
    CHECK(diags.diagnostics[1].level == Level::Warning);
    CHECK(diags.diagnostics[1].message == "kept warning");
    CHECK(diags.diagnostics[2].level == Level::Style);
    CHECK(diags.diagnostics[2].message == "style hint");

    // Re-applying controls (even stricter ones) is a no-op because
    // controls_applied is set on surviving Level::Warning diagnostics.
    const std::vector<WarningControl> strict = {
        {WarningControlKind::Error, ""},
    };
    CHECK(diags.apply_warning_controls(strict) == 0);
    CHECK(diags.diagnostics[0].message == "implicit save [--warnings-as-errors=implicit-save]");
    CHECK(diags.diagnostics[1].level == Level::Warning);
    CHECK(diags.diagnostics[1].message == "kept warning");

    // default_enabled = false is suppressed under empty controls.
    Diagnostics diags_default_off;
    diags_default_off.add(w_opt_in);
    CHECK(diags_default_off.apply_warning_controls({}) == 0);
    CHECK(diags_default_off.diagnostics.empty());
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

TEST_CASE("--generate-object-code respects deprecated-option warning controls")
{
    const std::string expected_error =
        "error: `--generate-object-code` is deprecated and will be "
        "removed in a future release; use `--separate-compilation` instead."
        " [--warnings-as-errors=deprecated-option]";
    CHECK(parse_error({"--generate-object-code", "--warnings-as-errors",
        "-c", "input.f90"}) == expected_error);
    CHECK(parse_error({"--generate-object-code",
        "--warnings-as-errors=deprecated-option", "-c", "input.f90"})
        == expected_error);

    auto suppressed = parse_ok({"--generate-object-code",
        "--no-warnings=deprecated-option", "--warnings-as-errors",
        "-c", "input.f90"});
    CHECK(suppressed.compiler_options.separate_compilation);

    auto demoted = parse_ok({"--generate-object-code", "--warnings-as-errors",
        "--no-warnings-as-errors=deprecated-option", "-c", "input.f90"});
    CHECK(demoted.compiler_options.separate_compilation);
}
