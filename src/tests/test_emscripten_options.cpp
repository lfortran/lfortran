#include <tests/doctest.h>
#include <bin/lfortran_command_line_parser.h>
#include <bin/lfortran_option_docs.h>
#include <bin/emscripten_link_options.h>
#include <libasr/diagnostics.h>

#include <cstdio>
#include <set>
#include <sstream>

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

    // Left-to-right last-wins for opposite boolean flags
    const char *override_off[] = {"lfortran", "--bounds-check",
        "--no-bounds-check", "input.f90"};
    LFortranCommandLineParser override_off_parser(4, override_off);
    REQUIRE_NOTHROW(override_off_parser.parse());
    CHECK(!override_off_parser.opts.compiler_options.po.bounds_checking);

    const char *override_on[] = {"lfortran", "--no-bounds-check",
        "--bounds-check", "input.f90"};
    LFortranCommandLineParser override_on_parser(4, override_on);
    REQUIRE_NOTHROW(override_on_parser.parse());
    CHECK(override_on_parser.opts.compiler_options.po.bounds_checking);

    const char *alias_override[] = {"lfortran", "--array-bounds-checking",
        "--no-array-bounds-checking", "input.f90"};
    LFortranCommandLineParser alias_override_parser(4, alias_override);
    REQUIRE_NOTHROW(alias_override_parser.parse());
    CHECK(!alias_override_parser.opts.compiler_options.po.bounds_checking);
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

TEST_CASE("Retired -W, -f, and --mcmodel spellings are rejected with their replacements")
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
    CHECK(parse_error({"-Wl", "-c", "input.f90"})
        == "error: missing linker arguments in '-Wl'; use "
            "'--linker-arg=ARG' for each argument");
    CHECK(parse_error({"--mcmodel", "small", "input.f90"})
        == "error: unsupported option '--mcmodel=small'; use "
            "'--code-model=small' instead");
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
        "error: '--generate-object-code' is deprecated; use "
        "'--separate-compilation' instead "
        "[--warnings-as-errors=deprecated-option]";
    CHECK(parse_error({"--generate-object-code", "--warnings-as-errors",
        "-c", "input.f90"}) == expected_error);
    CHECK(parse_error({"--generate-object-code",
        "--warnings-as-errors=deprecated-option", "-c", "input.f90"})
        == expected_error);

    auto suppressed = parse_ok({"--generate-object-code",
        "--no-warnings=deprecated-option", "--warnings-as-errors",
        "-c", "input.f90"});
    CHECK(suppressed.compiler_options.separate_compilation);
    CHECK(suppressed.option_warnings.empty());

    auto demoted = parse_ok({"--generate-object-code", "--warnings-as-errors",
        "--no-warnings-as-errors=deprecated-option", "-c", "input.f90"});
    CHECK(demoted.compiler_options.separate_compilation);
    REQUIRE(demoted.option_warnings.size() == 1);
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

    auto has_warning = [](const std::vector<std::string> &warnings,
            const std::string &expected) {
        return std::find(warnings.begin(), warnings.end(), expected)
            != warnings.end();
    };
    auto by_default = parse_ok(all);
    REQUIRE(by_default.option_warnings.size() == warned.size());
    CHECK(has_warning(by_default.option_warnings, "warning: '--march=native' "
        "is deprecated; use '--arch=native' instead "
        "[--warnings=deprecated-option]"));
    CHECK(has_warning(by_default.option_warnings, "warning: "
        "'-fdefault-double-8' is deprecated and has no effect; omit it "
        "(double precision already stays kind 8, even with "
        "'--default-real-kind=8') [--warnings=deprecated-option]"));
    CHECK(has_warning(by_default.option_warnings, "warning: "
        "'--generate-object-code' is deprecated; use '--separate-compilation' "
        "instead [--warnings=deprecated-option]"));

    std::vector<const char *> opted_in = all;
    opted_in.push_back("--warnings=deprecated-option");
    auto requested = parse_ok(opted_in);
    REQUIRE(requested.option_warnings.size()
        == warned.size() + deferred.size());
    CHECK(has_warning(requested.option_warnings, "warning: "
        "'-Wl,-rpath,/opt/lib' is deprecated; use '--linker-arg=-rpath "
        "--linker-arg=/opt/lib' instead [--warnings=deprecated-option]"));
    CHECK(has_warning(requested.option_warnings, "warning: "
        "'--disable-implicit-typing' is deprecated; use "
        "'--no-implicit-typing' instead [--warnings=deprecated-option]"));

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
    CHECK(error.find("error: '--march=native' is deprecated; use "
        "'--arch=native' instead [--warnings-as-errors=deprecated-option]")
        != std::string::npos);
    // Deferred spellings stay accepted in warnings-as-errors builds
    CHECK(parse_ok({"-fPIC", "--warnings-as-errors", "input.f90"})
        .option_warnings.empty());

    // Option values and linker payloads are not options
    CHECK(parse_ok({"-o", "-fPIC", "-DNAME=-fPIC", "--cpp", "-c",
        "input.f90"}).option_warnings.empty());
    CHECK(parse_ok({"--linker-arg=-fPIC", "--linker-arg", "--march=native",
        "input.f90"}).option_warnings.empty());
}

TEST_CASE("-O optimization levels and -Ofast")
{
    struct Case {
        const char *level;
        LCompilers::OptLevel expected_opt_level;
        bool expected_fast;
        bool expected_bounds;
    };
    const Case cases[] = {
        {"0", LCompilers::OptLevel::O0, false, true},
        {"1", LCompilers::OptLevel::O1, false, true},
        {"2", LCompilers::OptLevel::O2, false, true},
        {"3", LCompilers::OptLevel::O3, false, true},
        {"s", LCompilers::OptLevel::Os, false, true},
        {"fast", LCompilers::OptLevel::O3, true, false},
    };
    for (const auto &c : cases) {
        std::string attached = std::string("-O") + c.level;
        auto a = parse_ok({attached.c_str(), "-c", "input.f90"});
        auto b = parse_ok({"-O", c.level, "-c", "input.f90"});
        CHECK(a.O_flags == std::vector<std::string>{c.level});
        CHECK(b.O_flags == a.O_flags);
        CHECK(b.arg_files == std::vector<std::string>{"input.f90"});
        for (const auto *opts : {&a, &b}) {
            const auto &co = opts->compiler_options;
            CHECK(co.po.opt_level == c.expected_opt_level);
            CHECK(co.po.fast == c.expected_fast);
            CHECK(co.po.bounds_checking == c.expected_bounds);
            CHECK(co.mcpu.empty());
        }
    }

    // Default without -O
    {
        auto def = parse_ok({"-c", "input.f90"});
        CHECK(def.compiler_options.po.opt_level == LCompilers::OptLevel::O0);
        CHECK(!def.compiler_options.po.fast);
        CHECK(def.compiler_options.po.bounds_checking);
        CHECK(def.compiler_options.mcpu.empty());
    }

    // Repeated -O flags: last wins
    {
        auto o2_o0 = parse_ok({"-O2", "-O0", "-c", "input.f90"});
        CHECK(o2_o0.compiler_options.po.opt_level == LCompilers::OptLevel::O0);
        CHECK(!o2_o0.compiler_options.po.fast);
        CHECK(o2_o0.compiler_options.po.bounds_checking);

        auto o0_o3 = parse_ok({"-O0", "-O3", "-c", "input.f90"});
        CHECK(o0_o3.compiler_options.po.opt_level == LCompilers::OptLevel::O3);
        CHECK(!o0_o3.compiler_options.po.fast);
        CHECK(o0_o3.compiler_options.po.bounds_checking);

        auto o3_os = parse_ok({"-O3", "-Os", "-c", "input.f90"});
        CHECK(o3_os.compiler_options.po.opt_level == LCompilers::OptLevel::Os);
        CHECK(!o3_os.compiler_options.po.fast);
        CHECK(o3_os.compiler_options.po.bounds_checking);

        auto o2_ofast = parse_ok({"-O2", "-Ofast", "-c", "input.f90"});
        CHECK(o2_ofast.compiler_options.po.opt_level == LCompilers::OptLevel::O3);
        CHECK(o2_ofast.compiler_options.po.fast);
        CHECK(!o2_ofast.compiler_options.po.bounds_checking);

        auto ofast_o2 = parse_ok({"-Ofast", "-O2", "-c", "input.f90"});
        CHECK(ofast_o2.compiler_options.po.opt_level == LCompilers::OptLevel::O2);
        CHECK(!ofast_o2.compiler_options.po.fast);
        CHECK(ofast_o2.compiler_options.po.bounds_checking);
    }

    // Interaction with --array-bounds-checking, --no-array-bounds-checking, --no-fast-math, --fast-safe
    {
        auto ofast_bounds = parse_ok({"-Ofast", "--array-bounds-checking", "-c", "input.f90"});
        CHECK(ofast_bounds.compiler_options.po.fast);
        CHECK(ofast_bounds.compiler_options.po.bounds_checking);

        auto ofast_nofm = parse_ok({"-Ofast", "--no-fast-math", "-c", "input.f90"});
        CHECK(ofast_nofm.compiler_options.po.fast);
        CHECK(ofast_nofm.compiler_options.po.no_fast_math);

        auto o2_nobounds = parse_ok({"-O2", "--no-array-bounds-checking", "-c", "input.f90"});
        CHECK(o2_nobounds.compiler_options.po.opt_level == LCompilers::OptLevel::O2);
        CHECK(!o2_nobounds.compiler_options.po.fast);
        CHECK(!o2_nobounds.compiler_options.po.bounds_checking);

        auto fast_o2 = parse_ok({"--fast", "-O2", "-c", "input.f90"});
        CHECK(fast_o2.compiler_options.po.fast);
        CHECK(fast_o2.compiler_options.po.opt_level == LCompilers::OptLevel::O3);
        CHECK(!fast_o2.compiler_options.po.bounds_checking);

        auto o2_fast = parse_ok({"-O2", "--fast", "-c", "input.f90"});
        CHECK(o2_fast.compiler_options.po.fast);
        CHECK(o2_fast.compiler_options.po.opt_level == LCompilers::OptLevel::O3);
        CHECK(!o2_fast.compiler_options.po.bounds_checking);

        auto o2_cpu = parse_ok({"-O2", "--cpu=native", "-c", "input.f90"});
        CHECK(o2_cpu.compiler_options.po.opt_level == LCompilers::OptLevel::O2);
        CHECK(!o2_cpu.compiler_options.po.fast);
        CHECK(o2_cpu.compiler_options.po.bounds_checking);
        CHECK(o2_cpu.compiler_options.mcpu == "native");

        CHECK(parse_error({"--linker-arg", "", "-c", "input.f90"})
            == "error: empty linker argument in '--linker-arg'");

        CHECK(parse_error({"-Ofast", "--fast-safe", "-c", "input.f90"})
            == "error: --fast and --fast-safe cannot be used together");
        CHECK(parse_error({"--fast-safe", "-Ofast", "-c", "input.f90"})
            == "error: --fast and --fast-safe cannot be used together");
    }

    // Invalid -O values are rejected
    for (auto argv : std::vector<std::vector<const char *>>{
            {"-c", "-O"}, {"-c", "-O", "input.f90"}, {"-c", "-Oinput.f90"},
            {"-O4", "input.f90"}, {"-Og", "input.f90"},
            {"-Obad", "-O3", "input.f90"}}) {
        argv.insert(argv.begin(), "lfortran");
        LFortranCommandLineParser parser(argv.size(), argv.data());
        CHECK_THROWS_AS(parser.parse(), CLI::ParseError);
    }
}

TEST_CASE("--code-model option")
{
    CHECK(parse_ok({"input.f90"}).compiler_options.code_model
        == LCompilers::CodeModel::Default);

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
        auto opts = parse_ok({"-c", c.flag, "input.f90"});
        CHECK(opts.arg_c);
        CHECK(opts.arg_files == std::vector<std::string>{"input.f90"});
        CHECK(opts.compiler_options.code_model == c.expected);
    }

    CHECK(parse_ok({"--code-model", "medium", "input.f90"})
        .compiler_options.code_model == LCompilers::CodeModel::Medium);
    CHECK(parse_ok({"--code-model=small", "--code-model=medium", "input.f90"})
        .compiler_options.code_model == LCompilers::CodeModel::Medium);
    CHECK(parse_ok({"--code-model=medium", "--code-model=small", "input.f90"})
        .compiler_options.code_model == LCompilers::CodeModel::Small);

    CHECK(parse_error({"--code-model=invalid", "input.f90"})
        == "unsupported code model 'invalid'; valid values are: tiny, small, "
           "kernel, medium, large");
    CHECK(parse_error({"--code-model=1", "input.f90"})
        == "unsupported code model '1'; valid values are: tiny, small, "
           "kernel, medium, large");
    CHECK(parse_error({"--code-model", "", "input.f90"})
        == "missing code model value in `--code-model`; valid values are: "
           "tiny, small, kernel, medium, large");
    {
        const char *argv[] = {"lfortran", "-mcmodel=small", "input.f90"};
        LFortranCommandLineParser parser(3, argv);
        CHECK_THROWS_AS(parser.parse(), CLI::ExtrasError);
    }
    CHECK(parse_error({"--backend=c", "--code-model=small", "input.f90"})
        == "`--code-model` requires an LLVM-based backend");
}

TEST_CASE("Canonical spellings and last-wins across old and new spellings")
{
    // Default integer and real kinds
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
    // Last setting wins across spellings, even with unrelated -f flags after
    auto back = parse_ok({"-fdefault-integer-8", "--default-integer-kind=4",
        "-fPIC", "input.f90"});
    CHECK(back.compiler_options.po.default_integer_kind == 4);
    CHECK(!back.compiler_options.descriptor_index_64);
    CHECK(!back.compiler_options.po.descriptor_index_64);
    auto back_f = parse_ok({"--default-integer-kind=4", "-fdefault-integer-8",
        "input.f90"});
    CHECK(back_f.compiler_options.po.default_integer_kind == 8);
    CHECK(back_f.compiler_options.descriptor_index_64);
    CHECK(back_f.compiler_options.po.descriptor_index_64);

    CHECK(parse_ok({"-fdefault-real-8", "--default-real-kind=4", "-fPIC",
        "input.f90"}).compiler_options.po.default_real_kind == 4);
    CHECK(parse_ok({"--default-real-kind=4", "-fdefault-real-8",
        "input.f90"}).compiler_options.po.default_real_kind == 8);
    {
        const char *argv[] = {"lfortran", "--default-integer-kind=2", "input.f90"};
        LFortranCommandLineParser p(3, argv);
        CHECK_THROWS_AS(p.parse(), CLI::ValidationError);
    }
    {
        const char *argv[] = {"lfortran", "--default-real-kind=16", "input.f90"};
        LFortranCommandLineParser p(3, argv);
        CHECK_THROWS_AS(p.parse(), CLI::ValidationError);
    }

    // --arch/--cpu/--tune alongside --march/--mcpu/--mtune
    auto target = parse_ok({"--march", "x86-64", "--cpu=haswell",
        "--mtune=generic", "--tune", "znver1", "input.f90"});
    CHECK(target.compiler_options.march == "x86-64");
    CHECK(target.compiler_options.mcpu == "haswell");
    CHECK(target.compiler_options.mtune == "znver1");

    auto target_rev = parse_ok({"--arch=znver2", "--march=x86-64",
        "--cpu=haswell", "--mcpu=skylake", "--tune=znver1", "--mtune=generic",
        "input.f90"});
    CHECK(target_rev.compiler_options.march == "x86-64");
    CHECK(target_rev.compiler_options.mcpu == "skylake");
    CHECK(target_rev.compiler_options.mtune == "generic");

    auto target_new = parse_ok({"--march=x86-64", "--arch=native",
        "--mcpu=skylake", "--cpu=native", "--mtune=generic", "--tune=native",
        "input.f90"});
    CHECK(target_new.compiler_options.march == "native");
    CHECK(target_new.compiler_options.mcpu == "native");
    CHECK(target_new.compiler_options.mtune == "native");

    // --fixed-line-length
    CHECK(parse_ok({"--fixed-line-length=132", "input.f90"})
        .compiler_options.fixed_form_line_length == 132);
    CHECK(parse_ok({"--fixed-line-length", "none", "input.f90"})
        .compiler_options.fixed_form_line_length == 0);
    CHECK(parse_ok({"--fixed-line-length=0", "input.f90"})
        .compiler_options.fixed_form_line_length == 0);
    CHECK(parse_ok({"--fixed-line-length=80", "--fixed-line-length=none",
        "input.f90"}).compiler_options.fixed_form_line_length == 0);
    CHECK(parse_error({"--fixed-line-length=6", "input.f90"})
        == "error: invalid value '6' in '--fixed-line-length': fixed-form line length must be at least 7");
    CHECK(parse_error({"--fixed-line-length=abc", "input.f90"})
        == "error: invalid value 'abc' in '--fixed-line-length'; use an integer of at least 7, or 'none' (or 0) for unlimited");
    CHECK(parse_error({"--fixed-line-length", "", "input.f90"})
        == "error: missing value in '--fixed-line-length='; use an integer of at least 7, or 'none' (or 0) for unlimited");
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

    // Explicit --no-* / --disable-* override --std in either order
    for (auto argv : std::vector<std::vector<const char *>>{
            {"--std=f23", "--disable-implicit-typing", "input.f90"},
            {"--no-implicit-typing", "--std=f23", "input.f90"},
            {"--std=legacy", "--no-implicit-typing", "input.f90"}}) {
        CHECK(!parse_ok(argv).compiler_options.implicit_typing);
    }
    for (auto argv : std::vector<std::vector<const char *>>{
            {"--disable-implicit-argument-casting", "--std=f23", "input.f90"},
            {"--no-implicit-argument-casting", "--std=f23", "input.f90"},
            {"--std=legacy", "--no-implicit-argument-casting", "input.f90"}}) {
        CHECK(!parse_ok(argv).compiler_options.implicit_argument_casting);
    }
    CHECK(parse_ok({"--std=lf", "--implicit-typing", "input.f90"})
        .compiler_options.implicit_typing);
    CHECK(!parse_ok({"--realloc-lhs-arrays", "--disable-realloc-lhs-arrays",
        "input.f90"}).compiler_options.po.realloc_lhs_arrays);
    CHECK(!parse_ok({"--no-realloc-lhs-arrays", "--std=f23",
        "input.f90"}).compiler_options.po.realloc_lhs_arrays);
    CHECK(parse_ok({"--no-realloc-lhs-arrays", "--realloc-lhs-arrays",
        "input.f90"}).compiler_options.po.realloc_lhs_arrays);
    CHECK(parse_ok({"--style-suggestions", "--std=f23", "input.f90"})
        .compiler_options.show_style_suggestions);
    CHECK(parse_ok({"--std=f23", "--style-suggestions", "input.f90"})
        .compiler_options.show_style_suggestions);
    CHECK(!parse_ok({"--no-style-suggestions", "--std=lf", "input.f90"})
        .compiler_options.show_style_suggestions);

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
        {"--leading-space", &Options::print_leading_space, true, true},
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

    // Explicit --fixed-form=false overrides --fixed-form-infer on .f/.F files
    CHECK(!parse_ok({"--fixed-form=false", "--fixed-form-infer", "input.f"})
        .compiler_options.fixed_form);
    CHECK(parse_ok({"--fixed-form-infer", "input.f"})
        .compiler_options.fixed_form);

    // Repeated --fixed-line-length validates every occurrence
    CHECK(parse_error({"--fixed-line-length=abc", "--fixed-line-length=80",
        "input.f90"}) == "error: invalid value 'abc' in '--fixed-line-length'; "
        "use an integer of at least 7, or 'none' (or 0) for unlimited");

    // Left-to-right last-wins for opposite boolean --no-* flags
    CHECK(parse_ok({"--no-implicit-typing", "--implicit-typing", "input.f90"})
        .compiler_options.implicit_typing);
    CHECK(!parse_ok({"--implicit-typing", "--no-implicit-typing", "input.f90"})
        .compiler_options.implicit_typing);
    CHECK(parse_ok({"--no-implicit-arg-casting", "--implicit-arg-casting", "input.f90"})
        .compiler_options.implicit_argument_casting);
    CHECK(!parse_ok({"--implicit-arg-casting", "--no-implicit-arg-casting", "input.f90"})
        .compiler_options.implicit_argument_casting);
}

TEST_CASE("CLI options comply with naming, length, and 80-column --help policy")
{
    const char *argv[] = {"lfortran", "input.f90"};
    LFortranCommandLineParser parser(2, argv);
    REQUIRE_NOTHROW(parser.parse());

    auto fmt = std::static_pointer_cast<CLI::Formatter>(parser.app.get_formatter());
    const std::vector<std::string> banned_prefixes = {
        "disable-", "enable-", "use-", "allow-", "apply-",
        "with-", "print-", "list-", "generate-", "do-"
    };
    const std::vector<std::string> banned_words = {
        "argument", "variable", "procedure", "library", "directory", "temporary"
    };

    for (const CLI::Option *opt : parser.app.get_options()) {
        if (opt->get_group().empty() || opt->get_positional()) {
            continue;
        }
        std::string label = fmt->make_option_name(opt, false)
            + fmt->make_option_opts(opt);
        std::string desc = opt->get_description();
        std::string rendered = fmt->make_option(opt, false);
        CAPTURE(label);
        CAPTURE(desc);
        CAPTURE(rendered);

        // Left-column label <= 24 chars (2-space indent + 24 + 2-space gutter = 28)
        CHECK(label.size() <= 24);
        // Single-line description <= 52 chars (28 + 52 = 80 columns)
        CHECK(desc.size() <= 52);
        // Rendered row fits on a single line of <= 80 columns
        size_t first_nl = rendered.find('\n');
        REQUIRE(first_nl != std::string::npos);
        CHECK(first_nl <= 80);
        CHECK(first_nl + 1 == rendered.size());

        for (const std::string &lname : opt->get_lnames()) {
            if (opt->check_fname(lname) && opt->get_flag_value(lname, "") == "false") {
                continue;
            }
            std::string full = "--" + lname;
            CAPTURE(full);
            CHECK(full.size() <= 24);
            for (const std::string &prefix : banned_prefixes) {
                CHECK(lname.rfind(prefix, 0) != 0);
            }
            for (const std::string &word : banned_words) {
                CHECK(lname.find(word) == std::string::npos);
            }
        }
    }

    // Hidden deprecated aliases must not appear in --help
    std::string help_text = parser.app.help();
    CHECK(help_text.find("--array-bounds-checking") == std::string::npos);
    CHECK(help_text.find("--implicit-argument-casting") == std::string::npos);
    CHECK(help_text.find("--print-targets") == std::string::npos);
    CHECK(help_text.find("--module-mangling") == std::string::npos);
    CHECK(help_text.find("--dump-all-passes") == std::string::npos);
    CHECK(help_text.find("--internal-procedure-thunks") == std::string::npos);
    // Positive canonical forms must appear in --help
    CHECK(help_text.find("--bounds-check") != std::string::npos);
    CHECK(help_text.find("--realloc-lhs-arrays") != std::string::npos);
    CHECK(help_text.find("--style-suggestions") != std::string::npos);
    CHECK(help_text.find("--continue-compilation") != std::string::npos);
    CHECK(help_text.find("--no-color") == std::string::npos);
    CHECK(help_text.find("--implicit-arg-casting") != std::string::npos);
    CHECK(help_text.find("--logical-casting") != std::string::npos);
    CHECK(help_text.find("--show-targets") != std::string::npos);
    CHECK(help_text.find("--mangle LIST") != std::string::npos);
    CHECK(help_text.find("--max-proc-thunks INT") != std::string::npos);
}

TEST_CASE("Renamed options, --mangle, --no-* toggles, and hidden deprecation aliases")
{
    // Canonical renamed options
    {
        auto o = parse_ok({
            "--show-targets", "--show-c-include-dir", "--show-gpu-kernel",
            "--dump-passes", "--dump-passes-f90", "--verify-passes",
            "--clean-temps", "--intrinsic-mods", "--leading-space",
            "--realloc-lhs-arrays", "--implicit-arg-casting", "--logical-casting",
            "--no-bounds-check", "--strict-bounds-check",
            "--max-proc-thunks=16", "--gpu-compiler=clang++",
            "--gpu-cpu-fallback", "--gpu-loop-opts=fuse,swap",
            "--gpu-split-min=64", "--continue-compilation", "--no-style-suggestions",
            "--no-error-banner", "--no-prescan", "--no-indent",
            "--no-loc", "--no-member-names", "--no-fast-math",
            "--mangle=mod,global,underscore-ext",
            "input.f90"
        });
        CHECK(o.option_warnings.empty());
        CHECK(o.print_targets);
        CHECK(o.print_c_include_dir);
        CHECK(o.show_gpu_kernel_source);
        CHECK(o.compiler_options.po.dump_all_passes);
        CHECK(o.compiler_options.po.dump_fortran);
        CHECK(o.compiler_options.po.verify_all_passes);
        CHECK(o.clean_temp);
        CHECK(o.compiler_options.po.with_intrinsic_mods);
        CHECK(o.compiler_options.print_leading_space);
        CHECK(o.compiler_options.po.realloc_lhs_arrays);
        CHECK(o.compiler_options.implicit_argument_casting);
        CHECK(o.compiler_options.logical_casting);
        CHECK(!o.compiler_options.po.bounds_checking);
        CHECK(!o.compiler_options.po.strict_bounds_checking); // cleared by --no-bounds-check
        CHECK(o.compiler_options.po.internal_procedure_thunks == 16);
        CHECK(o.compiler_options.device_compiler == "clang++");
        CHECK(o.compiler_options.po.gpu_allow_cpu_fallback);
        CHECK(o.compiler_options.po.gpu_loop_transforms == "fuse,swap");
        CHECK(o.compiler_options.po.gpu_split_min_iterations == 64);
        CHECK(o.compiler_options.continue_compilation);
        CHECK(!o.compiler_options.show_style_suggestions);
        CHECK(!o.compiler_options.show_error_banner);
        CHECK(!o.compiler_options.prescan);
        CHECK(!o.compiler_options.indent);
        CHECK(o.compiler_options.po.no_loc);
        CHECK(o.compiler_options.po.no_member_names);
        CHECK(o.compiler_options.po.no_fast_math);
        CHECK(o.compiler_options.po.module_name_mangling);
        CHECK(o.compiler_options.po.global_symbols_mangling);
        CHECK(o.compiler_options.po.mangle_underscore_external);
        CHECK(!o.compiler_options.po.all_symbols_mangling);
    }

    // Invalid and empty --mangle tokens, plus all 9 valid tokens and repeated --mangle
    CHECK(parse_error({"--mangle=bogus", "input.f90"}).find("invalid --mangle value 'bogus'")
        != std::string::npos);
    CHECK(parse_error({"--mangle", "", "input.f90"}).find("empty value in '--mangle'")
        != std::string::npos);
    CHECK(parse_error({"--mangle=mod,", "input.f90"}).find("empty value in '--mangle'")
        != std::string::npos);
    CHECK(parse_error({"--mangle=,mod", "input.f90"}).find("empty value in '--mangle'")
        != std::string::npos);
    CHECK(parse_error({"--mangle=mod,,global", "input.f90"}).find("empty value in '--mangle'")
        != std::string::npos);
    {
        auto all_m = parse_ok({
            "--mangle=mod,intrinsic-mod,global,intrinsic",
            "--mangle=bindc,fortran,underscore,underscore-ext,all",
            "input.f90"
        });
        CHECK(all_m.compiler_options.po.module_name_mangling);
        CHECK(all_m.compiler_options.po.intrinsic_module_name_mangling);
        CHECK(all_m.compiler_options.po.global_symbols_mangling);
        CHECK(all_m.compiler_options.po.intrinsic_symbols_mangling);
        CHECK(all_m.compiler_options.po.bindc_mangling);
        CHECK(all_m.compiler_options.po.fortran_mangling);
        CHECK(all_m.compiler_options.po.mangle_underscore);
        CHECK(all_m.compiler_options.po.mangle_underscore_external);
        CHECK(all_m.compiler_options.po.all_symbols_mangling);
    }

    // Per-occurrence --pic/--no-pic and --pie/--no-pie ordering
    {
        using RM = LCompilers::RelocationModel;
        CHECK(parse_ok({"--pic", "--pie", "--no-pie", "input.f90"}).compiler_options.relocation_model == RM::Default);
        CHECK(parse_ok({"--pie", "--pic", "--no-pic", "input.f90"}).compiler_options.relocation_model == RM::Default);
        CHECK(parse_ok({"-fPIE", "--pic", "--no-pic", "input.f90"}).compiler_options.relocation_model == RM::Default);
        CHECK(parse_ok({"-fPIC", "--pie", "--no-pie", "input.f90"}).compiler_options.relocation_model == RM::Default);
    }

    // -Ofast and --no-fast ordering
    {
        auto cancel = parse_ok({"-Ofast", "--no-fast", "input.f90"});
        CHECK(!cancel.compiler_options.po.fast);
        CHECK(cancel.compiler_options.po.opt_level == LCompilers::OptLevel::O0);
        CHECK(cancel.compiler_options.po.bounds_checking);

        auto reenable = parse_ok({"--no-fast", "-Ofast", "input.f90"});
        CHECK(reenable.compiler_options.po.fast);
        CHECK(reenable.compiler_options.po.opt_level == LCompilers::OptLevel::O3);

        auto safe_after_cancel = parse_ok({"-Ofast", "--no-fast", "--fast-safe", "input.f90"});
        CHECK(safe_after_cancel.compiler_options.po.fast);
        CHECK(safe_after_cancel.compiler_options.po.fast_safe);
        CHECK(safe_after_cancel.compiler_options.po.bounds_checking);
    }

    // Left-to-right precedence between hidden aliases and --no-<canonical>
    {
        CHECK(!parse_ok({"--dump-all-passes", "--no-dump-passes", "input.f90"}).compiler_options.po.dump_all_passes);
        CHECK(parse_ok({"--no-dump-passes", "--dump-all-passes", "input.f90"}).compiler_options.po.dump_all_passes);
        CHECK(!parse_ok({"--verify-all-passes", "--no-verify-passes", "input.f90"}).compiler_options.po.verify_all_passes);
        CHECK(!parse_ok({"--with-intrinsic-mods", "--no-intrinsic-mods", "input.f90"}).compiler_options.po.with_intrinsic_mods);
        CHECK(!parse_ok({"--gpu-allow-cpu-fallback", "--no-gpu-cpu-fallback", "input.f90"}).compiler_options.po.gpu_allow_cpu_fallback);
    }

    // Quiet aliases emit no warnings by default, but warn with --warnings=deprecated-option
    {
        auto quiet = parse_ok({
            "--array-bounds-checking", "--implicit-argument-casting",
            "--print-targets", "--with-intrinsic-mods",
            "--device-compiler=clang++", "--no-color", "input.f90"
        });
        CHECK(quiet.option_warnings.empty());
        CHECK(quiet.compiler_options.po.bounds_checking);
        CHECK(quiet.compiler_options.implicit_argument_casting);
        CHECK(quiet.print_targets);
        CHECK(quiet.compiler_options.po.with_intrinsic_mods);
        CHECK(quiet.compiler_options.device_compiler == "clang++");
        CHECK(quiet.arg_color == "never");

        auto has_warning = [](const std::vector<std::string> &ws, const std::string &needle) {
            for (const std::string &w : ws) {
                if (w.find(needle) != std::string::npos) return true;
            }
            return false;
        };

        auto audited = parse_ok({
            "--warnings=deprecated-option", "--array-bounds-checking",
            "--implicit-argument-casting", "--no-color", "input.f90"
        });
        REQUIRE(audited.option_warnings.size() == 3);
        CHECK(has_warning(audited.option_warnings, "--bounds-check"));
        CHECK(has_warning(audited.option_warnings, "--implicit-arg-casting"));
        CHECK(has_warning(audited.option_warnings, "--color=never"));

        // Canonical --logical-casting must not emit a deprecation warning
        auto canonical_logical = parse_ok({
            "--warnings=deprecated-option", "--logical-casting", "input.f90"
        });
        CHECK(canonical_logical.option_warnings.empty());
        CHECK(canonical_logical.compiler_options.logical_casting);
    }

    // Warn-by-default aliases warn immediately and respect --no-warnings=deprecated-option
    {
        auto has_warning = [](const std::vector<std::string> &ws, const std::string &needle) {
            for (const std::string &w : ws) {
                if (w.find(needle) != std::string::npos) return true;
            }
            return false;
        };
        auto warned = parse_ok({
            "--dump-all-passes", "--module-mangling", "--clean-temp",
            "input.f90"
        });
        REQUIRE(warned.option_warnings.size() == 3);
        CHECK(has_warning(warned.option_warnings, "--dump-passes"));
        CHECK(has_warning(warned.option_warnings, "--mangle=mod"));
        CHECK(has_warning(warned.option_warnings, "--clean-temps"));
        CHECK(warned.compiler_options.po.dump_all_passes);
        CHECK(warned.compiler_options.po.module_name_mangling);
        CHECK(warned.clean_temp);

        auto silenced = parse_ok({
            "--no-warnings=deprecated-option", "--dump-all-passes",
            "--module-mangling", "input.f90"
        });
        CHECK(silenced.option_warnings.empty());
    }
}

TEST_CASE("Every visible CLI option has a long description and --help=<option> formats cleanly")
{
    using namespace LCompilers::CommandLineInterface;
    const char *argv[] = {"lfortran", "input.f90"};
    LFortranCommandLineParser parser(2, argv);
    REQUIRE_NOTHROW(parser.parse());

    std::set<std::string> visible_keys;
    for (const CLI::Option *opt : parser.app.get_options()) {
        if (opt->get_group().empty() || opt->get_positional()) {
            continue;
        }
        std::string key = canonical_option_key(opt);
        visible_keys.insert(key);
        const char *doc = get_option_long_doc(key);
        CAPTURE(key);
        REQUIRE(doc != nullptr);
        CHECK(std::string(doc).size() >= 60);
    }

    // No orphaned long descriptions for removed/renamed options
    for (const std::string &doc_key : get_all_documented_option_keys()) {
        CAPTURE(doc_key);
        CHECK(visible_keys.count(doc_key) == 1);
    }

    // Lookup by bare name, dashed name, single-letter name, or negated name
    CHECK(find_option_for_help(parser.app, "fast") != nullptr);
    CHECK(find_option_for_help(parser.app, "--fast") != nullptr);
    CHECK(find_option_for_help(parser.app, "-O") != nullptr);
    CHECK(find_option_for_help(parser.app, "O") != nullptr);
    CHECK(canonical_option_key(find_option_for_help(parser.app, "o")) == "-o");
    CHECK(canonical_option_key(find_option_for_help(parser.app, "O")) == "-O");
    CHECK(canonical_option_key(find_option_for_help(parser.app, "l")) == "-l");
    CHECK(canonical_option_key(find_option_for_help(parser.app, "L")) == "-L");
    CHECK(canonical_option_key(find_option_for_help(parser.app, "s")) == "-s");
    CHECK(canonical_option_key(find_option_for_help(parser.app, "S")) == "-S");
    CHECK(find_option_for_help(parser.app, "bounds-check") != nullptr);
    CHECK(find_option_for_help(parser.app, "no-bounds-check") != nullptr);
    CHECK(find_option_for_help(parser.app, "no-warnings") != nullptr);
    CHECK(find_option_for_help(parser.app, "--pass") != nullptr);
    CHECK(find_option_for_help(parser.app, "does-not-exist") == nullptr);

    // Terminal rendering includes short + long description and wraps prose <= 80 cols
    const CLI::Option *fast_opt = find_option_for_help(parser.app, "fast");
    REQUIRE(fast_opt != nullptr);
    std::string rendered = format_option_help_terminal(parser.app, fast_opt, 80);
    CHECK(rendered.find("--fast") != std::string::npos);
    CHECK(rendered.find("Negation: --no-fast") != std::string::npos);
    CHECK(rendered.find("Recommended release mode") != std::string::npos);
    std::istringstream lines(rendered);
    std::string line;
    while (std::getline(lines, line)) {
        CAPTURE(line);
        CHECK(line.size() <= 80);
    }

    // JSON dump produces structured output
    std::ostringstream json_out;
    dump_cli_docs_json(parser.app, json_out);
    std::string json_str = json_out.str();
    CHECK(json_str.find("\"groups\"") != std::string::npos);
    CHECK(json_str.find("\"deprecated\"") != std::string::npos);
    CHECK(json_str.find("\"warnings\"") != std::string::npos);
    CHECK(json_str.find("\"--fast\"") != std::string::npos);
}

TEST_CASE("--error-format and --line/--column CLI validation")
{
    CHECK(parse_ok({"--error-format=human", "input.f90"}).compiler_options.error_format == "human");
    CHECK(parse_ok({"--error-format=short", "input.f90"}).compiler_options.error_format == "short");
    {
        const char *argv[] = {"lfortran", "--error-format=xml", "input.f90"};
        LFortranCommandLineParser parser(3, argv);
        CHECK_THROWS_AS(parser.parse(), CLI::ParseError);
    }

    CHECK(parse_ok({"--lookup-name", "--line=5", "--column=12", "input.f90"})
        .compiler_options.lookup_name);
    CHECK(parse_error({"--lookup-name", "input.f90"}).find("--line is required")
        != std::string::npos);
    CHECK(parse_error({"--lookup-name", "--line=5", "input.f90"}).find("--column is required")
        != std::string::npos);
    CHECK(parse_error({"--rename-symbol", "--line=0", "--column=1", "input.f90"}).find("invalid value '0'")
        != std::string::npos);
    CHECK(parse_error({"--lookup-name", "--line=abc", "--column=1", "input.f90"}).find("invalid value 'abc'")
        != std::string::npos);
}

TEST_CASE("-flto options parse in order and require LLVM backend")
{
    using LCompilers::LtoMode;

    const char *none_argv[] = {"lfortran", "input.f90"};
    LFortranCommandLineParser none_parser(2, none_argv);
    REQUIRE_NOTHROW(none_parser.parse());
    CHECK(none_parser.opts.compiler_options.lto == LtoMode::None);

    const char *full_argv[] = {"lfortran", "-flto", "input.f90"};
    LFortranCommandLineParser full_parser(3, full_argv);
    REQUIRE_NOTHROW(full_parser.parse());
    CHECK(full_parser.opts.compiler_options.lto == LtoMode::Full);

    const char *explicit_full_argv[] = {"lfortran", "-flto=full", "input.f90"};
    LFortranCommandLineParser explicit_full_parser(3, explicit_full_argv);
    REQUIRE_NOTHROW(explicit_full_parser.parse());
    CHECK(explicit_full_parser.opts.compiler_options.lto == LtoMode::Full);

    const char *thin_argv[] = {"lfortran", "-flto=thin", "input.f90"};
    LFortranCommandLineParser thin_parser(3, thin_argv);
    REQUIRE_NOTHROW(thin_parser.parse());
    CHECK(thin_parser.opts.compiler_options.lto == LtoMode::Thin);

    const char *nolto_argv[] = {"lfortran", "-fno-lto", "input.f90"};
    LFortranCommandLineParser nolto_parser(3, nolto_argv);
    REQUIRE_NOTHROW(nolto_parser.parse());
    CHECK(nolto_parser.opts.compiler_options.lto == LtoMode::None);

    const char *last_thin[] = {"lfortran", "-flto", "-flto=thin", "input.f90"};
    LFortranCommandLineParser last_thin_parser(4, last_thin);
    REQUIRE_NOTHROW(last_thin_parser.parse());
    CHECK(last_thin_parser.opts.compiler_options.lto == LtoMode::Thin);

    const char *last_full[] = {"lfortran", "-flto=thin", "-flto=full", "input.f90"};
    LFortranCommandLineParser last_full_parser(4, last_full);
    REQUIRE_NOTHROW(last_full_parser.parse());
    CHECK(last_full_parser.opts.compiler_options.lto == LtoMode::Full);

    const char *last_off[] = {"lfortran", "-flto=thin", "-fno-lto", "input.f90"};
    LFortranCommandLineParser last_off_parser(4, last_off);
    REQUIRE_NOTHROW(last_off_parser.parse());
    CHECK(last_off_parser.opts.compiler_options.lto == LtoMode::None);

    const char *re_enabled[] = {"lfortran", "-fno-lto", "-flto", "input.f90"};
    LFortranCommandLineParser re_enabled_parser(4, re_enabled);
    REQUIRE_NOTHROW(re_enabled_parser.parse());
    CHECK(re_enabled_parser.opts.compiler_options.lto == LtoMode::Full);

    const char *disabled_non_llvm[] = {"lfortran", "-flto", "-fno-lto", "--backend=c", "input.f90"};
    LFortranCommandLineParser disabled_non_llvm_parser(5, disabled_non_llvm);
    REQUIRE_NOTHROW(disabled_non_llvm_parser.parse());
    CHECK(disabled_non_llvm_parser.opts.compiler_options.lto == LtoMode::None);

    const char *bad_auto[] = {"lfortran", "-flto=auto", "input.f90"};
    LFortranCommandLineParser bad_auto_parser(3, bad_auto);
    CHECK_THROWS_WITH_AS(bad_auto_parser.parse(),
        "The flag `-flto=auto` is not supported; supported values for `-flto` are: full, thin",
        LCompilers::LCompilersException);

    const char *bad_empty[] = {"lfortran", "-flto=", "input.f90"};
    LFortranCommandLineParser bad_empty_parser(3, bad_empty);
    CHECK_THROWS_WITH_AS(bad_empty_parser.parse(),
        "The flag `-flto=` is not supported; supported values for `-flto` are: full, thin",
        LCompilers::LCompilersException);

    const char *non_llvm[][4] = {
        {"lfortran", "-flto", "--backend=c", "input.f90"},
        {"lfortran", "-flto=thin", "--backend=cpp", "input.f90"},
        {"lfortran", "-flto=full", "--backend=wasm", "input.f90"},
        {"lfortran", "-flto", "--backend=x86", "input.f90"},
    };
    for (const auto &argv : non_llvm) {
        LFortranCommandLineParser parser(4, argv);
        CHECK_THROWS_WITH_AS(parser.parse(),
            "The `-flto` flag is only supported with the LLVM backend",
            LCompilers::LCompilersException);
    }
}
