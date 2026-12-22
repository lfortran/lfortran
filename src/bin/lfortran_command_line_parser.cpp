#include <libasr/exception.h>
#include <libasr/pass/gpu_loop_utils.h>
#include <libasr/string_utils.h>

#include <algorithm>
#include <cctype>
#include <cstdio>
#include <cstdlib>
#include <initializer_list>
#include <iomanip>
#include <iostream>
#include <limits>
#include <memory>
#include <sstream>

#include <lfortran/utils.h>

#ifndef CLI11_HAS_FILESYSTEM
#define CLI11_HAS_FILESYSTEM 0
#endif // CLI11_HAS_FILESYSTEM
#include <bin/CLI11.hpp>

#include <bin/lfortran_command_line_parser.h>

#ifdef _WIN32
#include <io.h>
#else
#include <unistd.h>
#endif

namespace LCompilers::CommandLineInterface {
    namespace lc = LCompilers;

    static bool is_terminal(FILE *stream) {
#ifdef _WIN32
        return _isatty(_fileno(stream)) != 0;
#else
        return isatty(fileno(stream)) != 0;
#endif
    }

    // Any non-empty NO_COLOR turns off colors by default
    // (https://no-color.org).
    static bool no_color_env() {
        const char *no_color = std::getenv("NO_COLOR");
        return no_color != nullptr && no_color[0] != '\0';
    }

    // Whether output to `streams` is colored for `--color=<mode>`: `auto`
    // colors only when every stream is a terminal and NO_COLOR is not set.
    static bool resolve_colors(const std::string &mode,
                               std::initializer_list<FILE *> streams) {
        if (mode == "always") return true;
        if (mode == "never" || no_color_env()) return false;
        for (FILE *stream : streams) {
            if (!is_terminal(stream)) return false;
        }
        return true;
    }

    // The line length of `--fixed-line-length=<value>`: `none` and 0 mean
    // that the whole line is used
    static int parse_fixed_line_length(const std::string &value) {
        const std::string expected = "; use an integer of at least 7, or "
            "'none' (or 0) for unlimited";
        if (value == "none") return 0;
        if (value.empty()) {
            throw lc::LCompilersException(
                "error: missing value in '--fixed-line-length='" + expected);
        }
        long long n = 0;
        for (char c : value) {
            if (!std::isdigit(static_cast<unsigned char>(c))) {
                throw lc::LCompilersException("error: invalid value '"
                    + value + "' in '--fixed-line-length'" + expected);
            }
            n = n * 10 + (c - '0');
            if (n > std::numeric_limits<int>::max()) {
                throw lc::LCompilersException("error: value '" + value
                    + "' in '--fixed-line-length' is bigger than "
                    + std::to_string(std::numeric_limits<int>::max()));
            }
        }
        if (n != 0 && n < 7) {
            throw lc::LCompilersException("error: invalid value '" + value
                + "' in '--fixed-line-length': fixed-form line length must "
                "be at least 7");
        }
        return static_cast<int>(n);
    }

    static lc::CodeModel parse_code_model(const std::string &option,
                                          const std::string &value) {
        if (value == "tiny") return lc::CodeModel::Tiny;
        if (value == "small") return lc::CodeModel::Small;
        if (value == "kernel") return lc::CodeModel::Kernel;
        if (value == "medium") return lc::CodeModel::Medium;
        if (value == "large") return lc::CodeModel::Large;
        if (value.empty()) {
            throw lc::LCompilersException(
                "missing code model value in `" + option + "`; "
                "valid values are: tiny, small, kernel, medium, large");
        }
        throw lc::LCompilersException(
            "unsupported code model '" + value
            + "'; valid values are: tiny, small, kernel, medium, large");
    }

    CompilerOptions LFortranCommandLineOpts::compiler_options_for_file(
            const std::string &source_file) const {
        CompilerOptions co = compiler_options;
        if (!fixed_form_explicit) {
            if (fixed_form_infer) {
                co.fixed_form = endswith(source_file, ".f")
                    || endswith(source_file, ".F");
            } else {
                co.fixed_form = false;
            }
        }
        if (cpp) {
            co.c_preprocessor = true;
        } else if (no_cpp) {
            co.c_preprocessor = false;
        } else if (cpp_infer) {
            co.c_preprocessor = endswith(source_file, ".F90")
                || endswith(source_file, ".F");
        } else {
            co.c_preprocessor = false;
        }
        return co;
    }

    LFortranCommandLineParser::LFortranCommandLineParser(std::vector<std::string> &args)
        : args(args)
    {
        // empty
    }

    LFortranCommandLineParser::LFortranCommandLineParser(int argc, const char *const *argv)
        : argc(argc)
        , argv(argv)
    {
        // empty
    }

    static std::string to_lower(const std::string &s) {
        std::string result = s;
        std::transform(result.begin(), result.end(), result.begin(),
            [](unsigned char c) { return std::tolower(c); });
        return result;
    }

    static std::string group_key(const std::string &group_name) {
        std::string key;
        for (char c : group_name) {
            if (c == ' ') break;
            key += static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
        }
        return key;
    }

    static std::vector<std::string> get_groups(const CLI::App &app) {
        std::vector<std::string> groups;
        for (const auto *opt : app.get_options()) {
            std::string g = opt->get_group();
            if (g.empty() || g == "Options") continue;
            if (std::find(groups.begin(), groups.end(), g) == groups.end()) {
                groups.push_back(g);
            }
        }
        return groups;
    }

    // The value that a warning option without `=<selector>` has: the
    // option then applies to every warning
    static const std::string warning_option_global = std::string(1, '\x1f');

    // The name of an option in the help. A warning option takes its
    // optional selector only after `=`.
    static std::string help_option_name(const CLI::Option *opt) {
        std::string name = opt->get_name(false, true);
        size_t brace = name.find('{');
        if (brace != std::string::npos) {
            name = name.substr(0, brace) + "[=SELECTOR]";
        }
        return name;
    }

    class LFortranHelpFormatter : public CLI::Formatter {
    public:
        std::string make_option_name(const CLI::Option *opt,
                bool is_positional) const override {
            if (is_positional) {
                return CLI::Formatter::make_option_name(opt, is_positional);
            }
            return help_option_name(opt);
        }
    };

    static void print_group(const CLI::App &app, const std::string &group_name) {
        std::cout << group_name << ":\n";
        for (const auto *opt : app.get_options([&group_name](const CLI::Option *o) {
            return o->get_group() == group_name;
        })) {
            std::cout << "  " << std::left << std::setw(30)
                      << help_option_name(opt) << " "
                      << opt->get_description() << "\n";
        }
    }

    // `--help=warnings`: the warning options, and the warnings and groups
    // that they select
    static void print_warnings_help(const CLI::App &app,
                                    const std::string &group_name) {
        print_group(app, group_name);
        std::cout << "\nWarnings (the SELECTOR of the options above):\n";
        for (const lc::WarningInfo &info : lc::warning_infos()) {
            std::string state = info.name == lc::WarningName::DeprecatedOption
                ? "default: on, except for the spellings that are only reported on request"
                : "default: on";
            std::cout << "  " << std::left << std::setw(30) << info.selector
                      << " " << info.description << " (" << state << ")\n";
        }
        std::cout << "\nGroups:\n";
        for (const lc::WarningGroupInfo &group : lc::warning_groups()) {
            std::cout << "  " << std::left << std::setw(30) << group.selector
                      << " " << group.description << "\n";
        }
        std::cout << "\nWithout a selector, --warnings restores the default "
            "of every warning, and the other options apply to every warning. "
            "Selectors take precedence over groups, and groups over the "
            "global options; among options of the same precedence, the last "
            "one wins.\n";
    }

    static void handle_help_category(const CLI::App &app, const std::string &help_arg) {
        std::string query = to_lower(help_arg);
        std::vector<std::string> groups = get_groups(app);
        for (const auto &group_name : groups) {
            std::string key = group_key(group_name);
            if (query == "warnings" && key == "warning") {
                print_warnings_help(app, group_name);
                std::exit(0);
            }
            if (key == query || (!query.empty() && key.rfind(query, 0) == 0)) {
                print_group(app, group_name);
                std::exit(0);
            }
        }
        std::cerr << "Unknown help category: " << help_arg << "\n";
        std::cerr << "Available categories: ";
        bool first = true;
        for (const auto &group_name : groups) {
            if (!first) std::cerr << ", ";
            std::cerr << group_key(group_name);
            first = false;
        }
        std::cerr << ", warnings\n";
        std::exit(1);
    }

    static void initialize_subcommands(LFortranCommandLineParser &parser) {
        parser.fmt = parser.app.add_subcommand("fmt", "Format Fortran source files.");
        parser.fmt->add_option("file", parser.opts.arg_fmt_file,
            "Fortran source file to format")->required();
        parser.fmt->add_flag("-i", parser.opts.arg_fmt_inplace,
            "Modify <file> in-place (instead of writing to stdout)");
        parser.fmt->add_option("--spaces", parser.opts.arg_fmt_indent,
            "Number of spaces to use for indentation")->capture_default_str();
        parser.fmt->add_flag("--indent-unit", parser.opts.arg_fmt_indent_unit,
            "Indent contents of sub / fn / prog / mod");
        parser.fmt->add_flag("--no-color", parser.opts.arg_fmt_no_color,
            "Turn off color when writing to stdout");
        // Accept compiler options (such as --fixed-form) after the subcommand
        parser.fmt->fallthrough();

        parser.kernel = parser.app.add_subcommand("kernel", "Run in Jupyter kernel mode.");
        parser.kernel->add_option("-f", parser.opts.arg_kernel_f,
            "The kernel connection file")->required();
        parser.kernel->add_flag("--managed", parser.opts.arg_kernel_managed,
            "Stop the built-in kernel when its last client disconnects");
        parser.kernel->add_option("--parent", parser.opts.arg_kernel_parent,
            "Stop, removing the connection file, when this parent process exits "
            "(the prompt that starts the kernel), or at once if it has exited");

        parser.mod = parser.app.add_subcommand("mod", "Fortran mod file utilities.");
        parser.mod->add_option("file", parser.opts.arg_mod_file,
            "Mod file (*.mod)")->required();
        parser.mod->add_flag("--show-asr", parser.opts.arg_mod_show_asr,
            "Show ASR for the module");
        parser.mod->add_flag("--no-color", parser.opts.arg_mod_no_color,
            "Turn off colored ASR");

        parser.pywrap = parser.app.add_subcommand("pywrap", "Python wrapper generator");
        parser.pywrap->add_option("file", parser.opts.arg_pywrap_file,
            "Fortran source file (*.f90)")->required();
        parser.pywrap->add_option("--array-order", parser.opts.arg_pywrap_array_order,
            "Select array order (c, f)")->capture_default_str();
        parser.pywrap->fallthrough();

#ifdef WITH_LSP
        parser.server = parser.languageServerInterface.prepare(parser.app);
#endif
        parser.app.require_subcommand(0, 1);
    }

    static bool try_fast_compile_only_parse(int argc, const char *const *argv,
                                            LFortranCommandLineParser &parser) {
        if (argv == nullptr || argc <= 1) {
            return false;
        }

        LFortranCommandLineOpts fast_opts = parser.opts;
        CompilerOptions &compiler_options = fast_opts.compiler_options;
        int positional_count = 0;

        for (int i = 1; i < argc; ++i) {
            std::string arg = argv[i];
            if (arg == "-c") {
                fast_opts.arg_c = true;
                continue;
            }
            if (arg == "-g") {
                compiler_options.emit_debug_info = true;
                continue;
            }
            if (arg == "--time-report") {
                compiler_options.time_report = true;
                continue;
            }
            if (arg == "-o") {
                if (i + 1 >= argc) {
                    return false;
                }
                compiler_options.arg_o = argv[++i];
                continue;
            }
            if (arg.rfind("-o", 0) == 0 && arg.size() > 2) {
                compiler_options.arg_o = arg.substr(2);
                continue;
            }
            if (!arg.empty() && arg[0] != '-') {
                fast_opts.arg_files.push_back(arg);
                positional_count++;
                continue;
            }
            return false;
        }

        if (!fast_opts.arg_c || positional_count != 1) {
            return false;
        }

        fast_opts.arg_file = fast_opts.arg_files[0];
        fast_opts.from_asr = endswith(fast_opts.arg_file, ".asr");
        compiler_options.use_colors = resolve_colors(fast_opts.arg_color, {stderr});
        compiler_options.use_runtime_colors = false;
        compiler_options.indent = true;
        compiler_options.prescan = true;
        compiler_options.c_preprocessor = false;
        compiler_options.infer_mode = false;
        compiler_options.po.openmp = compiler_options.openmp;
        parser.opts = std::move(fast_opts);
        initialize_subcommands(parser);
        return true;
    }

    // A use of a temporary spelling of an option
    struct DeprecatedOptionUse {
        // The old option name: each one is reported once per invocation
        std::string name;
        std::string message;
        // Whether it is reported without `--warnings=deprecated-option`
        bool default_enabled;
    };

    static void add_deprecated_use(std::vector<DeprecatedOptionUse> &uses,
            const std::string &name, const std::string &message,
            bool default_enabled) {
        for (const DeprecatedOptionUse &use : uses) {
            if (use.name == name) return;
        }
        uses.push_back({name, message, default_enabled});
    }

    static std::string replacement_message(const std::string &old_spelling,
            const std::string &new_spelling) {
        return "'" + old_spelling + "' is deprecated; use '" + new_spelling
            + "' instead";
    }

    // Applies the warning options to the uses of temporary spellings: the
    // reported ones go to `option_warnings`, and if any of them is an error
    // the command line is rejected
    static void report_deprecated_uses(
            const std::vector<DeprecatedOptionUse> &uses,
            const std::vector<lc::WarningControl> &controls,
            std::vector<std::string> &option_warnings) {
        bool error = lc::warning_is_error(controls,
            lc::WarningName::DeprecatedOption);
        std::string lines;
        for (const DeprecatedOptionUse &use : uses) {
            if (!lc::warning_enabled(controls,
                    lc::WarningName::DeprecatedOption, use.default_enabled)) {
                continue;
            }
            std::string line = (error ? "error: " : "warning: ") + use.message
                + lc::warning_option_suffix(
                    lc::WarningName::DeprecatedOption, error);
            option_warnings.push_back(line);
            if (!lines.empty()) lines += "\n";
            lines += line;
        }
        if (error && !option_warnings.empty()) {
            throw lc::LCompilersException(lines);
        }
    }

    // The replacement of an unsupported `-W<value>` or `-f<value>` option
    static std::string retired_option_hint(const std::string &option) {
        auto with_selector = [](const std::string &replacement,
                                const std::string &selector) {
            return "'" + replacement + "="
                + (lc::is_warning_selector(selector) ? selector : "NAME") + "'";
        };
        if (option == "-Wall") return "'--warnings'";
        if (option == "-Wextra") return "'--warnings=extra'";
        if (option == "-Werror") return "'--warnings-as-errors'";
        if (option == "-Wno-error") return "'--no-warnings-as-errors'";
        if (startswith(option, "-Werror=")) {
            return with_selector("--warnings-as-errors", option.substr(8));
        }
        if (startswith(option, "-Wno-error=")) {
            return with_selector("--no-warnings-as-errors", option.substr(11));
        }
        if (startswith(option, "-Wno-")) {
            return with_selector("--no-warnings", option.substr(5));
        }
        const std::string fixed = "-ffixed-line-length-";
        if (startswith(option, fixed)) {
            std::string value = option.substr(fixed.size());
            if (value == "0") value = "none";
            return "'--fixed-line-length=" + value + "'";
        }
        if (startswith(option, "-W") && option.size() > 2
                && lc::is_warning_selector(option.substr(2))) {
            return "'--warnings=" + option.substr(2) + "'";
        }
        return "";
    }

    static std::string retired_option_error(const std::string &option,
            const std::string &hint) {
        std::string message = "error: unsupported option '" + option
            + "'; use " + hint + " instead";
        if (hint.find("=NAME'") != std::string::npos) {
            message += "; see '--help=warnings' for the names";
        }
        return message;
    }

    // Darwin shared-library linker options emitted by CMake
    // (Platform/Darwin.cmake) and accepted by clang/gfortran on macOS. Each
    // takes a single required argument and is forwarded to the linker in
    // command line order.
    static bool is_darwin_linker_option_with_arg(const std::string &arg) {
        return arg == "-install_name"
            || arg == "-compatibility_version"
            || arg == "-current_version";
    }

    static bool is_subcommand_name(const CLI::App &app, const std::string &arg) {
        for (const CLI::App *sub : app.get_subcommands({})) {
            if (!sub->get_name().empty() && sub->check_name(arg)) {
                return true;
            }
        }
        return false;
    }

    // Rewrite Darwin single-dash multi-character linker options into
    // `--linker-arg` pairs before CLI11 parses the arguments (CLI11 restricts
    // single-dash option names to one character). Respects `--`, subcommands,
    // and options that consume the next token so option values such as
    // `-o -install_name` or `--linker-arg -install_name` are not rewritten.
    static std::vector<std::string> normalize_darwin_linker_args(
            const CLI::App &app, const std::vector<std::string> &raw_args) {
        std::vector<std::string> out;
        out.reserve(raw_args.size());
        bool positional_only = false;
        for (size_t i = 0; i < raw_args.size(); ++i) {
            const std::string &arg = raw_args[i];
            if (positional_only) {
                out.push_back(arg);
                continue;
            }
            if (arg == "--") {
                positional_only = true;
                out.push_back(arg);
                continue;
            }
            if (is_subcommand_name(app, arg)) {
                out.insert(out.end(), raw_args.begin() + i, raw_args.end());
                break;
            }
            if (is_darwin_linker_option_with_arg(arg)) {
                if (i + 1 >= raw_args.size()) {
                    throw lc::LCompilersException(
                        "error: missing argument for '" + arg + "'");
                }
                const std::string &value = raw_args[++i];
                if (value.empty()) {
                    throw lc::LCompilersException(
                        "error: empty argument for '" + arg + "'");
                }
                out.push_back("--linker-arg");
                out.push_back(arg);
                out.push_back("--linker-arg");
                out.push_back(value);
                continue;
            }
            out.push_back(arg);
            if (arg.size() > 2 && arg[0] == '-' && arg[1] == '-') {
                if (arg.find('=') == std::string::npos) {
                    const CLI::Option *opt = app.get_option_no_throw(arg);
                    if (opt != nullptr && opt->get_items_expected_min() > 0
                            && opt->get_type_size_min() > 0
                            && i + 1 < raw_args.size()) {
                        out.push_back(raw_args[++i]);
                    }
                }
            } else if (arg.size() >= 2 && arg[0] == '-' && arg[1] != '-') {
                for (size_t k = 1; k < arg.size(); ++k) {
                    std::string short_name = std::string("-") + arg[k];
                    const CLI::Option *opt = app.get_option_no_throw(short_name);
                    if (opt == nullptr) {
                        break;
                    }
                    if (opt->get_items_expected_min() > 0
                            && opt->get_type_size_min() > 0) {
                        if (k + 1 == arg.size() && i + 1 < raw_args.size()) {
                            out.push_back(raw_args[++i]);
                        }
                        break;
                    }
                }
            }
        }
        return out;
    }

    auto LFortranCommandLineParser::parse() -> void {
        CompilerOptions &compiler_options = opts.compiler_options;
        compiler_options.po.runtime_library_dir = LCompilers::LFortran::get_runtime_library_dir();
        if (try_fast_compile_only_parse(argc, argv, *this)) {
            return;
        }

        std::string group_warning_options = "Warning Options";
        std::string group_language_options = "Language Options";
        std::string group_preprocessing_options = "Preprocessing Options";
        std::string group_output_debugging_options = "Output and Debugging Options";
        std::string group_pass_transformation_options = "Pass and Transformation Options";
        std::string group_backend_codegen_options = "Backend and Codegen Options";
        std::string group_symbol_lookup_options = "Symbol and Lookup Options";
        std::string group_mangling_options = "Mangling Options";
        std::string group_miscellaneous_options = "Miscellaneous Options";
        std::string group_lsp_options = "LSP Options";
        bool disable_bounds_checking = false;
        std::vector<std::string> warnings_args;
        std::vector<std::string> no_warnings_args;
        std::vector<std::string> warnings_as_errors_args;
        std::vector<std::string> no_warnings_as_errors_args;
        bool disable_error_banner = false;
        bool arg_implicit_typing = false;
        bool arg_no_implicit_typing = false;
        bool arg_disable_implicit_typing = false;
        bool arg_implicit_argument_casting = false;
        bool arg_no_implicit_argument_casting = false;
        bool arg_disable_implicit_argument_casting = false;
        bool arg_realloc_lhs = false;
        bool arg_no_realloc_lhs = false;
        bool arg_disable_realloc_lhs = false;
        bool arg_style_suggestions = false;
        bool arg_no_style_suggestions = false;
        bool arg_separate_compilation = false;
        bool arg_generate_object_code = false;
        bool arg_pic = false;
        bool arg_pie = false;
        int default_integer_kind = 0;
        int default_real_kind = 0;
        std::vector<std::string> fixed_line_length_args;
        std::string fpe_traps_str;
        std::string march_val, mcpu_val, mtune_val, mcmodel_val;
        std::vector<std::string> defines;
        std::vector<std::string> undefines;
        std::vector<std::string> w_flags;
        std::vector<std::string> f_flags;
        std::vector<std::string> code_model_args;
        std::vector<std::string> linker_arg_args;
        // Temporary spellings and hidden options are in this group, which
        // the help does not list
        const std::string group_hidden = "";

        app.formatter(std::make_shared<LFortranHelpFormatter>());

        // Standard options compatible with gfortran, gcc or clang
        // We follow the established conventions
        CLI::Option *files_option = app.add_option("files", opts.arg_files, "Source files");
        app.add_flag("-S", opts.arg_S, "Emit assembly, do not assemble or link");
        app.add_flag("-c", opts.arg_c, "Compile and assemble, do not link");
        // TODO(2025-09-14; CMake <= 4.1.1; https://gitlab.kitware.com/cmake/cmake/-/issues/27225): remove legacy alias when fix is widely available.
        CLI::Option *generate_object_code_opt = app.add_flag(
            "--generate-object-code", arg_generate_object_code,
            "Deprecated spelling of --separate-compilation")->group(group_hidden);
        app.add_option("-o", compiler_options.arg_o, "Specify the file to place the compiler's output into");
        app.add_flag("-v", opts.arg_v, "Be more verbose");
        app.add_option("--connect", opts.connect,
            "Run the prompt in the Jupyter kernel of the connection FILE");
        app.add_flag("-E", opts.arg_E, "Preprocess only; do not compile, assemble or link");
        CLI::Option *library_option = app.add_option("-l", opts.arg_l, "Link library option")->allow_extra_args(false);
        CLI::Option *library_dir_option = app.add_option("-L", opts.arg_L, "Library path option")->allow_extra_args(false);
        app.add_option("-I", compiler_options.po.include_dirs, "Include path")->allow_extra_args(false);
        app.add_option("-J", compiler_options.po.mod_files_dir, "Where to save mod files");
        app.add_flag("-g", compiler_options.emit_debug_info, "Compile with debugging information");
        CLI::Option *define_option = app.add_option("-D", defines, "Define <macro>=<value> (or 1 if <value> omitted)")->allow_extra_args(false);
        CLI::Option *undefine_option = app.add_option("-U", undefines, "Undefine <macro>; -D and -U options apply in command line order")->allow_extra_args(false);
        app.add_flag("--version", opts.arg_version, "Display compiler version information");
        // Only for the temporary spellings that start with -W and -f
        CLI::Option *w_option = app.add_option("-W", w_flags,
            "Temporary spellings of linker options")->allow_extra_args(false)->group(group_hidden);
        CLI::Option *f_option = app.add_option("-f", f_flags,
            "Temporary spellings of code generation and kind options")->allow_extra_args(false)->group(group_hidden);
        app.add_option("-O", opts.O_flags,
            "Optimization level: 0 (default), 1, 2, 3, s (size), or fast (alias for --fast). "
            "Levels 1-3 and s keep bounds checking on, preserve IEEE math, and target a portable CPU")
            ->allow_extra_args(false)->check(CLI::IsMember({"0", "1", "2", "3", "s", "fast"}));
        app.add_option("--fpe-trap", fpe_traps_str, "Enable floating point exception trapping. Comma-separated list of: invalid, zero, overflow, underflow, inexact, denormal");

        // LFortran specific options
        // Warning-related flags
        const std::string global_flag = "{" + warning_option_global + "}";
        CLI::Option *warnings_option = app.add_flag("--warnings" + global_flag, warnings_args,
            "Report the selected warning or group of warnings; without SELECTOR, restore the default warnings (see --help=warnings)")->group(group_warning_options);
        CLI::Option *no_warnings_option = app.add_flag("--no-warnings" + global_flag, no_warnings_args,
            "Do not report the selected warning or group of warnings; without SELECTOR, turn off all warnings")->group(group_warning_options);
        CLI::Option *warnings_as_errors_option = app.add_flag("--warnings-as-errors" + global_flag, warnings_as_errors_args,
            "Make the selected reported warnings errors; without SELECTOR, all of them")->group(group_warning_options);
        CLI::Option *no_warnings_as_errors_option = app.add_flag("--no-warnings-as-errors" + global_flag, no_warnings_as_errors_args,
            "Keep the selected reported warnings warnings; without SELECTOR, all of them")->group(group_warning_options);
        CLI::Option *no_style_suggestions_opt = app.add_flag("--no-style-suggestions", arg_no_style_suggestions, "Turn off style suggestions")->group(group_warning_options);
        CLI::Option *style_suggestions_opt = app.add_flag("--style-suggestions", arg_style_suggestions, "Enable style suggestions")->group(group_warning_options);
        app.add_flag("--no-error-banner", disable_error_banner, "Turn off error banner")->group(group_warning_options);
        app.add_option("--error-format", compiler_options.error_format, "Control how errors are produced (human, short)")->capture_default_str()->group(group_warning_options);

        // Language-related flags (affecting Fortran language behavior, typing, and interfaces)
        CLI::Option *fixed_form_opt = app.add_flag("--fixed-form", compiler_options.fixed_form, "Use fixed form Fortran source parsing")->group(group_language_options);
        app.add_flag("--fixed-form-infer", opts.fixed_form_infer, "Use heuristics to infer if a file is in fixed form")->group(group_language_options);
        app.add_option("--std", opts.arg_standard, "Select standard conformance (lf, f23, legacy)")->group(group_language_options);
        CLI::Option *implicit_typing_opt = app.add_flag("--implicit-typing", arg_implicit_typing, "Allow implicit typing")->group(group_language_options);
        CLI::Option *no_implicit_typing_opt = app.add_flag("--no-implicit-typing", arg_no_implicit_typing, "Disable implicit typing")->group(group_language_options);
        CLI::Option *disable_implicit_typing_opt = app.add_flag("--disable-implicit-typing", arg_disable_implicit_typing, "Deprecated spelling of --no-implicit-typing")->group(group_hidden);
        CLI::Option *implicit_interface_opt = app.add_flag("--implicit-interface", compiler_options.implicit_interface, "Allow implicit interface")->group(group_language_options);
        CLI::Option *implicit_argument_casting_opt = app.add_flag("--implicit-argument-casting", arg_implicit_argument_casting, "Allow implicit argument casting")->group(group_language_options);
        app.add_flag("--infer", opts.arg_infer, "Enable infer mode")->group(group_language_options);
        CLI::Option *no_implicit_argument_casting_opt = app.add_flag("--no-implicit-argument-casting", arg_no_implicit_argument_casting, "Disable implicit argument casting")->group(group_language_options);
        CLI::Option *disable_implicit_argument_casting_opt = app.add_flag("--disable-implicit-argument-casting", arg_disable_implicit_argument_casting, "Deprecated spelling of --no-implicit-argument-casting")->group(group_hidden);
        CLI::Option *default_integer_kind_opt = app.add_option("--default-integer-kind", default_integer_kind,
            "Kind of the default integer type (4, 8); kind 8 also selects --descriptor-index-64")
            ->check(CLI::IsMember({4, 8}))
            ->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)
            ->group(group_language_options);
        CLI::Option *default_real_kind_opt = app.add_option("--default-real-kind", default_real_kind,
            "Kind of the default real type (4, 8); double precision stays kind 8")
            ->check(CLI::IsMember({4, 8}))
            ->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)
            ->group(group_language_options);
        CLI::Option *fixed_line_length_opt = app.add_option("--fixed-line-length", fixed_line_length_args,
            "Length of a fixed-form source line: at least 7, or none (or 0) for unlimited; the default is 72. It does not select fixed form")
            ->allow_extra_args(false)
            ->group(group_language_options);
        CLI::Option *logical_casting_opt = app.add_flag("--logical-casting", compiler_options.logical_casting, "Allow logical casting")->group(group_language_options);
        app.add_flag("--logical-short-circuit", compiler_options.po.logical_short_circuit, "Short-circuit evaluation of logical .and./.or. (permitted, not required, by the standard)")->group(group_language_options);
        CLI::Option *legacy_array_sections_opt = app.add_flag("--legacy-array-sections", compiler_options.legacy_array_sections, "Enables passing array items as sections if required")->group(group_language_options);
        app.add_flag("--coarray", compiler_options.po.coarray, "Enable coarray")->group(group_language_options);
        app.add_option("--coarray-lib-dir", compiler_options.coarray_lib_dir, "Path to coarray runtime library directory (overrides LFORTRAN_COARRAY_LIB_DIR; pass 'none' to disable auto-linking)")->capture_default_str()->group(group_language_options);

        // Preprocessing-related flags
        app.add_flag("--cpp", opts.cpp, "Enable C preprocessing")->group(group_preprocessing_options);
        app.add_flag("--cpp-infer", opts.cpp_infer, "Use heuristics to infer if a file needs preprocessing")->group(group_preprocessing_options);
        app.add_flag("--no-cpp", opts.no_cpp, "Disable C preprocessing")->group(group_preprocessing_options);
        app.add_flag("--no-prescan", opts.arg_no_prescan, "Turn off prescanning")->group(group_preprocessing_options);
        app.add_flag("--show-prescan", opts.show_prescan, "Show the source code after prescanning and exit")->group(group_preprocessing_options);

        // Output and debugging-related flags
        app.add_flag("--show-tokens", opts.show_tokens, "Show tokens for the given file and exit")->group(group_output_debugging_options);
        app.add_flag("--show-ast", opts.show_ast, "Show AST for the given file and exit")->group(group_output_debugging_options);
        app.add_flag("--show-asr", opts.show_asr, "Show ASR for the given file and exit")->group(group_output_debugging_options);
        app.add_flag("--from-asr", opts.from_asr,
            "Parse the input file as ASR text")->group(group_output_debugging_options);
        app.add_flag("--verify-asr", opts.verify_asr,
            "Parse and verify standalone ASR text without running passes")->group(group_output_debugging_options);
        app.add_flag("--with-intrinsic-mods", compiler_options.po.with_intrinsic_mods, "Show intrinsic modules in ASR")->group(group_output_debugging_options);
        app.add_flag("--show-ast-f90", opts.show_ast_f90, "Show Fortran from AST for the given file and exit")->group(group_output_debugging_options);
        app.add_flag("--no-color", opts.arg_no_color,
            "Turn off colored diagnostics and AST/ASR (same as --color=never)")->group(group_output_debugging_options);
        CLI::Option *color_opt = app.add_option("--color", opts.arg_color,
            "Color diagnostics and AST/ASR: auto (on a terminal, unless NO_COLOR is set), always or never")
            ->check(CLI::IsMember({"auto", "always", "never"}))
            ->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)
            ->capture_default_str()->group(group_output_debugging_options);
        app.add_flag("--runtime-color", opts.arg_runtime_color, "Enable colored runtime errors")->group(group_output_debugging_options);
        app.add_flag("--no-indent", opts.arg_no_indent, "Turn off Indented print ASR/AST")->group(group_output_debugging_options);
        app.add_flag("--tree", compiler_options.po.tree, "Tree structure print ASR/AST")->group(group_output_debugging_options);
        app.add_flag("--json", compiler_options.po.json, "Print ASR/AST Json format")->group(group_output_debugging_options);
        app.add_flag("--clojure", compiler_options.po.clojure,
            "Print lossless ASR in canonical Clojure/EDN format")->group(group_output_debugging_options);
        app.add_flag("--no-member-names", compiler_options.po.no_member_names,
            "Omit ASR member names in Clojure/EDN output")->group(group_output_debugging_options);
        app.add_flag("--no-loc", compiler_options.po.no_loc, "Skip location information in ASR/AST Json format")->group(group_output_debugging_options);
        app.add_flag("--visualize", compiler_options.po.visualize, "Print ASR/AST Visualization")->group(group_output_debugging_options);
        app.add_flag("--show-llvm", opts.show_llvm, "Show LLVM IR for the given file and exit")->group(group_output_debugging_options);
        app.add_flag("--show-mlir", opts.show_mlir, "Show MLIR for the given file and exit")->group(group_output_debugging_options);
        app.add_flag("--show-llvm-from-mlir", opts.show_llvm_from_mlir, "Show LLVM IR translated from MLIR for the given file and exit")->group(group_output_debugging_options);
        app.add_flag("--show-cpp", opts.show_cpp, "Show C++ translation source for the given file and exit")->group(group_output_debugging_options);
        app.add_flag("--show-c", opts.show_c, "Show C translation source for the given file and exit")->group(group_output_debugging_options);
        app.add_flag("--show-asm", opts.show_asm, "Show assembly for the given file and exit")->group(group_output_debugging_options);
        app.add_flag("--show-wat", opts.show_wat, "Show WAT (WebAssembly Text Format) and exit")->group(group_output_debugging_options);
        app.add_flag("--show-julia", opts.show_julia, "Show Julia translation source for the given file and exit")->group(group_output_debugging_options);
        app.add_flag("--show-lean", opts.show_lean, "Show Lean 4 translation source for the given file and exit (prototype)")->group(group_output_debugging_options);
        app.add_flag("--show-gpu-kernel-source", opts.show_gpu_kernel_source, "Show the GPU kernel source for the backend selected by --gpu and exit")->group(group_output_debugging_options);
        app.add_flag("--show-fortran", opts.show_fortran, "Show Fortran translation source for the given file and exit")->group(group_output_debugging_options);
        app.add_flag("--show-stacktrace", compiler_options.show_stacktrace, "Show internal stacktrace on compiler errors")->group(group_output_debugging_options);
        app.add_flag("--time-report", compiler_options.time_report, "Show compilation time report")->group(group_output_debugging_options);
        app.add_flag("--save-temps", opts.save_temps, "Keep the temporary directory of the intermediate files and print its path")->group(group_output_debugging_options);


        // Pass and transformation-related flags
        app.add_option("--pass", opts.arg_pass, "Apply the ASR pass and show ASR (implies --show-asr)")->group(group_pass_transformation_options);
        app.add_option("--skip-pass", opts.skip_pass, "Skip an ASR pass in default pipeline")->group(group_pass_transformation_options);
        app.add_flag("--verify-all-passes", compiler_options.po.verify_all_passes,
            "Verify ASR after every pass")->group(group_pass_transformation_options);
        app.add_flag("--dump-all-passes", compiler_options.po.dump_all_passes, "Apply all the passes and dump the ASR into a file")->group(group_pass_transformation_options);
        app.add_flag("--dump-all-passes-fortran", compiler_options.po.dump_fortran, "Apply all passes and dump the ASR after each pass into fortran file")->group(group_pass_transformation_options);
        app.add_flag("--cumulative", compiler_options.po.pass_cumulative, "Apply all the passes cumulatively till the given pass")->group(group_pass_transformation_options);
        app.add_option("--internal-procedure-thunks",
            compiler_options.po.internal_procedure_thunks,
            "Number of activations of a host that can hold a procedure value of "
            "one of its internal procedures at the same time")
            ->check(CLI::Range(int64_t(1), int64_t(1000000)))
            ->capture_default_str()->group(group_pass_transformation_options);

        // Backend and code generation-related flags
        app.add_option("--backend", opts.arg_backend, "Select a backend (llvm, c, cpp, x86, wasm, fortran, mlir, lean)")->capture_default_str()->group(group_backend_codegen_options);
        app.add_flag("--openmp", compiler_options.openmp, "Enable openmp")->group(group_backend_codegen_options);
        app.add_flag("--openmp-lib-dir", compiler_options.openmp_lib_dir, "Pass path to openmp library (overrides LFORTRAN_OPENMP_LIB_DIR)")->capture_default_str()->group(group_backend_codegen_options);
        app.add_flag("--rtlib", compiler_options.rtlib, "Include the full runtime library in the LLVM output")->group(group_backend_codegen_options);
        CLI::Option *separate_compilation_opt = app.add_flag("--separate-compilation", arg_separate_compilation, "Generate object code into .o files")->group(group_backend_codegen_options);
        CLI::Option *linker_arg_option = app.add_option("--linker-arg", linker_arg_args,
            "Pass ARG to the linker, in command line order with the files and libraries; repeat it for each argument")
            ->allow_extra_args(false)->type_name("ARG")->group(group_backend_codegen_options);
        app.add_flag("--static", opts.static_link, "Create a static executable")->group(group_backend_codegen_options);
        app.add_flag("--shared", opts.shared_link, "Create a shared executable")->group(group_backend_codegen_options);
        app.add_flag("--linker", opts.linker, "Linker for the LLVM backend. The default on Linux and macOS is the built-in LLD. clang and gcc select an external compiler driver")->capture_default_str()->group(group_backend_codegen_options);
        app.add_flag("--linker-path", opts.linker_path, "Use the linker from this path")->capture_default_str()->group(group_backend_codegen_options);
        app.add_option("--linker-crt", opts.linker_crt, "C runtime startup and builtins for the built-in Linux LLD linker: lfortran (default, bundled or installed compiler-rt with GCC fallback), gcc, or compiler-rt")->capture_default_str()->group(group_backend_codegen_options);
        app.add_option("--sysroot", opts.sysroot, "Use a third-party sysroot directory for C runtime startup files and libraries when linking with the built-in LLD linker")->capture_default_str()->group(group_backend_codegen_options);
        app.add_option("--target", compiler_options.target, "Generate code for the given target")->capture_default_str()->group(group_backend_codegen_options);
        CLI::Option *arch_opt = app.add_option("--arch", compiler_options.march, "Generate code for the selected instruction-set architecture (`native` for the host)")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->group(group_backend_codegen_options);
        CLI::Option *cpu_opt = app.add_option("--cpu", compiler_options.mcpu, "Generate and tune code for the selected CPU (`native` for the host); --arch and --tune override its parts")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->group(group_backend_codegen_options);
        CLI::Option *tune_opt = app.add_option("--tune", compiler_options.mtune, "Tune code for the selected CPU without changing the instruction set (`native` for the host)")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->group(group_backend_codegen_options);
        CLI::Option *march_opt = app.add_option("--march", march_val, "Deprecated spelling of --arch")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->group(group_hidden);
        CLI::Option *mcpu_opt = app.add_option("--mcpu", mcpu_val, "Deprecated spelling of --cpu")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->group(group_hidden);
        CLI::Option *mtune_opt = app.add_option("--mtune", mtune_val, "Deprecated spelling of --tune")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->group(group_hidden);
        CLI::Option *code_model_opt = app.add_option("--code-model", code_model_args,
            "Select the LLVM code model (tiny, small, kernel, medium, large)")
            ->allow_extra_args(false)->group(group_backend_codegen_options);
        CLI::Option *mcmodel_opt = app.add_option("--mcmodel", mcmodel_val,
            "Unsupported spelling of --code-model")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->group(group_hidden);
        CLI::Option *pic_opt = app.add_flag("--pic", arg_pic, "Generate position independent code, as for a shared library")->group(group_backend_codegen_options);
        CLI::Option *pie_opt = app.add_flag("--pie", arg_pie, "Generate position independent code for an executable; it does not select a position independent executable link (use --linker-arg=-pie)")->group(group_backend_codegen_options);
        app.add_flag("--print-targets", opts.print_targets, "Print the registered targets")->group(group_backend_codegen_options);
        app.add_flag("--print-c-include-dir", opts.print_c_include_dir, "Print the directory containing ISO_Fortran_binding.h")->group(group_backend_codegen_options);
        app.add_flag("--wasm-html", compiler_options.wasm_html, "Generate HTML file using emscripten for LLVM->WASM")->group(group_backend_codegen_options);
        app.add_option("--emcc-embed", compiler_options.emcc_embed, "Embed a given file/directory using emscripten for LLVM->WASM")->group(group_backend_codegen_options);
        app.add_option("-s", opts.emscripten_settings, "Emscripten setting (SETTING or SETTING=VALUE); repeatable, requires an Emscripten LLVM target")->allow_extra_args(false)->group(group_backend_codegen_options);
        app.add_option("--gpu", compiler_options.gpu_backend, "Enable GPU offloading for do concurrent (metal, cuda, cuda_cpu, hip)")->capture_default_str()->group(group_backend_codegen_options);
        app.add_option("--device-compiler", compiler_options.device_compiler, "Toolchain driver used to compile and link GPU device code")->capture_default_str()->group(group_backend_codegen_options);
        app.add_option("--gpu-arch", compiler_options.gpu_arch, "GPU architecture to compile device code for with --gpu=cuda (e.g. sm_120) or --gpu=hip (e.g. gfx942); defaults to the GPUs of the compiling machine")->group(group_backend_codegen_options);
        app.add_flag("--gpu-overlap", compiler_options.gpu_overlap, "With --gpu=cuda on an sm_90 or newer GPU, let a kernel start its launch while the previous kernel of the stream still runs (programmatic dependent launch); each kernel waits for the previous one before it reads or writes memory")->group(group_backend_codegen_options);
    app.add_flag("--gpu-lazy-init", compiler_options.gpu_lazy_init, "With --gpu=cuda, the linked program creates the CUDA context at its first CUDA call instead of when it starts")->group(group_backend_codegen_options);
        app.add_flag("--gpu-offload-omp-loops", compiler_options.po.gpu_offload_omp_loops, "Offload an `!$omp parallel do` loop onto the GPU as well")->group(group_backend_codegen_options);
        app.add_flag("--gpu-allow-cpu-fallback", compiler_options.po.gpu_allow_cpu_fallback, "Run a parallel loop that uses a construct the selected GPU does not support (real(8) on Metal, real(10) or real(16), or input/output) on the CPU with a warning instead of failing compilation")->group(group_backend_codegen_options);
        app.add_option("--gpu-loop-transforms", compiler_options.po.gpu_loop_transforms, "Loop transformations applied to device loops before offloading: all, none, or a comma separated list of fuse, swap, split, jam, skew")->capture_default_str()->group(group_backend_codegen_options);
        app.add_option("--gpu-cache-bytes", compiler_options.po.gpu_cache_bytes, "The size in bytes of the device's last-level cache that the device loop transformations assume (default: the size the device reports at run time)")->group(group_backend_codegen_options);
        app.add_option("--gpu-split-min-iterations", compiler_options.po.gpu_split_min_iterations, "The fewest iterations of a device loop that index-set splitting splits when the loop runs; smaller loops run as written (0: split every loop that has an interior)")->capture_default_str()->group(group_backend_codegen_options);
        // For tests only, so it is not listed in --help.
        app.add_option("--gpu-chunk-limit", compiler_options.po.gpu_chunk_limit, "The most iterations one launch of a device kernel runs; a larger launch runs in chunks of at most this many")->check(CLI::Range(int64_t(1), int64_t(2147483647)))->group("");

        // Symbol and lookup-related flags
        app.add_flag("--lookup-name", compiler_options.lookup_name, "Lookup a name specified by --line & --column in the ASR")->group(group_symbol_lookup_options);
        app.add_flag("--rename-symbol", compiler_options.rename_symbol, "Returns list of locations where symbol specified by --line & --column appears in the ASR")->group(group_symbol_lookup_options);
        app.add_option("--line", compiler_options.line, "Line number for --lookup-name")->capture_default_str()->group(group_symbol_lookup_options);
        app.add_option("--column", compiler_options.column, "Column number for --lookup-name")->capture_default_str()->group(group_symbol_lookup_options);
        app.add_flag("--symtab-only", compiler_options.symtab_only, "Only create symbol tables in ASR (skip executable stmt)")->group(group_symbol_lookup_options);

        // Mangling-related flags
        app.add_flag("--module-mangling", compiler_options.po.module_name_mangling, "Mangles the module name")->group(group_mangling_options);
        app.add_flag("--intrinsic-module-mangling", compiler_options.po.intrinsic_module_name_mangling, "Mangles only intrinsic module name")->group(group_mangling_options);
        app.add_flag("--global-mangling", compiler_options.po.global_symbols_mangling, "Mangles all the global symbols")->group(group_mangling_options);
        app.add_flag("--intrinsic-mangling", compiler_options.po.intrinsic_symbols_mangling, "Mangles all the intrinsic symbols")->group(group_mangling_options);
        app.add_flag("--all-mangling", compiler_options.po.all_symbols_mangling, "Mangles all possible symbols")->group(group_mangling_options);
        app.add_flag("--bindc-mangling", compiler_options.po.bindc_mangling, "Mangles functions with abi bind(c)")->group(group_mangling_options);
        app.add_flag("--apply-fortran-mangling", compiler_options.po.fortran_mangling, "Mangle symbols with Fortran supported syntax")->group(group_mangling_options);
        app.add_flag("--mangle-underscore", compiler_options.po.mangle_underscore, "Mangles with underscore")->group(group_mangling_options);
        app.add_flag("--mangle-underscore-external", compiler_options.po.mangle_underscore_external, "Mangles external symbols with underscore")->group(group_mangling_options);

        // Miscellaneous flags
        app.add_flag("--clean-temp", opts.clean_temp, "Remove the temporary directories of killed compiler runs and exit")->group(group_miscellaneous_options);
        app.add_flag("--continue-compilation", compiler_options.continue_compilation, "collect error message and continue compilation")->group(group_miscellaneous_options);
        app.add_flag("--semantics-only", compiler_options.semantics_only, "do parsing and semantics, and report all the errors")->group(group_miscellaneous_options);
        CLI::Option *print_leading_space_opt = app.add_flag("--print-leading-space", compiler_options.print_leading_space, "Print leading white space if format is unspecified")->group(group_miscellaneous_options);
        app.add_flag("--interactive-parse", compiler_options.interactive, "Use interactive parse")->group(group_miscellaneous_options);
        app.add_flag("--verbose", compiler_options.po.verbose, "Print debugging statements")->group(group_miscellaneous_options);
        app.add_flag("--fast", compiler_options.po.fast, "Best performance (disable strict standard compliance; alias: -Ofast)")->group(group_miscellaneous_options);
        app.add_flag("--fast-safe", compiler_options.po.fast_safe, "Optimizations of --fast, with runtime checks on")->group(group_miscellaneous_options);
        app.add_flag("--no-fast-math", compiler_options.po.no_fast_math, "Disable fast-math optimizations (preserve NaN/Inf semantics)")->group(group_miscellaneous_options);
        CLI::Option *realloc_lhs_opt = app.add_flag("--realloc-lhs-arrays", arg_realloc_lhs, "Reallocate left hand side automatically for arrays")->group(group_miscellaneous_options);
        CLI::Option *no_realloc_lhs_opt = app.add_flag("--no-realloc-lhs-arrays", arg_no_realloc_lhs, "Do not reallocate left hand side automatically for arrays")->group(group_miscellaneous_options);
        CLI::Option *disable_realloc_lhs_opt = app.add_flag("--disable-realloc-lhs-arrays", arg_disable_realloc_lhs, "Deprecated spelling of --no-realloc-lhs-arrays")->group(group_hidden);
        app.add_flag("--ignore-pragma", compiler_options.ignore_pragma, "Ignores all the pragmas")->group(group_miscellaneous_options);
        app.add_flag("--stack-arrays", compiler_options.po.stack_arrays, "Allocate memory for arrays on stack")->group(group_miscellaneous_options);
        app.add_flag("--descriptor-index-64", compiler_options.descriptor_index_64, "Use 64-bit indices in array descriptors (implied by --default-integer-kind=8)")->group(group_miscellaneous_options);
        app.add_flag("--detect-leaks", compiler_options.detect_leaks, "Print a memory leak report")->group(group_miscellaneous_options);
        CLI::Option *array_bounds_checking = app.add_flag("--array-bounds-checking", compiler_options.po.bounds_checking, "Enables runtime array bounds checking")->group(group_miscellaneous_options);
        CLI::Option *no_array_bounds_checking = app.add_flag("--no-array-bounds-checking", disable_bounds_checking, "Disables runtime array bounds checking")->group(group_miscellaneous_options);
        app.add_flag("--strict-array-bounds-checking", compiler_options.po.strict_bounds_checking, "Enables strict runtime array bounds checking: Array passed into subroutine must exactly match the expected size")->group(group_miscellaneous_options);

        // LSP specific options
        app.add_flag("--show-errors", opts.show_errors, "Show errors when LSP is running in the background")->group(group_lsp_options);
        app.add_flag("--show-document-symbols", opts.show_document_symbols, "Show symbols in lfortran file")->group(group_lsp_options);

        /*
        * Subcommands:
        */

        initialize_subcommands(*this);
        app.get_formatter()->column_width(25);

        try {
            std::vector<std::string> raw_args;
            if (argv != nullptr) {
                if (argc > 0) {
                    app.name(argv[0]);
                }
                raw_args.reserve(argc > 1 ? static_cast<size_t>(argc - 1) : 0);
                for (int i = 1; i < argc; ++i) {
                    raw_args.emplace_back(argv[i]);
                }
            } else {
                raw_args = args;
            }
            std::vector<std::string> normalized =
                normalize_darwin_linker_args(app, raw_args);
            // CLI11 takes the arguments of a vector from its back
            std::vector<std::string> reversed(
                normalized.rbegin(), normalized.rend());
            app.parse(reversed);
        } catch (const CLI::CallForHelp &) {
            // `--help=<category>`; `--help <word>` is the general help
            std::vector<std::string> help_values = app.get_help_ptr()->results();
            if (!help_values.empty() && help_values.back() != "true") {
                handle_help_category(app, help_values.back());
            }
            throw;
        }

        if (mcmodel_opt->count() > 0) {
            throw lc::LCompilersException(retired_option_error(
                "--mcmodel=" + mcmodel_val, "'--code-model=" + mcmodel_val + "'"));
        }

        // Keep the -D/-U options, warning controls, link inputs, relocation
        // model, and default-kind options in command line order, which the
        // parse order has: one entry per option value
        std::vector<DeprecatedOptionUse> deprecated_uses;
        auto add_linker_arg = [&](const std::string &arg) {
            opts.linker_args.push_back(arg);
            opts.link_inputs.push_back({LinkInput::Kind::LinkerArg, arg});
        };
        const auto &parse_order = app.parse_order();
        auto last_seen = [&](std::initializer_list<const CLI::Option *> candidates) -> const CLI::Option * {
            const CLI::Option *last = nullptr;
            for (const CLI::Option *o : parse_order) {
                for (const CLI::Option *c : candidates) {
                    if (o == c) last = c;
                }
            }
            return last;
        };
        size_t n_defines = 0;
        size_t n_undefines = 0;
        size_t n_warnings = 0;
        size_t n_no_warnings = 0;
        size_t n_warnings_as_errors = 0;
        size_t n_no_warnings_as_errors = 0;
        size_t n_files = 0;
        size_t n_lib_dirs = 0;
        size_t n_libs = 0;
        size_t n_linker_args = 0;
        size_t n_w_flags = 0;
        size_t n_f_flags = 0;
        bool last_int_kind_from_f = false;
        bool last_real_kind_from_f = false;
        for (const CLI::Option *option : parse_order) {
            if (option == define_option) {
                compiler_options.c_preprocessor_macro_options.push_back(
                    {false, defines[n_defines++]});
            } else if (option == undefine_option) {
                compiler_options.c_preprocessor_macro_options.push_back(
                    {true, undefines[n_undefines++]});
            } else if (option == warnings_option || option == no_warnings_option
                    || option == warnings_as_errors_option || option == no_warnings_as_errors_option) {
                const std::string &raw_selector =
                    option == warnings_option ? warnings_args[n_warnings++]
                    : option == no_warnings_option ? no_warnings_args[n_no_warnings++]
                    : option == warnings_as_errors_option ? warnings_as_errors_args[n_warnings_as_errors++]
                    : no_warnings_as_errors_args[n_no_warnings_as_errors++];
                lc::WarningControlKind kind = option == warnings_option ? lc::WarningControlKind::Show
                    : option == no_warnings_option ? lc::WarningControlKind::Hide
                    : option == warnings_as_errors_option ? lc::WarningControlKind::Error
                    : lc::WarningControlKind::NoError;
                std::string selector = raw_selector;
                if (selector == warning_option_global) {
                    selector.clear();
                } else if (!lc::is_warning_selector(selector)) {
                    throw lc::LCompilersException("error: unknown warning '" + selector
                        + "' in '--" + option->get_single_name() + "=" + selector
                        + "'; see '--help=warnings'");
                }
                compiler_options.warning_controls.push_back({kind, selector});
            } else if (option == files_option) {
                opts.link_inputs.push_back(
                    {LinkInput::Kind::File, opts.arg_files[n_files++]});
            } else if (option == library_dir_option) {
                opts.link_inputs.push_back(
                    {LinkInput::Kind::LibraryDir, opts.arg_L[n_lib_dirs++]});
            } else if (option == library_option) {
                opts.link_inputs.push_back(
                    {LinkInput::Kind::Library, opts.arg_l[n_libs++]});
            } else if (option == linker_arg_option) {
                const std::string &arg = linker_arg_args[n_linker_args++];
                if (arg.empty()) {
                    throw lc::LCompilersException(
                        "error: empty linker argument in '--linker-arg'");
                }
                add_linker_arg(arg);
            } else if (option == w_option) {
                const std::string &value = w_flags[n_w_flags++];
                std::string spelling = "-W" + value;
                if (startswith(value, "l,") && value.size() > 2) {
                    std::string payload = value.substr(2);
                    if (payload.front() == ',' || payload.back() == ','
                            || payload.find(",,") != std::string::npos) {
                        throw lc::LCompilersException("error: empty linker argument in '"
                            + spelling + "'; use '--linker-arg=ARG' for each argument");
                    }
                    std::string replacement;
                    for (const std::string &arg : string_split(payload, ",", false)) {
                        add_linker_arg(arg);
                        if (!replacement.empty()) replacement += " ";
                        replacement += "--linker-arg=" + arg;
                    }
                    add_deprecated_use(deprecated_uses, "-Wl",
                        replacement_message(spelling, replacement), false);
                } else if (value == "l" || value == "l,") {
                    throw lc::LCompilersException("error: missing linker arguments in '"
                        + spelling + "'; use '--linker-arg=ARG' for each argument");
                } else {
                    std::string hint = retired_option_hint(spelling);
                    if (!hint.empty()) {
                        throw lc::LCompilersException(retired_option_error(spelling, hint));
                    }
                    throw lc::LCompilersException("error: unsupported option '" + spelling
                        + "'; see '--help=warnings' for the warning options and use '--linker-arg=ARG' for the linker");
                }
            } else if (option == pic_opt) {
                if (arg_pic) {
                    compiler_options.relocation_model = lc::RelocationModel::PIC;
                }
            } else if (option == pie_opt) {
                if (arg_pie) {
                    compiler_options.relocation_model = lc::RelocationModel::PIE;
                }
            } else if (option == default_integer_kind_opt) {
                last_int_kind_from_f = false;
            } else if (option == default_real_kind_opt) {
                last_real_kind_from_f = false;
            } else if (option == f_option && n_f_flags < f_flags.size()) {
                const std::string &f_flag = f_flags[n_f_flags++];
                std::string spelling = "-f" + f_flag;
                if (f_flag == "PIC" || f_flag == "PIE") {
                    compiler_options.relocation_model = f_flag == "PIC"
                        ? lc::RelocationModel::PIC : lc::RelocationModel::PIE;
                    add_deprecated_use(deprecated_uses, spelling,
                        replacement_message(spelling, f_flag == "PIC" ? "--pic" : "--pie"), false);
                } else if (f_flag == "default-integer-8") {
                    last_int_kind_from_f = true;
                    add_deprecated_use(deprecated_uses, spelling,
                        replacement_message(spelling, "--default-integer-kind=8"), false);
                } else if (f_flag == "default-real-8") {
                    last_real_kind_from_f = true;
                    add_deprecated_use(deprecated_uses, spelling,
                        replacement_message(spelling, "--default-real-kind=8"), true);
                } else if (f_flag == "default-double-8") {
                    add_deprecated_use(deprecated_uses, spelling,
                        "'" + spelling + "' is deprecated and has no effect; omit it "
                        "(double precision already stays kind 8, even with '--default-real-kind=8')", true);
                } else {
                    std::string hint = retired_option_hint(spelling);
                    if (!hint.empty()) {
                        throw lc::LCompilersException(retired_option_error(spelling, hint));
                    }
                    throw lc::LCompilersException("error: unsupported option '" + spelling + "'");
                }
            }
        }

        // Deprecated long aliases
        if (march_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--march",
                replacement_message("--march=" + march_opt->results().front(),
                    "--arch=" + march_opt->results().front()), true);
            if (last_seen({arch_opt, march_opt}) == march_opt) {
                compiler_options.march = march_val;
            }
        }
        if (mcpu_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--mcpu",
                replacement_message("--mcpu=" + mcpu_opt->results().front(),
                    "--cpu=" + mcpu_opt->results().front()), true);
            if (last_seen({cpu_opt, mcpu_opt}) == mcpu_opt) {
                compiler_options.mcpu = mcpu_val;
            }
        }
        if (mtune_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--mtune",
                replacement_message("--mtune=" + mtune_opt->results().front(),
                    "--tune=" + mtune_opt->results().front()), true);
            if (last_seen({tune_opt, mtune_opt}) == mtune_opt) {
                compiler_options.mtune = mtune_val;
            }
        }
        if (disable_implicit_typing_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--disable-implicit-typing",
                replacement_message("--disable-implicit-typing", "--no-implicit-typing"), false);
        }
        if (disable_implicit_argument_casting_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--disable-implicit-argument-casting",
                replacement_message("--disable-implicit-argument-casting", "--no-implicit-argument-casting"), true);
        }
        if (disable_realloc_lhs_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--disable-realloc-lhs-arrays",
                replacement_message("--disable-realloc-lhs-arrays", "--no-realloc-lhs-arrays"), true);
        }
        if (generate_object_code_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--generate-object-code",
                replacement_message("--generate-object-code", "--separate-compilation"), true);
        }

        report_deprecated_uses(deprecated_uses, compiler_options.warning_controls,
            opts.option_warnings);

        int opt_fixed_line_length = 0;
        for (const std::string &value : fixed_line_length_args) {
            opt_fixed_line_length = parse_fixed_line_length(value);
        }
        if (fixed_line_length_opt->count() > 0) {
            compiler_options.fixed_form_line_length = opt_fixed_line_length;
        }

        int effective_default_integer_kind = 0;
        if (last_int_kind_from_f) {
            effective_default_integer_kind = 8;
        } else if (default_integer_kind_opt->count() > 0) {
            effective_default_integer_kind = default_integer_kind;
        }
        if (effective_default_integer_kind != 0) {
            compiler_options.po.default_integer_kind = effective_default_integer_kind;
            // Kind 8 integers index arrays of more than 2**31 elements
            if (effective_default_integer_kind == 8) {
                compiler_options.descriptor_index_64 = true;
            }
        }

        int effective_default_real_kind = 0;
        if (last_real_kind_from_f) {
            effective_default_real_kind = 8;
        } else if (default_real_kind_opt->count() > 0) {
            effective_default_real_kind = default_real_kind;
        }
        if (effective_default_real_kind != 0) {
            compiler_options.po.default_real_kind = effective_default_real_kind;
        }

        // Validate every --code-model value; the last one wins
        lc::CodeModel code_model_value = lc::CodeModel::Default;
        for (const std::string &value : code_model_args) {
            code_model_value = parse_code_model("--code-model", value);
        }
        if (code_model_opt->count() > 0) {
            compiler_options.code_model = code_model_value;
        }

        if (compiler_options.code_model != lc::CodeModel::Default
                && opts.arg_backend != "llvm" && opts.arg_backend != "mlir") {
            throw lc::LCompilersException(
                "`--code-model` requires an LLVM-based backend");
        }

        if (!opts.emscripten_settings.empty()
                && ((opts.arg_backend != "llvm" && opts.arg_backend != "mlir")
                    || !startswith(compiler_options.target, "wasm")
                    || !endswith(compiler_options.target, "emscripten"))) {
            throw lc::LCompilersException(
                "error: -s settings require an LLVM-based backend and an emscripten target");
        }

        // With fallthrough, extra positionals after fmt or pywrap land in the
        // main input files, which these subcommands do not use
        if ((*fmt || *pywrap) && !opts.arg_files.empty()) {
            throw CLI::ExtrasError(opts.arg_files);
        }

        if (disable_error_banner) {
            compiler_options.show_error_banner = false;
        }

        if (opts.arg_infer && !opts.arg_standard.empty()) {
            throw lc::LCompilersException("Cannot use --infer and --std at the same time");
        }

        auto set_default = [](const CLI::Option *opt, bool &field, bool value) {
            if (opt->count() == 0) field = value;
        };
        if (opts.arg_standard == "" || opts.arg_standard == "lf") {
            // The default LFortran behavior, do nothing
        } else if (opts.arg_standard == "f23") {
            compiler_options.show_style_suggestions = false;
            compiler_options.implicit_typing = true;
            compiler_options.implicit_argument_casting = true;
            set_default(implicit_interface_opt, compiler_options.implicit_interface, true);
            set_default(print_leading_space_opt, compiler_options.print_leading_space, true);
            set_default(logical_casting_opt, compiler_options.logical_casting, false);
            compiler_options.po.realloc_lhs_arrays = true;
            compiler_options.std_f23_conformance = true;
        } else if (opts.arg_standard == "legacy") {
            // f23
            compiler_options.show_style_suggestions = false;
            compiler_options.implicit_typing = true;
            compiler_options.implicit_argument_casting = true;
            set_default(implicit_interface_opt, compiler_options.implicit_interface, true);
            set_default(print_leading_space_opt, compiler_options.print_leading_space, true);
            set_default(logical_casting_opt, compiler_options.logical_casting, false);

            // legacy options
            set_default(fixed_form_opt, compiler_options.fixed_form, true);
            set_default(legacy_array_sections_opt, compiler_options.legacy_array_sections, true);
            compiler_options.separate_compilation = true;
        } else {
            throw lc::LCompilersException(
                "The option `--std=" + opts.arg_standard + "` is not supported"
            );
        }

        // An explicit setting takes precedence over the preset of `--std`,
        // in either order
        if (auto *o = last_seen({style_suggestions_opt, no_style_suggestions_opt})) {
            compiler_options.show_style_suggestions = (o == style_suggestions_opt)
                ? arg_style_suggestions : !arg_no_style_suggestions;
        }
        if (auto *o = last_seen({implicit_typing_opt, no_implicit_typing_opt, disable_implicit_typing_opt})) {
            compiler_options.implicit_typing = (o == implicit_typing_opt) ? arg_implicit_typing
                : (o == no_implicit_typing_opt ? !arg_no_implicit_typing : !arg_disable_implicit_typing);
        }
        if (auto *o = last_seen({implicit_argument_casting_opt, no_implicit_argument_casting_opt, disable_implicit_argument_casting_opt})) {
            compiler_options.implicit_argument_casting = (o == implicit_argument_casting_opt) ? arg_implicit_argument_casting
                : (o == no_implicit_argument_casting_opt ? !arg_no_implicit_argument_casting : !arg_disable_implicit_argument_casting);
        }
        if (auto *o = last_seen({realloc_lhs_opt, no_realloc_lhs_opt, disable_realloc_lhs_opt})) {
            compiler_options.po.realloc_lhs_arrays = (o == realloc_lhs_opt) ? arg_realloc_lhs
                : (o == no_realloc_lhs_opt ? !arg_no_realloc_lhs : !arg_disable_realloc_lhs);
            opts.explicit_realloc_lhs = true;
        } else if (opts.arg_standard == "f23") {
            opts.explicit_realloc_lhs = true;
        }
        if (auto *o = last_seen({separate_compilation_opt, generate_object_code_opt})) {
            compiler_options.separate_compilation = (o == separate_compilation_opt)
                ? arg_separate_compilation : arg_generate_object_code;
        }

        // Resolve -O levels in command-line order (last wins). -Ofast acts as
        // an alias for --fast; a later -O0/-O1/-O2/-O3/-Os overrides an
        // earlier -Ofast unless --fast was also passed explicitly.
        bool ofast_active = false;
        for (const std::string &level : opts.O_flags) {
            if (level == "0") {
                compiler_options.po.opt_level = lc::OptLevel::O0;
                ofast_active = false;
            } else if (level == "1") {
                compiler_options.po.opt_level = lc::OptLevel::O1;
                ofast_active = false;
            } else if (level == "2") {
                compiler_options.po.opt_level = lc::OptLevel::O2;
                ofast_active = false;
            } else if (level == "3") {
                compiler_options.po.opt_level = lc::OptLevel::O3;
                ofast_active = false;
            } else if (level == "s") {
                compiler_options.po.opt_level = lc::OptLevel::Os;
                ofast_active = false;
            } else if (level == "fast") {
                compiler_options.po.opt_level = lc::OptLevel::O3;
                ofast_active = true;
            }
        }
        if (ofast_active) {
            compiler_options.po.fast = true;
        }

        if (compiler_options.po.fast && compiler_options.po.fast_safe) {
            throw lc::LCompilersException(
                "error: --fast and --fast-safe cannot be used together");
        }
        // --fast-safe is the optimization pipeline of --fast. The checks and
        // the facts that a runtime error cannot happen stay as in Debug.
        if (compiler_options.po.fast_safe) {
            compiler_options.po.fast = true;
        }
        if (compiler_options.po.fast) {
            compiler_options.po.opt_level = lc::OptLevel::O3;
        }
        bool explicit_bounds_on = array_bounds_checking->count() > 0;
        bool explicit_bounds_off = no_array_bounds_checking->count() > 0;
        opts.explicit_bounds_checking = explicit_bounds_on || explicit_bounds_off;
        if (explicit_bounds_on && explicit_bounds_off) {
            throw lc::LCompilersException(
                "error: --array-bounds-checking and --no-array-bounds-checking"
                " cannot be used together");
        }
        // An explicit bounds flag wins over the mode. Otherwise --fast turns
        // every check off and --fast-safe leaves them on.
        if (explicit_bounds_off ||
                (!explicit_bounds_on && compiler_options.po.fast
                    && !compiler_options.po.fast_safe)) {
            compiler_options.po.bounds_checking = false;
            compiler_options.po.strict_bounds_checking = false;
        }

        opts.explicit_color = opts.arg_no_color || color_opt->count() > 0;
        if (opts.arg_no_color) {
            opts.arg_color = "never";
        }
        // Decided when the program runs, so that the object code does not
        // depend on where the compiler's output goes.
        compiler_options.use_stacktrace_colors = opts.arg_color != "never";
        if (kernel->parsed()) {
            // The kernel's client renders the colors: Jupyter, or the
            // prompt, which passes the `--color` it resolved.
            compiler_options.use_colors = resolve_colors(opts.arg_color, {});
        } else if (opts.show_prescan || opts.show_tokens || opts.show_ast
                || opts.show_asr || opts.show_ast_f90) {
            // Diagnostics go to stderr, the AST/ASR to stdout.
            compiler_options.use_colors = resolve_colors(opts.arg_color,
                {stderr, stdout});
        } else {
            compiler_options.use_colors = resolve_colors(opts.arg_color,
                {stderr});
        }
        // `fmt` and `mod --show-asr` color only what they write to stdout.
        if (!opts.arg_fmt_no_color) {
            opts.arg_fmt_no_color = !resolve_colors(opts.arg_color, {stdout});
        }
        if (!opts.arg_mod_no_color) {
            opts.arg_mod_no_color = !resolve_colors(opts.arg_color, {stdout});
        }
        compiler_options.use_runtime_colors = opts.arg_runtime_color;
        compiler_options.indent = !opts.arg_no_indent;
        compiler_options.prescan = !opts.arg_no_prescan;
        // set openmp in pass options
        compiler_options.po.openmp = compiler_options.openmp;
        compiler_options.po.c_long_double_kind
            = LCompilers::get_c_long_double_kind(compiler_options.target);
        compiler_options.po.c_pointer_kind
            = LCompilers::get_c_pointer_kind(compiler_options.target);
        // The passes need to know too: a module compiled into an object file
        // of its own is defined there, so a translation unit that only uses
        // it must not define anything of the module itself.
        compiler_options.po.separate_compilation =
            compiler_options.separate_compilation;

        // set gpu offloading in pass options
        if (compiler_options.gpu_backend == "metal") {
            compiler_options.po.gpu_offload_metal = true;
        } else if (compiler_options.gpu_backend == "cuda") {
            compiler_options.po.gpu_offload_cuda = true;
            compiler_options.po.gpu_cuda_warps = true;
        } else if (compiler_options.gpu_backend == "cuda_cpu") {
            // Same ASR pass and same device code generation as cuda; only the
            // toolchain that compiles and runs the device code differs.
            compiler_options.gpu_backend = "cuda";
            compiler_options.po.gpu_offload_cuda = true;
            compiler_options.gpu_cpu_emulation = true;
            if (compiler_options.device_compiler == "nvcc") {
                // Not overridden by --device-compiler, so use a host
                // compiler. The generated device code is C++, so the driver
                // has to be the C++ one: `cc` is a C compiler on some
                // toolchains and then has no C++ front end to call at all.
                compiler_options.device_compiler = "c++";
            }
        } else if (compiler_options.gpu_backend == "hip") {
            // HIP is CUDA C++ for AMD GPUs: the same ASR passes and the same
            // device code generation as cuda, compiled by ROCm's HIP driver,
            // with the GPU runtime on HIP.
            compiler_options.gpu_backend = "cuda";
            compiler_options.po.gpu_offload_cuda = true;
            compiler_options.po.gpu_offload_hip = true;
            compiler_options.gpu_hip = true;
            if (compiler_options.device_compiler == "nvcc") {
                compiler_options.device_compiler = "hipcc";
            }
        } else if (!compiler_options.gpu_backend.empty()) {
            throw lc::LCompilersException(
                "The GPU backend `" + compiler_options.gpu_backend
                + "` is not supported; supported values: metal, cuda, "
                "cuda_cpu, hip"
            );
        }
        {
            std::string message;
            if (!lc::gpu_loop_transforms_valid(
                    compiler_options.po.gpu_loop_transforms, message)) {
                throw lc::LCompilersException(message);
            }
        }

        // Parse and validate --fpe-trap values, build bitmask
        if (!fpe_traps_str.empty()) {
            std::string token;
            std::istringstream stream(fpe_traps_str);
            while (std::getline(stream, token, ',')) {
                // Trim whitespace
                token.erase(0, token.find_first_not_of(" \t"));
                token.erase(token.find_last_not_of(" \t") + 1);
                if (token == "invalid")        compiler_options.fpe_traps |= lc::LCOMPILERS_FE_INVALID;
                else if (token == "zero")      compiler_options.fpe_traps |= lc::LCOMPILERS_FE_ZERO;
                else if (token == "overflow")  compiler_options.fpe_traps |= lc::LCOMPILERS_FE_OVERFLOW;
                else if (token == "underflow") compiler_options.fpe_traps |= lc::LCOMPILERS_FE_UNDERFLOW;
                else if (token == "inexact")   compiler_options.fpe_traps |= lc::LCOMPILERS_FE_INEXACT;
                else if (token == "denormal")  compiler_options.fpe_traps |= lc::LCOMPILERS_FE_DENORMAL;
                else {
                    throw lc::LCompilersException(
                        "Invalid --fpe-trap value '" + token + "'. "
                        "Valid values are: invalid, zero, overflow, underflow, inexact, denormal"
                    );
                }
            }
        }

        // if it's the only file, then we use that file
        // to set the compiler_options
        if (opts.arg_files.size() > 0) {
            auto is_fortran_source = [](const std::string &file) {
                return endswith(file, ".f90") || endswith(file, ".f") ||
                    endswith(file, ".F90") || endswith(file, ".F");
            };
            size_t asr_file_count = 0;
            std::string asr_file;
            for (const std::string &file : opts.arg_files) {
                if (endswith(file, ".asr")) {
                    asr_file_count++;
                    asr_file = file;
                }
            }
            if (opts.from_asr) {
                opts.arg_file = opts.arg_files[0];
                for (size_t i = 1; i < opts.arg_files.size(); i++) {
                    if (is_fortran_source(opts.arg_files[i]) ||
                            endswith(opts.arg_files[i], ".asr") ||
                            endswith(opts.arg_files[i], ".ll")) {
                        throw lc::LCompilersException(
                            "ASR input cannot be mixed with another source file");
                    }
                }
            } else if (asr_file_count > 0) {
                if (asr_file_count != 1) {
                    throw lc::LCompilersException(
                        "Exactly one ASR input file is supported");
                }
                for (const std::string &file : opts.arg_files) {
                    if (file != asr_file &&
                            (is_fortran_source(file) || endswith(file, ".ll"))) {
                        throw lc::LCompilersException(
                            "ASR input cannot be mixed with another source file");
                    }
                }
                opts.from_asr = true;
                opts.arg_file = asr_file;
            } else {
                opts.arg_file = opts.arg_files[0];
                for (const auto& file : opts.arg_files) {
                    if (is_fortran_source(file)) {
                        opts.arg_file = file;
                        break;
                    }
                }
            }
        }

        compiler_options.infer_mode = opts.arg_infer;

        if (arg_no_style_suggestions && arg_style_suggestions) {
            throw lc::LCompilersException("Cannot use --no-style-suggestions and --style-suggestions at the same time");
        }

        if ((arg_disable_implicit_typing || arg_no_implicit_typing) && arg_implicit_typing) {
            std::string neg = arg_disable_implicit_typing
                ? "--disable-implicit-typing" : "--no-implicit-typing";
            throw lc::LCompilersException("Cannot use " + neg + " and --implicit-typing at the same time");
        }

        if ((arg_disable_implicit_argument_casting || arg_no_implicit_argument_casting)
                && arg_implicit_argument_casting) {
            std::string neg = arg_disable_implicit_argument_casting
                ? "--disable-implicit-argument-casting" : "--no-implicit-argument-casting";
            throw lc::LCompilersException("Cannot use " + neg + " and --implicit-argument-casting at the same time");
        }

        // The source file whose extension selects the fixed form and
        // preprocessing below: fmt and pywrap take their own file
        std::string source_file = opts.arg_file;
        if (*fmt) {
            source_file = opts.arg_fmt_file;
        } else if (*pywrap) {
            source_file = opts.arg_pywrap_file;
        }

        // Decide if a file is fixed format based on the extension
        // Gfortran does the same thing
        opts.fixed_form_explicit = fixed_form_opt->count() > 0
            || opts.arg_standard == "legacy";
        opts.cpp_explicit = opts.cpp || opts.no_cpp;

        if (opts.cpp && opts.no_cpp) {
            throw LCompilers::LCompilersException("Cannot use --cpp and --no-cpp at the same time");
        }

        compiler_options = opts.compiler_options_for_file(source_file);

        // Propagate descriptor_index_64 to PassOptions
        if (compiler_options.descriptor_index_64) {
            compiler_options.po.descriptor_index_64 = true;
        }
    }

} // namespace LCompilers::CommandLineInterface
