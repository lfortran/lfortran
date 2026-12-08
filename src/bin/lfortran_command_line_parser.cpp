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
#include <bin/lfortran_option_docs.h>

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

    namespace {

    bool has_suffix(const std::string &path, const std::vector<std::string> &suffixes) {
        return std::any_of(suffixes.begin(), suffixes.end(),
            [&](const std::string &suffix) { return endswith(path, suffix); });
    }

    } // namespace

    bool is_fixed_form_source_file(const std::string &path) {
        return has_suffix(path, {".f", ".for", ".ftn", ".fpp",
            ".F", ".FOR", ".FTN", ".FPP"});
    }

    bool is_preprocessed_source_file(const std::string &path) {
        return has_suffix(path, {".fpp", ".F", ".FOR", ".FTN", ".FPP",
            ".F90", ".F95", ".F03", ".F08", ".F18", ".F23"});
    }

    bool is_fortran_source_file(const std::string &path) {
        return is_fixed_form_source_file(path) || is_preprocessed_source_file(path)
            || has_suffix(path, {".f90", ".f95", ".f03", ".f08", ".f18", ".f23"});
    }

    CompilerOptions LFortranCommandLineOpts::compiler_options_for_file(
            const std::string &source_file) const {
        CompilerOptions co = compiler_options;
        if (!fixed_form_explicit) {
            if (fixed_form_infer) {
                co.fixed_form = is_fixed_form_source_file(source_file);
            } else {
                co.fixed_form = false;
            }
        }
        if (cpp) {
            co.c_preprocessor = true;
        } else if (no_cpp) {
            co.c_preprocessor = false;
        } else if (cpp_infer) {
            co.c_preprocessor = is_preprocessed_source_file(source_file);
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

    // The name of an option in the help. Positive names only (`!--no-*`
    // negations are omitted because the footer documents `--no-<flag>`).
    // Warning options take their optional selector only after `=`.
    static std::string help_option_name(const CLI::Option *opt) {
        std::vector<std::string> names;
        for (const std::string &s : opt->get_snames()) {
            names.push_back("-" + s);
        }
        for (const std::string &l : opt->get_lnames()) {
            if (opt->check_fname(l)) {
                std::string fval = opt->get_flag_value(l, "");
                if (fval == "false") {
                    continue;
                }
                if (fval == warning_option_global) {
                    names.push_back("--" + l + "[=W]");
                    continue;
                }
            }
            names.push_back("--" + l);
        }
        if (names.empty()) {
            std::string name = opt->get_name(false, true);
            size_t brace = name.find('{');
            if (brace != std::string::npos) {
                name = name.substr(0, brace) + "[=W]";
            }
            return name;
        }
        return CLI::detail::join(names, ",");
    }

    class LFortranHelpFormatter : public CLI::Formatter {
    public:
        LFortranHelpFormatter() {
            // 2-space indent + up to 24-char option label + 2-space gutter = 28.
            // Leaves 52 columns for single-line descriptions on an 80-col terminal.
            column_width(28);
        }

        std::string make_option_name(const CLI::Option *opt,
                bool is_positional) const override {
            if (is_positional) {
                return CLI::Formatter::make_option_name(opt, is_positional);
            }
            return help_option_name(opt);
        }

        std::string make_option_opts(const CLI::Option *opt) const override {
            if (opt->get_expected_max() == 0) {
                return "";
            }
            std::string tname = opt->get_type_name();
            size_t colon = tname.find(':');
            if (colon != std::string::npos) {
                tname.resize(colon);
            }
            if (tname.empty()) {
                return "";
            }
            return " " + tname;
        }

        // Layout for an 80-column terminal: the name column is
        // column_width() wide and the description is word-wrapped into the
        // remaining columns if it ever exceeds 52 characters.
        std::string make_option(const CLI::Option *opt,
                bool is_positional) const override {
            static const std::size_t total_width = 80;
            const std::size_t wid = get_column_width();
            const std::string name = "  " + make_option_name(opt, is_positional)
                + make_option_opts(opt);
            const std::string desc = make_option_desc(opt);
            std::ostringstream out;
            if (desc.empty()) {
                out << name << "\n";
                return out.str();
            }
            const std::size_t desc_width = total_width - wid;
            std::vector<std::string> lines;
            std::string line;
            std::istringstream words(desc);
            std::string word;
            while (words >> word) {
                if (line.empty()) {
                    line = word;
                } else if (line.size() + 1 + word.size() <= desc_width) {
                    line += " " + word;
                } else {
                    lines.push_back(line);
                    line = word;
                }
            }
            if (!line.empty()) {
                lines.push_back(line);
            }
            if (name.size() + 2 <= wid) {
                out << name;
                out << std::string(wid - name.size(), ' ');
                out << lines[0] << "\n";
                for (std::size_t i = 1; i < lines.size(); i++) {
                    out << std::string(wid, ' ') << lines[i] << "\n";
                }
            } else {
                out << name << "\n";
                for (const std::string &l : lines) {
                    out << std::string(wid, ' ') << l << "\n";
                }
            }
            return out.str();
        }
    };

    static void print_group(const CLI::App &app, const std::string &group_name) {
        std::cout << group_name << ":\n";
        auto fmt = std::static_pointer_cast<CLI::Formatter>(app.get_formatter());
        for (const auto *opt : app.get_options([&group_name](const CLI::Option *o) {
            return o->get_group() == group_name;
        })) {
            std::cout << fmt->make_option(opt, false);
        }
    }

    // `--help=warnings`: the warning options, and the warnings and groups
    // that they select
    static void print_warnings_help(const CLI::App &app,
                                    const std::string &group_name) {
        print_group(app, group_name);
        std::cout << "\nNegated forms:\n"
                  << "  --no-warnings[=W]         Do not report warning(s) (all without W)\n"
                  << "  --no-warnings-as-errors[=W]\n"
                  << "                            Keep warning(s) as warnings (all without W)\n";
        std::cout << "\nWarnings (the W selector of the options above):\n";
        for (const lc::WarningInfo &info : lc::warning_infos()) {
            std::string state = info.name == lc::WarningName::DeprecatedOption
                ? "default: on, except quiet aliases"
                : "default: on";
            std::cout << "  " << std::left << std::setw(26) << info.selector
                      << info.description << " (" << state << ")\n";
        }
        std::cout << "\nGroups:\n";
        for (const lc::WarningGroupInfo &group : lc::warning_groups()) {
            std::cout << "  " << std::left << std::setw(26) << group.selector
                      << group.description << "\n";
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
        // 1. Exact category match (e.g., --help=warnings, --help=pass, --help=optimization)
        for (const auto &group_name : groups) {
            std::string key = group_key(group_name);
            if (query == "warnings" && key == "warning") {
                print_warnings_help(app, group_name);
                std::exit(0);
            }
            if (key == query) {
                print_group(app, group_name);
                std::exit(0);
            }
        }
        // 2. Option match (e.g., --help=fast, --help=-O, --help=O, --help=--pass)
        if (const CLI::Option *opt = find_option_for_help(app, help_arg)) {
            std::cout << format_option_help_terminal(app, opt);
            std::exit(0);
        }
        // 3. Category prefix match (e.g., --help=opt, --help=lang)
        for (const auto &group_name : groups) {
            std::string key = group_key(group_name);
            if (!query.empty() && key.rfind(query, 0) == 0) {
                print_group(app, group_name);
                std::exit(0);
            }
        }
        std::cerr << "Unknown help topic: " << help_arg << "\n";
        std::cerr << "Use --help=<option> (e.g., --help=fast) or --help=<category>.\n";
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

    auto LFortranCommandLineParser::parse() -> void {
        CompilerOptions &compiler_options = opts.compiler_options;
        compiler_options.po.runtime_library_dir = LCompilers::LFortran::get_runtime_library_dir();
        if (try_fast_compile_only_parse(argc, argv, *this)) {
            return;
        }

        std::string group_optimization_options = "Optimization Options";
        std::string group_warning_options = "Warning Options";
        std::string group_language_options = "Language Options";
        std::string group_preprocessing_options = "Preprocessing Options";
        std::string group_output_debugging_options = "Output and Debugging Options";
        std::string group_pass_transformation_options = "Pass and Transformation Options";
        std::string group_backend_codegen_options = "Backend and Codegen Options";
        std::string group_symbol_lookup_options = "Symbol and Lookup Options";
        std::string group_miscellaneous_options = "Miscellaneous Options";
        std::string group_lsp_options = "LSP Options";
        // Temporary spellings and hidden options are in this group, which
        // the help does not list
        const std::string group_hidden = "";

        std::vector<std::string> warnings_args;
        std::vector<std::string> no_warnings_args;
        std::vector<std::string> warnings_as_errors_args;
        std::vector<std::string> no_warnings_as_errors_args;
        bool arg_bounds_check = true;
        bool arg_fast_math = true;
        bool arg_style_suggestions = true;
        bool arg_error_banner = true;
        bool arg_prescan = true;
        bool arg_indent = true;
        bool arg_loc = true;
        bool arg_member_names = true;
        bool arg_cpp = false;
        bool arg_pic = false;
        bool arg_pie = false;
        int default_integer_kind = 0;
        int default_real_kind = 0;
        std::vector<std::string> fixed_line_length_args;
        std::string fpe_traps_str;
        std::vector<std::string> mangle_args;
        std::string march_val, mcpu_val, mtune_val, mcmodel_val;
        std::vector<std::string> defines;
        std::vector<std::string> undefines;
        std::vector<std::string> w_flags;
        std::vector<std::string> f_flags;
        std::vector<std::string> code_model_args;
        std::vector<std::string> linker_arg_args;

        // Alias backing variables (hidden from --help)
        bool alias_generate_object_code = false;
        bool alias_disable_implicit_typing = false;
        bool alias_implicit_arg_cast = false;
        bool alias_no_implicit_arg_cast = false;
        bool alias_disable_implicit_arg_cast = false;
        bool alias_disable_realloc_lhs = false;
        bool alias_bounds_check = false;
        bool alias_no_bounds_check = false;
        bool alias_strict_bounds_check = false;
        bool alias_print_targets = false;
        bool alias_print_c_include_dir = false;
        bool alias_show_gpu_kernel_source = false;
        bool alias_dump_all_passes = false;
        bool alias_dump_all_passes_fortran = false;
        bool alias_verify_all_passes = false;
        bool alias_clean_temp = false;
        bool alias_with_intrinsic_mods = false;
        bool alias_print_leading_space = false;
        bool alias_gpu_allow_cpu_fallback = false;
        int64_t alias_internal_proc_thunks = 8;
        std::string alias_device_compiler;
        std::string alias_gpu_loop_transforms;
        int64_t alias_gpu_split_min_iterations = 0;
        bool alias_module_mangling = false;
        bool alias_intrinsic_module_mangling = false;
        bool alias_global_mangling = false;
        bool alias_intrinsic_mangling = false;
        bool alias_all_mangling = false;
        bool alias_bindc_mangling = false;
        bool alias_apply_fortran_mangling = false;
        bool alias_mangle_underscore = false;
        bool alias_mangle_underscore_external = false;

        app.formatter(std::make_shared<LFortranHelpFormatter>());
        app.footer("Note: Boolean and warning flags accept --no-<flag> to negate.\n"
                   "Use --help=<option> or --help=<category> for detailed help.");

        bool dump_cli_docs_json_flag = false;
        app.add_flag("--dump-cli-docs-json", dump_cli_docs_json_flag,
            "Dump CLI option documentation as JSON and exit")->group(group_hidden);

        auto add_bool_flag = [&](const std::string &name, bool &target,
                const std::string &desc, const std::string &group) -> CLI::Option * {
            std::string bare = name.substr(2);
            return app.add_flag("--" + bare + ",!--no-" + bare, target, desc)
                ->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)
                ->group(group);
        };

        // Standard driver options
        CLI::Option *files_option = app.add_option("files", opts.arg_files, "Source files");
        app.add_flag("-S", opts.arg_S, "Emit assembly; do not assemble or link");
        app.add_flag("-c", opts.arg_c, "Compile and assemble; do not link");
        app.add_option("-o", compiler_options.arg_o, "Write output to FILE")->type_name("FILE");
        app.add_flag("-v", opts.arg_v, "Print executed commands and verbose output");
        app.add_flag("-E", opts.arg_E, "Preprocess only; do not compile or link");
        CLI::Option *library_option = app.add_option("-l", opts.arg_l, "Link with library LIB")->allow_extra_args(false)->type_name("LIB");
        CLI::Option *library_dir_option = app.add_option("-L", opts.arg_L, "Add DIR to library search path")->allow_extra_args(false)->type_name("DIR");
        app.add_option("-I", compiler_options.po.include_dirs, "Add DIR to include and .mod search path")->allow_extra_args(false)->type_name("DIR");
        app.add_option("-J", compiler_options.po.mod_files_dir, "Directory to write and search .mod files")->type_name("DIR");
        app.add_flag("-g", compiler_options.emit_debug_info, "Emit debugging information");
        CLI::Option *define_option = app.add_option("-D", defines, "Define MACRO[=VALUE] (default: 1)")->allow_extra_args(false)->type_name("MACRO");
        CLI::Option *undefine_option = app.add_option("-U", undefines, "Undefine MACRO (ordered with -D)")->allow_extra_args(false)->type_name("MACRO");
        app.add_flag("--version", opts.arg_version, "Display compiler version and exit");
        app.add_option("--connect", opts.connect, "Connect prompt to Jupyter kernel FILE")->type_name("FILE");
        app.add_option("--fpe-trap", fpe_traps_str, "Trap FPEs (invalid,zero,overflow,underflow,...)")->type_name("LIST");

        // Temporary -W and -f compatibility handlers (hidden from --help)
        CLI::Option *w_option = app.add_option("-W", w_flags,
            "Temporary spellings of linker options")->allow_extra_args(false)->group(group_hidden);
        CLI::Option *f_option = app.add_option("-f", f_flags,
            "Temporary spellings of codegen and kind options")->allow_extra_args(false)->group(group_hidden);

        // Optimization Options (prefer --fast / --fast-safe / --no-fast-math over -O)
        CLI::Option *fast_opt = add_bool_flag("--fast", compiler_options.po.fast, "Recommended release mode (best host performance)", group_optimization_options);
        add_bool_flag("--fast-safe", compiler_options.po.fast_safe, "Optimize like --fast with runtime checks on", group_optimization_options);
        add_bool_flag("--fast-math", arg_fast_math, "Allow fast-math under --fast (default: on)", group_optimization_options);
        CLI::Option *bounds_check_opt = add_bool_flag("--bounds-check", arg_bounds_check, "Check array bounds at runtime (default: on)", group_optimization_options);
        CLI::Option *strict_bounds_check_opt = add_bool_flag("--strict-bounds-check", compiler_options.po.strict_bounds_checking, "Require exact array sizes in calls", group_optimization_options);
        add_bool_flag("--stack-arrays", compiler_options.po.stack_arrays, "Allocate arrays on the stack", group_optimization_options);
        CLI::Option *O_opt = app.add_option("-O", opts.O_flags, "LLVM opt level 0-3,s,fast (prefer --fast)")
            ->allow_extra_args(false)->type_name("LEVEL")
            ->check(CLI::IsMember({"0", "1", "2", "3", "s", "fast"}))
            ->group(group_optimization_options);

        // Warning Options
        const std::string global_flag = "{" + warning_option_global + "}";
        CLI::Option *warnings_option = app.add_flag("--warnings" + global_flag, warnings_args,
            "Enable warning(s); see --help=warnings")->group(group_warning_options);
        CLI::Option *no_warnings_option = app.add_flag("--no-warnings" + global_flag, no_warnings_args,
            "Disable warning(s)")->group(group_hidden);
        CLI::Option *warnings_as_errors_option = app.add_flag("--warnings-as-errors" + global_flag, warnings_as_errors_args,
            "Treat reported warning(s) as errors")->group(group_warning_options);
        CLI::Option *no_warnings_as_errors_option = app.add_flag("--no-warnings-as-errors" + global_flag, no_warnings_as_errors_args,
            "Keep reported warning(s) as warnings")->group(group_hidden);
        CLI::Option *style_suggestions_opt = add_bool_flag("--style-suggestions", arg_style_suggestions, "Report style suggestions (default: on)", group_warning_options);
        add_bool_flag("--error-banner", arg_error_banner, "Show error banner (default: on)", group_warning_options);
        app.add_option("--error-format", compiler_options.error_format, "Error output format: human, short (default: human)")
            ->check(CLI::IsMember({"human", "short"}))
            ->type_name("FMT")->group(group_warning_options);

        // Language Options
        app.add_option("--std", opts.arg_standard, "Standard mode: lf, f23, legacy (default: lf)")->type_name("STD")->group(group_language_options);
        add_bool_flag("--infer", opts.arg_infer, "Enable type inference mode", group_language_options);
        CLI::Option *fixed_form_opt = add_bool_flag("--fixed-form", compiler_options.fixed_form, "Parse source as fixed-form Fortran", group_language_options);
        add_bool_flag("--fixed-form-infer", opts.fixed_form_infer, "Infer fixed form from file extension", group_language_options);
        CLI::Option *fixed_line_length_opt = app.add_option("--fixed-line-length", fixed_line_length_args,
            "Fixed-form line length (>=7 or none; default: 72)")
            ->allow_extra_args(false)->type_name("N")->group(group_language_options);
        CLI::Option *implicit_typing_opt = add_bool_flag("--implicit-typing", compiler_options.implicit_typing, "Allow implicit typing", group_language_options);
        CLI::Option *implicit_interface_opt = add_bool_flag("--implicit-interface", compiler_options.implicit_interface, "Allow implicit procedure interfaces", group_language_options);
        CLI::Option *implicit_arg_cast_opt = add_bool_flag("--implicit-arg-casting", compiler_options.implicit_argument_casting, "Allow implicit argument type casting", group_language_options);
        CLI::Option *logical_cast_opt = add_bool_flag("--logical-casting", compiler_options.logical_casting, "Allow implicit logical/integer casting", group_language_options);
        add_bool_flag("--logical-short-circuit", compiler_options.po.logical_short_circuit, "Short-circuit logical .and./.or. evaluation", group_language_options);
        CLI::Option *realloc_lhs_opt = add_bool_flag("--realloc-lhs-arrays", compiler_options.po.realloc_lhs_arrays, "Reallocate LHS arrays on assignment", group_language_options);
        CLI::Option *legacy_array_sections_opt = add_bool_flag("--legacy-array-sections", compiler_options.legacy_array_sections, "Allow passing array elements as sections", group_language_options);
        CLI::Option *default_integer_kind_opt = app.add_option("--default-integer-kind", default_integer_kind,
            "Default integer kind: 4 or 8 (8 sets 64-bit idx)")
            ->check(CLI::IsMember({4, 8}))
            ->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)
            ->type_name("N")->group(group_language_options);
        CLI::Option *default_real_kind_opt = app.add_option("--default-real-kind", default_real_kind,
            "Default real kind: 4 or 8 (double stays 8)")
            ->check(CLI::IsMember({4, 8}))
            ->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)
            ->type_name("N")->group(group_language_options);
        add_bool_flag("--descriptor-index-64", compiler_options.descriptor_index_64, "Use 64-bit indices in array descriptors", group_language_options);
        add_bool_flag("--coarray", compiler_options.po.coarray, "Enable Fortran coarrays", group_language_options);
        app.add_option("--coarray-lib-dir", compiler_options.coarray_lib_dir, "Coarray runtime library directory (or 'none')")->type_name("DIR")->group(group_language_options);

        // Preprocessing Options
        CLI::Option *cpp_opt = add_bool_flag("--cpp", arg_cpp, "Enable C preprocessor", group_preprocessing_options);
        add_bool_flag("--cpp-infer", opts.cpp_infer, "Infer C preprocessing from file extension", group_preprocessing_options);
        add_bool_flag("--prescan", arg_prescan, "Prescan source before parsing (default: on)", group_preprocessing_options);
        app.add_flag("--show-prescan", opts.show_prescan, "Show prescanned source and exit")->group(group_preprocessing_options);

        // Output and Debugging Options
        app.add_flag("--show-tokens", opts.show_tokens, "Show tokens and exit")->group(group_output_debugging_options);
        app.add_flag("--show-ast", opts.show_ast, "Show AST and exit")->group(group_output_debugging_options);
        app.add_flag("--show-ast-f90", opts.show_ast_f90, "Show Fortran reconstructed from AST and exit")->group(group_output_debugging_options);
        app.add_flag("--show-asr", opts.show_asr, "Show ASR and exit")->group(group_output_debugging_options);
        app.add_flag("--show-llvm", opts.show_llvm, "Show LLVM IR and exit")->group(group_output_debugging_options);
        app.add_flag("--show-mlir", opts.show_mlir, "Show MLIR and exit")->group(group_output_debugging_options);
        app.add_flag("--show-llvm-from-mlir", opts.show_llvm_from_mlir, "Show LLVM IR lowered from MLIR and exit")->group(group_output_debugging_options);
        app.add_flag("--show-c", opts.show_c, "Show translated C source and exit")->group(group_output_debugging_options);
        app.add_flag("--show-cpp", opts.show_cpp, "Show translated C++ source and exit")->group(group_output_debugging_options);
        app.add_flag("--show-asm", opts.show_asm, "Show assembly and exit")->group(group_output_debugging_options);
        app.add_flag("--show-wat", opts.show_wat, "Show WebAssembly Text (WAT) and exit")->group(group_output_debugging_options);
        app.add_flag("--show-julia", opts.show_julia, "Show translated Julia source and exit")->group(group_output_debugging_options);
        app.add_flag("--show-lean", opts.show_lean, "Show translated Lean 4 source and exit")->group(group_output_debugging_options);
        app.add_flag("--show-fortran", opts.show_fortran, "Show Fortran generated from ASR and exit")->group(group_output_debugging_options);
        app.add_flag("--show-gpu-kernel", opts.show_gpu_kernel_source, "Show GPU kernel source for --gpu and exit")->group(group_output_debugging_options);
        app.add_flag("--show-targets", opts.print_targets, "Show registered LLVM targets and exit")->group(group_output_debugging_options);
        app.add_flag("--show-c-include-dir", opts.print_c_include_dir, "Show ISO_Fortran_binding.h directory and exit")->group(group_output_debugging_options);
        add_bool_flag("--show-stacktrace", compiler_options.show_stacktrace, "Show internal stacktrace on compiler errors", group_output_debugging_options);
        app.add_flag("--from-asr", opts.from_asr, "Parse input file as ASR text")->group(group_output_debugging_options);
        app.add_flag("--verify-asr", opts.verify_asr, "Parse and verify ASR text without passes")->group(group_output_debugging_options);
        CLI::Option *intrinsic_mods_opt = add_bool_flag("--intrinsic-mods", compiler_options.po.with_intrinsic_mods, "Include intrinsic modules in ASR output", group_output_debugging_options);
        CLI::Option *color_opt = app.add_option("--color", opts.arg_color,
            "Color output: auto, always, never (default: auto)")
            ->check(CLI::IsMember({"auto", "always", "never"}))
            ->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)
            ->type_name("MODE")->group(group_output_debugging_options);
        add_bool_flag("--runtime-color", opts.arg_runtime_color, "Color runtime error messages", group_output_debugging_options);
        add_bool_flag("--indent", arg_indent, "Indent printed AST/ASR (default: on)", group_output_debugging_options);
        add_bool_flag("--loc", arg_loc, "Include source locations in JSON (default: on)", group_output_debugging_options);
        add_bool_flag("--member-names", arg_member_names, "Include member names in EDN (default: on)", group_output_debugging_options);
        add_bool_flag("--tree", compiler_options.po.tree, "Print AST/ASR as a tree", group_output_debugging_options);
        add_bool_flag("--json", compiler_options.po.json, "Print AST/ASR as JSON", group_output_debugging_options);
        add_bool_flag("--clojure", compiler_options.po.clojure, "Print lossless ASR in Clojure/EDN format", group_output_debugging_options);
        add_bool_flag("--visualize", compiler_options.po.visualize, "Generate interactive HTML AST/ASR visualization", group_output_debugging_options);
        add_bool_flag("--time-report", compiler_options.time_report, "Show compilation timing report", group_output_debugging_options);
        add_bool_flag("--save-temps", opts.save_temps, "Keep temporary build directory and print path", group_output_debugging_options);
        app.add_flag("--clean-temps", opts.clean_temp, "Remove stale temp directories and exit")->group(group_output_debugging_options);

        // Pass and Transformation Options
        app.add_option("--pass", opts.arg_pass, "Run only specified comma-separated ASR pass(es)")->type_name("PASS")->group(group_pass_transformation_options);
        app.add_option("--skip-pass", opts.skip_pass, "Skip comma-separated ASR pass(es) in pipeline")->type_name("PASS")->group(group_pass_transformation_options);
        CLI::Option *verify_passes_opt = add_bool_flag("--verify-passes", compiler_options.po.verify_all_passes, "Verify ASR invariants after every pass", group_pass_transformation_options);
        CLI::Option *dump_passes_opt = add_bool_flag("--dump-passes", compiler_options.po.dump_all_passes, "Dump ASR after each pass to files", group_pass_transformation_options);
        CLI::Option *dump_passes_f90_opt = add_bool_flag("--dump-passes-f90", compiler_options.po.dump_fortran, "Dump Fortran after each pass to files", group_pass_transformation_options);
        add_bool_flag("--cumulative", compiler_options.po.pass_cumulative, "Run passes cumulatively up to --pass", group_pass_transformation_options);
        CLI::Option *max_proc_thunks_opt = app.add_option("--max-proc-thunks",
            compiler_options.po.internal_procedure_thunks,
            "Max active internal procedure thunks (default: 8)")
            ->check(CLI::Range(int64_t(1), int64_t(1000000)))
            ->type_name("INT")->group(group_pass_transformation_options);
        app.add_option("--mangle", mangle_args,
            "Mangle: mod,global,intrinsic,bindc,fortran,all,...")
            ->allow_extra_args(false)->type_name("LIST")->group(group_pass_transformation_options);

        // Backend and Codegen Options
        app.add_option("--backend", opts.arg_backend, "Target backend: llvm,c,cpp,x86,wasm,fortran,...")->type_name("NAME")->group(group_backend_codegen_options);
        add_bool_flag("--openmp", compiler_options.openmp, "Enable OpenMP support", group_backend_codegen_options);
        app.add_option("--openmp-lib-dir", compiler_options.openmp_lib_dir, "Path to OpenMP runtime library directory")->type_name("DIR")->group(group_backend_codegen_options);
        add_bool_flag("--rtlib", compiler_options.rtlib, "Include full runtime library in LLVM IR", group_backend_codegen_options);
        CLI::Option *separate_compilation_opt = add_bool_flag("--separate-compilation", compiler_options.separate_compilation, "Compile modules separately into .o files", group_backend_codegen_options);
        CLI::Option *linker_arg_option = app.add_option("--linker-arg", linker_arg_args,
            "Pass ARG to linker in order (repeatable)")
            ->allow_extra_args(false)->type_name("ARG")->group(group_backend_codegen_options);
        add_bool_flag("--static", opts.static_link, "Create a static executable", group_backend_codegen_options);
        add_bool_flag("--shared", opts.shared_link, "Create a shared library", group_backend_codegen_options);
        app.add_option("--linker", opts.linker, "LLVM linker: lld (default), clang, or gcc")->type_name("NAME")->group(group_backend_codegen_options);
        app.add_option("--linker-path", opts.linker_path, "Directory containing external linker")->type_name("DIR")->group(group_backend_codegen_options);
        app.add_option("--linker-crt", opts.linker_crt, "Linux LLD CRT: lfortran (default),gcc,compiler-rt")->type_name("MODE")->group(group_backend_codegen_options);
        app.add_option("--sysroot", opts.sysroot, "Sysroot directory for built-in LLD linker")->type_name("DIR")->group(group_backend_codegen_options);
        app.add_option("--target", compiler_options.target, "Generate code for target triple")->type_name("TRIPLE")->group(group_backend_codegen_options);
        CLI::Option *arch_opt = app.add_option("--arch", compiler_options.march, "Target instruction set ('native' for host)")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->type_name("ARCH")->group(group_backend_codegen_options);
        CLI::Option *cpu_opt = app.add_option("--cpu", compiler_options.mcpu, "Target CPU ISA and tuning ('native' for host)")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->type_name("CPU")->group(group_backend_codegen_options);
        CLI::Option *tune_opt = app.add_option("--tune", compiler_options.mtune, "Tune scheduling for CPU ('native' for host)")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->type_name("CPU")->group(group_backend_codegen_options);
        CLI::Option *code_model_opt = app.add_option("--code-model", code_model_args,
            "LLVM code model: tiny,small,kernel,medium,large")
            ->allow_extra_args(false)->type_name("MODE")->group(group_backend_codegen_options);
        CLI::Option *pic_opt = add_bool_flag("--pic", arg_pic, "Generate position-independent code (shared lib)", group_backend_codegen_options);
        CLI::Option *pie_opt = add_bool_flag("--pie", arg_pie, "Generate PIE code (add --linker-arg=-pie to link)", group_backend_codegen_options);
        add_bool_flag("--wasm-html", compiler_options.wasm_html, "Generate HTML wrapper via Emscripten", group_backend_codegen_options);
        app.add_option("--emcc-embed", compiler_options.emcc_embed, "Embed file or directory in Emscripten output")->type_name("PATH")->group(group_backend_codegen_options);
        app.add_option("-s", opts.emscripten_settings, "Forward Emscripten -s SETTING[=VALUE]")->allow_extra_args(false)->type_name("SETTING")->group(group_backend_codegen_options);
        app.add_option("--gpu", compiler_options.gpu_backend, "GPU offload backend: metal, cuda, cuda_cpu, hip")->type_name("BACKEND")->group(group_backend_codegen_options);
        CLI::Option *gpu_compiler_opt = app.add_option("--gpu-compiler", compiler_options.device_compiler, "GPU device compiler (nvcc, hipcc, or c++)")->type_name("CMD")->group(group_backend_codegen_options);
        app.add_option("--gpu-arch", compiler_options.gpu_arch, "Target GPU architecture (e.g. sm_120, gfx942)")->type_name("ARCH")->group(group_backend_codegen_options);
        add_bool_flag("--gpu-overlap", compiler_options.gpu_overlap, "Enable CUDA programmatic dependent launch", group_backend_codegen_options);
        add_bool_flag("--gpu-lazy-init", compiler_options.gpu_lazy_init, "Defer CUDA context creation until first call", group_backend_codegen_options);
        add_bool_flag("--gpu-offload-omp-loops", compiler_options.po.gpu_offload_omp_loops, "Offload !$omp parallel do loops to GPU", group_backend_codegen_options);
        CLI::Option *gpu_cpu_fallback_opt = add_bool_flag("--gpu-cpu-fallback", compiler_options.po.gpu_allow_cpu_fallback, "Fall back to CPU on unsupported GPU loops", group_backend_codegen_options);
        CLI::Option *gpu_loop_opts_opt = app.add_option("--gpu-loop-opts", compiler_options.po.gpu_loop_transforms, "GPU loop transforms: all, none, or fuse,swap,...")->type_name("LIST")->group(group_backend_codegen_options);
        app.add_option("--gpu-cache-bytes", compiler_options.po.gpu_cache_bytes, "Assumed GPU last-level cache size in bytes")->type_name("INT")->group(group_backend_codegen_options);
        CLI::Option *gpu_split_min_opt = app.add_option("--gpu-split-min", compiler_options.po.gpu_split_min_iterations, "Min iterations for GPU loop split (default: 131072)")->type_name("INT")->group(group_backend_codegen_options);
        // For tests only, so it is not listed in --help.
        app.add_option("--gpu-chunk-limit", compiler_options.po.gpu_chunk_limit, "Max iterations per GPU kernel launch")->check(CLI::Range(int64_t(1), int64_t(2147483647)))->group(group_hidden);

        // Symbol and Lookup Options
        app.add_flag("--lookup-name", compiler_options.lookup_name, "Print JSON symbol definition at --line/--column")->group(group_symbol_lookup_options);
        app.add_flag("--rename-symbol", compiler_options.rename_symbol, "List locations of symbol at --line and --column")->group(group_symbol_lookup_options);
        app.add_option("--line", compiler_options.line, "1-based line for --lookup-name/--rename-symbol")->type_name("INT")->group(group_symbol_lookup_options);
        app.add_option("--column", compiler_options.column, "1-based column for --lookup-name/--rename-symbol")->type_name("INT")->group(group_symbol_lookup_options);
        add_bool_flag("--symtab-only", compiler_options.symtab_only, "Build ASR symbol tables only (skip body)", group_symbol_lookup_options);

        // Miscellaneous Options
        add_bool_flag("--continue-compilation", compiler_options.continue_compilation, "Continue compilation after syntax/semantic errors", group_miscellaneous_options);
        add_bool_flag("--semantics-only", compiler_options.semantics_only, "Run parsing and semantics only", group_miscellaneous_options);
        CLI::Option *leading_space_opt = add_bool_flag("--leading-space", compiler_options.print_leading_space, "Print leading space in list-directed output", group_miscellaneous_options);
        add_bool_flag("--interactive-parse", compiler_options.interactive, "Use interactive parser mode", group_miscellaneous_options);
        add_bool_flag("--verbose", compiler_options.po.verbose, "Print ASR pass start/end trace to stderr", group_miscellaneous_options);
        add_bool_flag("--ignore-pragma", compiler_options.ignore_pragma, "Ignore all compiler pragmas", group_miscellaneous_options);
        add_bool_flag("--detect-leaks", compiler_options.detect_leaks, "Print a runtime memory leak report", group_miscellaneous_options);

        // LSP Options
        add_bool_flag("--show-errors", opts.show_errors, "Show errors for background LSP checks", group_lsp_options);
        add_bool_flag("--show-document-symbols", opts.show_document_symbols, "Show document symbols for LSP", group_lsp_options);

        // Hidden backwards-compatibility aliases (not shown in --help; documented in doc/src/options.md)
        CLI::Option *generate_object_code_opt = app.add_flag("--generate-object-code", alias_generate_object_code, "Deprecated alias for --separate-compilation")->group(group_hidden);
        CLI::Option *march_opt = app.add_option("--march", march_val, "Deprecated alias for --arch")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->group(group_hidden);
        CLI::Option *mcpu_opt = app.add_option("--mcpu", mcpu_val, "Deprecated alias for --cpu")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->group(group_hidden);
        CLI::Option *mtune_opt = app.add_option("--mtune", mtune_val, "Deprecated alias for --tune")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->group(group_hidden);
        CLI::Option *mcmodel_opt = app.add_option("--mcmodel", mcmodel_val, "Unsupported spelling of --code-model")->multi_option_policy(CLI::MultiOptionPolicy::TakeLast)->group(group_hidden);
        CLI::Option *disable_implicit_typing_opt = app.add_flag("--disable-implicit-typing", alias_disable_implicit_typing, "Deprecated alias for --no-implicit-typing")->group(group_hidden);
        CLI::Option *alias_implicit_arg_cast_opt = app.add_flag("--implicit-argument-casting", alias_implicit_arg_cast, "Deprecated alias for --implicit-arg-casting")->group(group_hidden);
        CLI::Option *alias_no_implicit_arg_cast_opt = app.add_flag("--no-implicit-argument-casting", alias_no_implicit_arg_cast, "Deprecated alias for --no-implicit-arg-casting")->group(group_hidden);
        CLI::Option *disable_implicit_arg_cast_opt = app.add_flag("--disable-implicit-argument-casting", alias_disable_implicit_arg_cast, "Deprecated alias for --no-implicit-arg-casting")->group(group_hidden);
        CLI::Option *disable_realloc_lhs_opt = app.add_flag("--disable-realloc-lhs-arrays", alias_disable_realloc_lhs, "Deprecated alias for --no-realloc-lhs-arrays")->group(group_hidden);
        CLI::Option *alias_bounds_check_opt = app.add_flag("--array-bounds-checking", alias_bounds_check, "Deprecated alias for --bounds-check")->group(group_hidden);
        CLI::Option *alias_no_bounds_check_opt = app.add_flag("--no-array-bounds-checking", alias_no_bounds_check, "Deprecated alias for --no-bounds-check")->group(group_hidden);
        CLI::Option *alias_strict_bounds_check_opt = app.add_flag("--strict-array-bounds-checking", alias_strict_bounds_check, "Deprecated alias for --strict-bounds-check")->group(group_hidden);
        CLI::Option *alias_no_color_opt = app.add_flag("--no-color", opts.arg_no_color, "Deprecated alias for --color=never")->group(group_hidden);
        CLI::Option *alias_print_targets_opt = app.add_flag("--print-targets", alias_print_targets, "Deprecated alias for --show-targets")->group(group_hidden);
        CLI::Option *alias_print_c_include_dir_opt = app.add_flag("--print-c-include-dir", alias_print_c_include_dir, "Deprecated alias for --show-c-include-dir")->group(group_hidden);
        CLI::Option *alias_show_gpu_kernel_source_opt = app.add_flag("--show-gpu-kernel-source", alias_show_gpu_kernel_source, "Deprecated alias for --show-gpu-kernel")->group(group_hidden);
        CLI::Option *alias_dump_all_passes_opt = app.add_flag("--dump-all-passes", alias_dump_all_passes, "Deprecated alias for --dump-passes")->group(group_hidden);
        CLI::Option *alias_dump_all_passes_fortran_opt = app.add_flag("--dump-all-passes-fortran", alias_dump_all_passes_fortran, "Deprecated alias for --dump-passes-f90")->group(group_hidden);
        CLI::Option *alias_verify_all_passes_opt = app.add_flag("--verify-all-passes", alias_verify_all_passes, "Deprecated alias for --verify-passes")->group(group_hidden);
        CLI::Option *alias_clean_temp_opt = app.add_flag("--clean-temp", alias_clean_temp, "Deprecated alias for --clean-temps")->group(group_hidden);
        CLI::Option *alias_with_intrinsic_mods_opt = app.add_flag("--with-intrinsic-mods", alias_with_intrinsic_mods, "Deprecated alias for --intrinsic-mods")->group(group_hidden);
        CLI::Option *alias_print_leading_space_opt = app.add_flag("--print-leading-space", alias_print_leading_space, "Deprecated alias for --leading-space")->group(group_hidden);
        CLI::Option *alias_gpu_allow_cpu_fallback_opt = app.add_flag("--gpu-allow-cpu-fallback", alias_gpu_allow_cpu_fallback, "Deprecated alias for --gpu-cpu-fallback")->group(group_hidden);
        CLI::Option *alias_internal_proc_thunks_opt = app.add_option("--internal-procedure-thunks", alias_internal_proc_thunks, "Deprecated alias for --max-proc-thunks")->check(CLI::Range(int64_t(1), int64_t(1000000)))->group(group_hidden);
        CLI::Option *alias_device_compiler_opt = app.add_option("--device-compiler", alias_device_compiler, "Deprecated alias for --gpu-compiler")->group(group_hidden);
        CLI::Option *alias_gpu_loop_transforms_opt = app.add_option("--gpu-loop-transforms", alias_gpu_loop_transforms, "Deprecated alias for --gpu-loop-opts")->group(group_hidden);
        CLI::Option *alias_gpu_split_min_iterations_opt = app.add_option("--gpu-split-min-iterations", alias_gpu_split_min_iterations, "Deprecated alias for --gpu-split-min")->group(group_hidden);
        CLI::Option *alias_module_mangling_opt = app.add_flag("--module-mangling", alias_module_mangling, "Deprecated alias for --mangle=mod")->group(group_hidden);
        CLI::Option *alias_intrinsic_module_mangling_opt = app.add_flag("--intrinsic-module-mangling", alias_intrinsic_module_mangling, "Deprecated alias for --mangle=intrinsic-mod")->group(group_hidden);
        CLI::Option *alias_global_mangling_opt = app.add_flag("--global-mangling", alias_global_mangling, "Deprecated alias for --mangle=global")->group(group_hidden);
        CLI::Option *alias_intrinsic_mangling_opt = app.add_flag("--intrinsic-mangling", alias_intrinsic_mangling, "Deprecated alias for --mangle=intrinsic")->group(group_hidden);
        CLI::Option *alias_all_mangling_opt = app.add_flag("--all-mangling", alias_all_mangling, "Deprecated alias for --mangle=all")->group(group_hidden);
        CLI::Option *alias_bindc_mangling_opt = app.add_flag("--bindc-mangling", alias_bindc_mangling, "Deprecated alias for --mangle=bindc")->group(group_hidden);
        CLI::Option *alias_apply_fortran_mangling_opt = app.add_flag("--apply-fortran-mangling", alias_apply_fortran_mangling, "Deprecated alias for --mangle=fortran")->group(group_hidden);
        CLI::Option *alias_mangle_underscore_opt = app.add_flag("--mangle-underscore", alias_mangle_underscore, "Deprecated alias for --mangle=underscore")->group(group_hidden);
        CLI::Option *alias_mangle_underscore_external_opt = app.add_flag("--mangle-underscore-external", alias_mangle_underscore_external, "Deprecated alias for --mangle=underscore-ext")->group(group_hidden);

        /*
        * Subcommands:
        */

        initialize_subcommands(*this);

        try {
            if (argv != nullptr) {
                app.parse(argc, argv);
            } else {
                // CLI11 takes the arguments of a vector from its back
                std::vector<std::string> reversed(args.rbegin(), args.rend());
                app.parse(reversed);
            }
        } catch (const CLI::CallForHelp &) {
            // `--help=<category>`; `--help <word>` is the general help
            std::vector<std::string> help_values = app.get_help_ptr()->results();
            if (!help_values.empty() && help_values.back() != "true") {
                handle_help_category(app, help_values.back());
            }
            throw;
        }

        if (dump_cli_docs_json_flag) {
            dump_cli_docs_json(app, std::cout);
            std::exit(0);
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
        size_t n_pic = 0;
        size_t n_pie = 0;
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
                bool on = true;
                CLI::detail::lexical_cast(pic_opt->results()[n_pic++], on);
                if (on) {
                    compiler_options.relocation_model = lc::RelocationModel::PIC;
                } else if (compiler_options.relocation_model == lc::RelocationModel::PIC) {
                    compiler_options.relocation_model = lc::RelocationModel::Default;
                }
            } else if (option == pie_opt) {
                bool on = true;
                CLI::detail::lexical_cast(pie_opt->results()[n_pie++], on);
                if (on) {
                    compiler_options.relocation_model = lc::RelocationModel::PIE;
                } else if (compiler_options.relocation_model == lc::RelocationModel::PIE) {
                    compiler_options.relocation_model = lc::RelocationModel::Default;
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
                } else if (f_flag == "lto" || f_flag == "lto=full") {
                    compiler_options.lto = lc::LtoMode::Full;
                } else if (f_flag == "lto=thin") {
                    compiler_options.lto = lc::LtoMode::Thin;
                } else if (f_flag == "no-lto") {
                    compiler_options.lto = lc::LtoMode::None;
                } else if (startswith(f_flag, "lto=")) {
                    throw lc::LCompilersException(
                        "The flag `-f" + f_flag + "` is not supported; "
                        "supported values for `-flto` are: full, thin"
                    );
                } else {
                    std::string hint = retired_option_hint(spelling);
                    if (!hint.empty()) {
                        throw lc::LCompilersException(retired_option_error(spelling, hint));
                    }
                    throw lc::LCompilersException("error: unsupported option '" + spelling + "'");
                }
            }
        }

        // Parse --mangle LIST values
        for (const std::string &entry : mangle_args) {
            if (entry.empty() || entry.back() == ',') {
                throw lc::LCompilersException("error: empty value in '--mangle'");
            }
            std::string token;
            std::istringstream stream(entry);
            while (std::getline(stream, token, ',')) {
                size_t first = token.find_first_not_of(" \t");
                if (first == std::string::npos) {
                    throw lc::LCompilersException("error: empty value in '--mangle'");
                }
                size_t last = token.find_last_not_of(" \t");
                token = token.substr(first, last - first + 1);
                if (token == "mod")                 compiler_options.po.module_name_mangling = true;
                else if (token == "intrinsic-mod")  compiler_options.po.intrinsic_module_name_mangling = true;
                else if (token == "global")         compiler_options.po.global_symbols_mangling = true;
                else if (token == "intrinsic")      compiler_options.po.intrinsic_symbols_mangling = true;
                else if (token == "bindc")          compiler_options.po.bindc_mangling = true;
                else if (token == "fortran")        compiler_options.po.fortran_mangling = true;
                else if (token == "underscore")     compiler_options.po.mangle_underscore = true;
                else if (token == "underscore-ext") compiler_options.po.mangle_underscore_external = true;
                else if (token == "all")            compiler_options.po.all_symbols_mangling = true;
                else {
                    throw lc::LCompilersException(
                        "error: invalid --mangle value '" + token
                        + "'; valid values are: mod, intrinsic-mod, global, "
                          "intrinsic, bindc, fortran, underscore, underscore-ext, all");
                }
            }
        }

        // Deprecated long aliases (warn-by-default vs quiet-by-default)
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
        if (alias_implicit_arg_cast_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--implicit-argument-casting",
                replacement_message("--implicit-argument-casting", "--implicit-arg-casting"), false);
        }
        if (alias_no_implicit_arg_cast_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--no-implicit-argument-casting",
                replacement_message("--no-implicit-argument-casting", "--no-implicit-arg-casting"), false);
        }
        if (disable_implicit_arg_cast_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--disable-implicit-argument-casting",
                replacement_message("--disable-implicit-argument-casting", "--no-implicit-arg-casting"), true);
        }
        if (disable_realloc_lhs_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--disable-realloc-lhs-arrays",
                replacement_message("--disable-realloc-lhs-arrays", "--no-realloc-lhs-arrays"), true);
        }
        if (alias_bounds_check_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--array-bounds-checking",
                replacement_message("--array-bounds-checking", "--bounds-check"), false);
        }
        if (alias_no_bounds_check_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--no-array-bounds-checking",
                replacement_message("--no-array-bounds-checking", "--no-bounds-check"), false);
        }
        if (alias_strict_bounds_check_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--strict-array-bounds-checking",
                replacement_message("--strict-array-bounds-checking", "--strict-bounds-check"), false);
            if (last_seen({strict_bounds_check_opt, alias_strict_bounds_check_opt}) == alias_strict_bounds_check_opt) {
                compiler_options.po.strict_bounds_checking = alias_strict_bounds_check;
            }
        }
        if (alias_no_color_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--no-color",
                replacement_message("--no-color", "--color=never"), false);
        }
        if (generate_object_code_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--generate-object-code",
                replacement_message("--generate-object-code", "--separate-compilation"), true);
        }
        if (alias_print_targets_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--print-targets",
                replacement_message("--print-targets", "--show-targets"), false);
            opts.print_targets = true;
        }
        if (alias_print_c_include_dir_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--print-c-include-dir",
                replacement_message("--print-c-include-dir", "--show-c-include-dir"), false);
            opts.print_c_include_dir = true;
        }
        if (alias_show_gpu_kernel_source_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--show-gpu-kernel-source",
                replacement_message("--show-gpu-kernel-source", "--show-gpu-kernel"), false);
            opts.show_gpu_kernel_source = true;
        }
        if (alias_dump_all_passes_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--dump-all-passes",
                replacement_message("--dump-all-passes", "--dump-passes"), true);
            if (last_seen({dump_passes_opt, alias_dump_all_passes_opt}) == alias_dump_all_passes_opt) {
                compiler_options.po.dump_all_passes = alias_dump_all_passes;
            }
        }
        if (alias_dump_all_passes_fortran_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--dump-all-passes-fortran",
                replacement_message("--dump-all-passes-fortran", "--dump-passes-f90"), true);
            if (last_seen({dump_passes_f90_opt, alias_dump_all_passes_fortran_opt}) == alias_dump_all_passes_fortran_opt) {
                compiler_options.po.dump_fortran = alias_dump_all_passes_fortran;
            }
        }
        if (alias_verify_all_passes_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--verify-all-passes",
                replacement_message("--verify-all-passes", "--verify-passes"), false);
            if (last_seen({verify_passes_opt, alias_verify_all_passes_opt}) == alias_verify_all_passes_opt) {
                compiler_options.po.verify_all_passes = alias_verify_all_passes;
            }
        }
        if (alias_clean_temp_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--clean-temp",
                replacement_message("--clean-temp", "--clean-temps"), true);
            opts.clean_temp = true;
        }
        if (alias_with_intrinsic_mods_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--with-intrinsic-mods",
                replacement_message("--with-intrinsic-mods", "--intrinsic-mods"), false);
            if (last_seen({intrinsic_mods_opt, alias_with_intrinsic_mods_opt}) == alias_with_intrinsic_mods_opt) {
                compiler_options.po.with_intrinsic_mods = alias_with_intrinsic_mods;
            }
        }
        if (alias_print_leading_space_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--print-leading-space",
                replacement_message("--print-leading-space", "--leading-space"), false);
        }
        if (alias_gpu_allow_cpu_fallback_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--gpu-allow-cpu-fallback",
                replacement_message("--gpu-allow-cpu-fallback", "--gpu-cpu-fallback"), false);
            if (last_seen({gpu_cpu_fallback_opt, alias_gpu_allow_cpu_fallback_opt}) == alias_gpu_allow_cpu_fallback_opt) {
                compiler_options.po.gpu_allow_cpu_fallback = alias_gpu_allow_cpu_fallback;
            }
        }
        if (alias_internal_proc_thunks_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--internal-procedure-thunks",
                replacement_message("--internal-procedure-thunks", "--max-proc-thunks"), false);
            if (last_seen({max_proc_thunks_opt, alias_internal_proc_thunks_opt}) == alias_internal_proc_thunks_opt) {
                compiler_options.po.internal_procedure_thunks = alias_internal_proc_thunks;
            }
        }
        if (alias_device_compiler_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--device-compiler",
                replacement_message("--device-compiler", "--gpu-compiler"), false);
            if (last_seen({gpu_compiler_opt, alias_device_compiler_opt}) == alias_device_compiler_opt) {
                compiler_options.device_compiler = alias_device_compiler;
            }
        }
        if (alias_gpu_loop_transforms_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--gpu-loop-transforms",
                replacement_message("--gpu-loop-transforms", "--gpu-loop-opts"), false);
            if (last_seen({gpu_loop_opts_opt, alias_gpu_loop_transforms_opt}) == alias_gpu_loop_transforms_opt) {
                compiler_options.po.gpu_loop_transforms = alias_gpu_loop_transforms;
            }
        }
        if (alias_gpu_split_min_iterations_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--gpu-split-min-iterations",
                replacement_message("--gpu-split-min-iterations", "--gpu-split-min"), false);
            if (last_seen({gpu_split_min_opt, alias_gpu_split_min_iterations_opt}) == alias_gpu_split_min_iterations_opt) {
                compiler_options.po.gpu_split_min_iterations = alias_gpu_split_min_iterations;
            }
        }
        if (alias_module_mangling_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--module-mangling",
                replacement_message("--module-mangling", "--mangle=mod"), true);
            compiler_options.po.module_name_mangling = true;
        }
        if (alias_intrinsic_module_mangling_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--intrinsic-module-mangling",
                replacement_message("--intrinsic-module-mangling", "--mangle=intrinsic-mod"), true);
            compiler_options.po.intrinsic_module_name_mangling = true;
        }
        if (alias_global_mangling_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--global-mangling",
                replacement_message("--global-mangling", "--mangle=global"), true);
            compiler_options.po.global_symbols_mangling = true;
        }
        if (alias_intrinsic_mangling_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--intrinsic-mangling",
                replacement_message("--intrinsic-mangling", "--mangle=intrinsic"), true);
            compiler_options.po.intrinsic_symbols_mangling = true;
        }
        if (alias_all_mangling_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--all-mangling",
                replacement_message("--all-mangling", "--mangle=all"), true);
            compiler_options.po.all_symbols_mangling = true;
        }
        if (alias_bindc_mangling_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--bindc-mangling",
                replacement_message("--bindc-mangling", "--mangle=bindc"), true);
            compiler_options.po.bindc_mangling = true;
        }
        if (alias_apply_fortran_mangling_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--apply-fortran-mangling",
                replacement_message("--apply-fortran-mangling", "--mangle=fortran"), true);
            compiler_options.po.fortran_mangling = true;
        }
        if (alias_mangle_underscore_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--mangle-underscore",
                replacement_message("--mangle-underscore", "--mangle=underscore"), false);
            compiler_options.po.mangle_underscore = true;
        }
        if (alias_mangle_underscore_external_opt->count() > 0) {
            add_deprecated_use(deprecated_uses, "--mangle-underscore-external",
                replacement_message("--mangle-underscore-external", "--mangle=underscore-ext"), false);
            compiler_options.po.mangle_underscore_external = true;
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

        compiler_options.show_error_banner = arg_error_banner;
        compiler_options.po.no_fast_math = !arg_fast_math;
        compiler_options.po.no_loc = !arg_loc;
        compiler_options.po.no_member_names = !arg_member_names;

        if (compiler_options.lookup_name || compiler_options.rename_symbol) {
            auto parse_positive_coord = [](const std::string &flag,
                                           const std::string &val) {
                if (val.empty()) {
                    throw lc::LCompilersException(
                        "error: " + flag + " is required with --lookup-name/--rename-symbol");
                }
                long long n = 0;
                for (char c : val) {
                    if (!std::isdigit(static_cast<unsigned char>(c))) {
                        throw lc::LCompilersException(
                            "error: invalid value '" + val + "' in '" + flag
                            + "'; expected a positive integer");
                    }
                    n = n * 10 + (c - '0');
                    if (n > std::numeric_limits<int>::max()) {
                        throw lc::LCompilersException(
                            "error: value '" + val + "' in '" + flag + "' is too large");
                    }
                }
                if (n < 1) {
                    throw lc::LCompilersException(
                        "error: invalid value '" + val + "' in '" + flag
                        + "'; expected a positive integer");
                }
            };
            parse_positive_coord("--line", compiler_options.line);
            parse_positive_coord("--column", compiler_options.column);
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
            set_default(implicit_typing_opt, compiler_options.implicit_typing, true);
            set_default(implicit_arg_cast_opt, compiler_options.implicit_argument_casting, true);
            set_default(implicit_interface_opt, compiler_options.implicit_interface, true);
            set_default(leading_space_opt, compiler_options.print_leading_space, true);
            set_default(logical_cast_opt, compiler_options.logical_casting, false);
            set_default(realloc_lhs_opt, compiler_options.po.realloc_lhs_arrays, true);
            compiler_options.std_f23_conformance = true;
        } else if (opts.arg_standard == "legacy") {
            // f23
            compiler_options.show_style_suggestions = false;
            set_default(implicit_typing_opt, compiler_options.implicit_typing, true);
            set_default(implicit_arg_cast_opt, compiler_options.implicit_argument_casting, true);
            set_default(implicit_interface_opt, compiler_options.implicit_interface, true);
            set_default(leading_space_opt, compiler_options.print_leading_space, true);
            set_default(logical_cast_opt, compiler_options.logical_casting, false);

            // legacy options
            set_default(fixed_form_opt, compiler_options.fixed_form, true);
            set_default(legacy_array_sections_opt, compiler_options.legacy_array_sections, true);
            set_default(separate_compilation_opt, compiler_options.separate_compilation, true);
        } else {
            throw lc::LCompilersException(
                "The option `--std=" + opts.arg_standard + "` is not supported"
            );
        }

        // An explicit setting takes precedence over the preset of `--std`,
        // in either order; among opposite booleans and aliases, the last one wins.
        if (style_suggestions_opt->count() > 0) {
            compiler_options.show_style_suggestions = arg_style_suggestions;
        }
        if (auto *o = last_seen({implicit_typing_opt, disable_implicit_typing_opt})) {
            if (o == disable_implicit_typing_opt) {
                compiler_options.implicit_typing = !alias_disable_implicit_typing;
            }
        }
        if (auto *o = last_seen({implicit_arg_cast_opt, alias_implicit_arg_cast_opt, alias_no_implicit_arg_cast_opt, disable_implicit_arg_cast_opt})) {
            if (o == alias_implicit_arg_cast_opt) {
                compiler_options.implicit_argument_casting = alias_implicit_arg_cast;
            } else if (o == alias_no_implicit_arg_cast_opt) {
                compiler_options.implicit_argument_casting = !alias_no_implicit_arg_cast;
            } else if (o == disable_implicit_arg_cast_opt) {
                compiler_options.implicit_argument_casting = !alias_disable_implicit_arg_cast;
            }
        }
        if (auto *o = last_seen({realloc_lhs_opt, disable_realloc_lhs_opt})) {
            if (o == disable_realloc_lhs_opt) {
                compiler_options.po.realloc_lhs_arrays = !alias_disable_realloc_lhs;
            }
            opts.explicit_realloc_lhs = true;
        } else if (opts.arg_standard == "f23") {
            opts.explicit_realloc_lhs = true;
        }
        if (auto *o = last_seen({separate_compilation_opt, generate_object_code_opt})) {
            if (o == generate_object_code_opt) {
                compiler_options.separate_compilation = alias_generate_object_code;
            }
        }
        if (alias_print_leading_space_opt->count() > 0
                && last_seen({leading_space_opt, alias_print_leading_space_opt}) == alias_print_leading_space_opt) {
            compiler_options.print_leading_space = alias_print_leading_space;
        }

        // Resolve -O levels and --fast/--no-fast in command-line order.
        // -Ofast acts as an alias for --fast; a later -O0..-O3/-Os overrides
        // an earlier -Ofast unless --fast was also passed explicitly, and
        // --no-fast cancels an earlier --fast or -Ofast.
        {
            size_t n_O = 0;
            size_t n_fast = 0;
            bool explicit_fast = false;
            lc::OptLevel last_non_fast_level = lc::OptLevel::O0;
            compiler_options.po.fast = false;
            for (const CLI::Option *option : parse_order) {
                if (option == fast_opt) {
                    bool on = true;
                    CLI::detail::lexical_cast(fast_opt->results()[n_fast++], on);
                    explicit_fast = on;
                    compiler_options.po.fast = on;
                    if (!on) {
                        compiler_options.po.opt_level = last_non_fast_level;
                    }
                } else if (option == O_opt) {
                    const std::string &level = opts.O_flags[n_O++];
                    if (level == "fast") {
                        compiler_options.po.opt_level = lc::OptLevel::O3;
                        compiler_options.po.fast = true;
                    } else {
                        if (level == "0") last_non_fast_level = lc::OptLevel::O0;
                        else if (level == "1") last_non_fast_level = lc::OptLevel::O1;
                        else if (level == "2") last_non_fast_level = lc::OptLevel::O2;
                        else if (level == "3") last_non_fast_level = lc::OptLevel::O3;
                        else if (level == "s") last_non_fast_level = lc::OptLevel::Os;
                        compiler_options.po.opt_level = last_non_fast_level;
                        if (!explicit_fast) {
                            compiler_options.po.fast = false;
                        }
                    }
                }
            }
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
        const CLI::Option *last_bounds = last_seen({bounds_check_opt, alias_bounds_check_opt, alias_no_bounds_check_opt});
        opts.explicit_bounds_checking = (last_bounds != nullptr);
        if (last_bounds != nullptr) {
            bool bounds_on = (last_bounds == bounds_check_opt) ? arg_bounds_check
                : (last_bounds == alias_bounds_check_opt ? alias_bounds_check : !alias_no_bounds_check);
            compiler_options.po.bounds_checking = bounds_on;
            if (!bounds_on) {
                compiler_options.po.strict_bounds_checking = false;
            }
        } else if (compiler_options.po.fast && !compiler_options.po.fast_safe) {
            // Otherwise --fast turns every check off and --fast-safe leaves them on.
            compiler_options.po.bounds_checking = false;
            compiler_options.po.strict_bounds_checking = false;
        }

        opts.explicit_color = opts.arg_no_color || color_opt->count() > 0;
        if (last_seen({color_opt, alias_no_color_opt}) == alias_no_color_opt && opts.arg_no_color) {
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
        opts.arg_no_indent = !arg_indent;
        compiler_options.indent = arg_indent;
        opts.arg_no_prescan = !arg_prescan;
        compiler_options.prescan = arg_prescan;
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
                // Not overridden by --gpu-compiler, so use a host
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

        if (compiler_options.lto != lc::LtoMode::None
                && opts.arg_backend != "llvm") {
            throw lc::LCompilersException(
                "The `-flto` flag is only supported with the LLVM backend"
            );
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
                    if (is_fortran_source_file(opts.arg_files[i]) ||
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
                            (is_fortran_source_file(file) || endswith(file, ".ll"))) {
                        throw lc::LCompilersException(
                            "ASR input cannot be mixed with another source file");
                    }
                }
                opts.from_asr = true;
                opts.arg_file = asr_file;
            } else {
                opts.arg_file = opts.arg_files[0];
                for (const auto& file : opts.arg_files) {
                    if (is_fortran_source_file(file)) {
                        opts.arg_file = file;
                        break;
                    }
                }
            }
        }

        compiler_options.infer_mode = opts.arg_infer;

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
        opts.cpp_explicit = cpp_opt->count() > 0;
        if (opts.cpp_explicit) {
            opts.cpp = arg_cpp;
            opts.no_cpp = !arg_cpp;
        }

        compiler_options = opts.compiler_options_for_file(source_file);

        // Propagate descriptor_index_64 to PassOptions
        if (compiler_options.descriptor_index_64) {
            compiler_options.po.descriptor_index_64 = true;
        }
    }

} // namespace LCompilers::CommandLineInterface
