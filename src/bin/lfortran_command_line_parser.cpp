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
#include <map>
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

    // The default kind of `--default-integer-kind` and `--default-real-kind`
    static int parse_default_kind(const std::string &option,
                                  const std::string &value) {
        if (value == "4") return 4;
        if (value == "8") return 8;
        if (value.empty()) {
            throw lc::LCompilersException("error: missing value in '"
                + option + "='; valid values are: 4, 8");
        }
        throw lc::LCompilersException("error: invalid value '" + value
            + "' in '" + option + "'; valid values are: 4, 8");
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

    // The value of the boolean option `name` given as `name=value`, or
    // "true" if it is given alone
    static bool parse_flag_value(const std::string &name,
            const std::string &value) {
        std::string v = to_lower(value);
        if (v == "true" || v == "1" || v == "yes" || v == "on") return true;
        if (v == "false" || v == "0" || v == "no" || v == "off") return false;
        if (value.empty()) {
            throw lc::LCompilersException("error: missing value in '" + name
                + "='");
        }
        throw lc::LCompilersException("error: invalid value '" + value
            + "' in '" + name + "=" + value + "'; use true or false");
    }

    // `--name` for the value "true", otherwise `--name=value`
    static std::string flag_spelling(const std::string &name,
            const std::string &value) {
        return value == "true" ? name : name + "=" + value;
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
            if (key == query || key.rfind(query, 0) == 0) {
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

    // An option of the main command as given on the command line
    struct OptionOccurrence {
        // `--name` or `-x`
        std::string name;
        // Whether the value is attached: after `=` for a long option, the
        // rest of the argument for a short one that takes a value
        bool has_value;
        std::string value;
    };

    // The options of the main command in command line order, split like
    // CLI11 does: a short option that takes a value ends a cluster such as
    // `-co` and takes the rest of it, or else the next argument. Not the
    // values taken as separate arguments, not the options of a subcommand
    // and nothing after `--`. After a subcommand that falls through, such as
    // `fmt`, the options it does not have are those of the main command.
    // `terminated` gets the arguments after a `--` that follows all the
    // positionals of a subcommand: they are extra positionals, but CLI11
    // returns to the main command there and parses them as options. A `++`
    // in the place of an option of a subcommand also returns to the main
    // command. `files` gets the positionals of the main command.
    static std::vector<OptionOccurrence> main_option_occurrences(CLI::App &app,
            const std::vector<std::string> &raw,
            std::vector<std::string> &terminated,
            std::vector<std::string> &files) {
        std::vector<OptionOccurrence> occurrences;
        CLI::App *current = &app;
        // CLI11 parses at most one subcommand
        bool subcommand_used = false;
        // The positionals given to the subcommand `current`
        int positionals = 0;
        auto has_remaining_positionals = [&]() {
            int expected = 0;
            for (const CLI::Option *option : current->get_options()) {
                if (option->get_positional()) {
                    expected += option->get_items_expected_min();
                }
            }
            return positionals < expected;
        };
        // Whether the option `name` is one of the main command
        bool main_option = true;
        auto find_option = [&](const std::string &name) {
            const CLI::Option *option = current->get_option_no_throw(name);
            main_option = current == &app;
            if (option == nullptr && current != &app) {
                option = app.get_option_no_throw(name);
                main_option = current->get_fallthrough();
            }
            return option;
        };
        // CLI11's `split_long` and `split_short`: any other argument, such
        // as `-1.f90` or `-.o`, is a positional, except a digit option of
        // the command that parses it
        auto valid_first_char = [](char c) {
            return std::isalnum(static_cast<unsigned char>(c)) || c == '_'
                || c == '?' || c == '@';
        };
        auto is_long = [&](const std::string &arg) {
            return arg.size() > 2 && arg[0] == '-' && arg[1] == '-'
                && valid_first_char(arg[2]);
        };
        auto is_short = [&](const std::string &arg) {
            if (arg.size() < 2 || arg[0] != '-' || !valid_first_char(arg[1])) {
                return false;
            }
            return !std::isdigit(static_cast<unsigned char>(arg[1]))
                || current->get_option_no_throw(arg.substr(0, 2)) != nullptr;
        };
        // A positional fills those of a subcommand first, then goes to the
        // main command if the subcommand falls through
        auto add_positional = [&](const std::string &arg) {
            if (current == &app) {
                files.push_back(arg);
            } else if (has_remaining_positionals()
                    || !current->get_fallthrough()) {
                positionals++;
            } else {
                files.push_back(arg);
            }
        };
        for (size_t i = 0; i < raw.size(); i++) {
            std::string arg = raw[i];
            if (arg == "--") {
                if (current == &app) {
                    files.insert(files.end(), raw.begin() + i + 1, raw.end());
                } else if (!has_remaining_positionals()) {
                    terminated.assign(raw.begin() + i + 1, raw.end());
                } else {
                    for (size_t j = i + 1; j < raw.size(); j++) {
                        add_positional(raw[j]);
                    }
                }
                break;
            }
            if (arg == "++" && current != &app) {
                current = &app;
                continue;
            }
            if (!is_long(arg) && !is_short(arg)) {
                if (current == &app && !subcommand_used) {
                    CLI::App *subcommand = nullptr;
                    try {
                        subcommand = app.get_subcommand(arg);
                    } catch (const CLI::OptionNotFound &) {
                    }
                    if (subcommand != nullptr) {
                        current = subcommand;
                        positionals = 0;
                        subcommand_used = true;
                        continue;
                    }
                }
                add_positional(arg);
                continue;
            }
            // The separate arguments that the last option of `arg` takes
            size_t operands = 0;
            while (true) {
                OptionOccurrence occurrence;
                std::string rest;
                if (is_long(arg)) {
                    size_t equal = arg.find('=');
                    occurrence.name = arg.substr(0, equal);
                    occurrence.has_value = equal != std::string::npos;
                    if (occurrence.has_value) {
                        occurrence.value = arg.substr(equal + 1);
                    }
                } else if (is_short(arg)) {
                    occurrence.name = arg.substr(0, 2);
                    rest = arg.substr(2);
                    occurrence.has_value = false;
                } else {
                    // The rest of a cluster, such as `-1.o` after `-c`
                    add_positional(arg);
                    break;
                }
                const CLI::Option *option = find_option(occurrence.name);
                bool takes_value = option != nullptr
                    && option->get_items_expected_max() > 0;
                if (!rest.empty() && takes_value) {
                    occurrence.has_value = true;
                    occurrence.value = rest;
                    rest.clear();
                }
                if (main_option) {
                    occurrences.push_back(occurrence);
                }
                if (option == nullptr) break;
                if (takes_value && !occurrence.has_value) {
                    operands = option->get_items_expected_min();
                }
                // A flag in a cluster: the rest is parsed as `-<rest>`
                if (rest.empty()) break;
                arg = "-" + rest;
            }
            i += operands;
        }
        return occurrences;
    }

    // Appends the files that CLI11 takes for the positional `file`: those
    // in `[a,b]`, none for `[]`, else `file`
    static void expand_file(const std::string &file,
            std::vector<std::string> &files) {
        if (!file.empty() && file.front() == '[' && file.back() == ']') {
            for (const std::string &part : CLI::detail::split(
                    file.substr(1, file.size() - 2), ',')) {
                if (!part.empty()) expand_file(part, files);
            }
            return;
        }
        files.push_back(file);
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
        bool style_suggestions = false;
        bool no_style_suggestions = false;
        bool implicit_typing = false;
        bool no_implicit_typing = false;
        bool implicit_argument_casting = false;
        bool no_implicit_argument_casting = false;
        bool realloc_lhs = false;
        bool no_realloc_lhs = false;
        bool disable_error_banner = false;
        bool pic = false;
        bool pie = false;
        bool generate_object_code = false;
        bool separate_compilation = false;
        std::string fpe_traps_str;
        std::vector<std::string> defines;
        std::vector<std::string> undefines;
        std::vector<std::string> code_model_args;
        std::vector<std::string> mcmodel_args;
        std::vector<std::string> fixed_line_length_args;
        std::vector<std::string> default_integer_kind_args;
        std::vector<std::string> default_real_kind_args;
        std::vector<std::string> w_flags;
        std::vector<std::string> f_flags;
        std::vector<std::string> warnings_args;
        std::vector<std::string> no_warnings_args;
        std::vector<std::string> warnings_as_errors_args;
        std::vector<std::string> no_warnings_as_errors_args;
        std::vector<std::string> arch_args, cpu_args, tune_args;
        std::vector<std::string> march_args, mcpu_args, mtune_args;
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
        CLI::Option *legacy_generate_object_code = app.add_flag(
            "--generate-object-code", generate_object_code,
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
            "Optimization level: 1, 2 or 3; omit it for the default (accepted, does not change the generated code yet; see --fast)")
            ->allow_extra_args(false)->check(CLI::IsMember({"1", "2", "3"}));
        app.add_option("--fpe-trap", fpe_traps_str, "Enable floating point exception trapping. Comma-separated list of: invalid, zero, overflow, underflow, inexact, denormal");

        // LFortran specific options
        // Warning-related flags
        // A warning option without `=<selector>` has the value
        // `warning_option_global`; a separate argument is not a selector
        const std::string global_flag = "{" + warning_option_global + "}";
        CLI::Option *warnings_option = app.add_flag("--warnings" + global_flag, warnings_args,
            "Report the selected warning or group of warnings; without SELECTOR, restore the default warnings (see --help=warnings)")->group(group_warning_options);
        CLI::Option *no_warnings_option = app.add_flag("--no-warnings" + global_flag, no_warnings_args,
            "Do not report the selected warning or group of warnings; without SELECTOR, turn off all warnings")->group(group_warning_options);
        CLI::Option *warnings_as_errors_option = app.add_flag("--warnings-as-errors" + global_flag, warnings_as_errors_args,
            "Make the selected reported warnings errors; without SELECTOR, all of them")->group(group_warning_options);
        CLI::Option *no_warnings_as_errors_option = app.add_flag("--no-warnings-as-errors" + global_flag, no_warnings_as_errors_args,
            "Keep the selected reported warnings warnings; without SELECTOR, all of them")->group(group_warning_options);
        CLI::Option *no_style_suggestions_option = app.add_flag("--no-style-suggestions", no_style_suggestions, "Turn off style suggestions")->group(group_warning_options);
        CLI::Option *style_suggestions_option = app.add_flag("--style-suggestions", style_suggestions, "Enable style suggestions")->group(group_warning_options);
        app.add_flag("--no-error-banner", disable_error_banner, "Turn off error banner")->group(group_warning_options);
        app.add_option("--error-format", compiler_options.error_format, "Control how errors are produced (human, short)")->capture_default_str()->group(group_warning_options);

        // Language-related flags (affecting Fortran language behavior, typing, and interfaces)
        CLI::Option *fixed_form_option = app.add_flag("--fixed-form", compiler_options.fixed_form, "Use fixed form Fortran source parsing")->group(group_language_options);
        app.add_flag("--fixed-form-infer", opts.fixed_form_infer, "Use heuristics to infer if a file is in fixed form")->group(group_language_options);
        app.add_option("--std", opts.arg_standard, "Select standard conformance (lf, f23, legacy)")->group(group_language_options);
        CLI::Option *implicit_typing_option = app.add_flag("--implicit-typing", implicit_typing, "Allow implicit typing")->group(group_language_options);
        CLI::Option *no_implicit_typing_option = app.add_flag("--no-implicit-typing", no_implicit_typing, "Disable implicit typing")->group(group_language_options);
        CLI::Option *disable_implicit_typing_option = app.add_flag("--disable-implicit-typing", no_implicit_typing, "Deprecated spelling of --no-implicit-typing")->group(group_hidden);
        CLI::Option *implicit_interface_option = app.add_flag("--implicit-interface", compiler_options.implicit_interface, "Allow implicit interface")->group(group_language_options);
        CLI::Option *implicit_argument_casting_option = app.add_flag("--implicit-argument-casting", implicit_argument_casting, "Allow implicit argument casting")->group(group_language_options);
        app.add_flag("--infer", opts.arg_infer, "Enable infer mode")->group(group_language_options);
        CLI::Option *no_implicit_argument_casting_option = app.add_flag("--no-implicit-argument-casting", no_implicit_argument_casting, "Disable implicit argument casting")->group(group_language_options);
        CLI::Option *disable_implicit_argument_casting_option = app.add_flag("--disable-implicit-argument-casting", no_implicit_argument_casting, "Deprecated spelling of --no-implicit-argument-casting")->group(group_hidden);
        CLI::Option *default_integer_kind_option = app.add_option("--default-integer-kind", default_integer_kind_args,
            "Kind of the default integer type (4, 8); kind 8 also selects --descriptor-index-64")->allow_extra_args(false)->group(group_language_options);
        CLI::Option *default_real_kind_option = app.add_option("--default-real-kind", default_real_kind_args,
            "Kind of the default real type (4, 8); double precision stays kind 8")->allow_extra_args(false)->group(group_language_options);
        CLI::Option *fixed_line_length_option = app.add_option("--fixed-line-length", fixed_line_length_args,
            "Length of a fixed-form source line: at least 7, or none (or 0) for unlimited; the default is 72. It does not select fixed form")->allow_extra_args(false)->group(group_language_options);
        CLI::Option *logical_casting_option = app.add_flag("--logical-casting", compiler_options.logical_casting, "Allow logical casting")->group(group_language_options);
        app.add_flag("--logical-short-circuit", compiler_options.po.logical_short_circuit, "Short-circuit evaluation of logical .and./.or. (permitted, not required, by the standard)")->group(group_language_options);
        CLI::Option *legacy_array_sections_option = app.add_flag("--legacy-array-sections", compiler_options.legacy_array_sections, "Enables passing array items as sections if required")->group(group_language_options);
        app.add_flag("--coarray", compiler_options.po.coarray, "Enable coarray")->group(group_language_options);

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
        app.add_option("--color", opts.arg_color,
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
        CLI::Option *openmp_lib_dir_option = app.add_flag("--openmp-lib-dir", compiler_options.openmp_lib_dir, "Pass path to openmp library (overrides LFORTRAN_OPENMP_LIB_DIR)")->capture_default_str()->group(group_backend_codegen_options);
        app.add_flag("--rtlib", compiler_options.rtlib, "Include the full runtime library in the LLVM output")->group(group_backend_codegen_options);
        CLI::Option *separate_compilation_option = app.add_flag("--separate-compilation", separate_compilation, "Generate object code into .o files")->group(group_backend_codegen_options);
        CLI::Option *pic_option = app.add_flag("--pic", pic, "Generate position independent code, as for a shared library")->group(group_backend_codegen_options);
        CLI::Option *pie_option = app.add_flag("--pie", pie, "Generate position independent code for an executable; it does not select a position independent executable link (use --linker-arg=-pie)")->group(group_backend_codegen_options);
        CLI::Option *linker_arg_option = app.add_option("--linker-arg", linker_arg_args,
            "Pass ARG to the linker, in command line order with the files and libraries; repeat it for each argument")->allow_extra_args(false)->type_name("ARG")->group(group_backend_codegen_options);
        app.add_flag("--static", opts.static_link, "Create a static executable")->group(group_backend_codegen_options);
        app.add_flag("--shared", opts.shared_link, "Create a shared executable")->group(group_backend_codegen_options);
        CLI::Option *linker_option = app.add_flag("--linker", opts.linker, "Linker for the LLVM backend. The default on Linux and macOS is the built-in LLD. clang and gcc select an external compiler driver")->capture_default_str()->group(group_backend_codegen_options);
        CLI::Option *linker_path_option = app.add_flag("--linker-path", opts.linker_path, "Use the linker from this path")->capture_default_str()->group(group_backend_codegen_options);
        app.add_option("--linker-crt", opts.linker_crt, "C runtime startup and builtins for the built-in Linux LLD linker: lfortran (default, bundled or installed compiler-rt with GCC fallback), gcc, or compiler-rt")->capture_default_str()->group(group_backend_codegen_options);
        app.add_option("--sysroot", opts.sysroot, "Use a third-party sysroot directory for C runtime startup files and libraries when linking with the built-in LLD linker")->capture_default_str()->group(group_backend_codegen_options);
        app.add_option("--target", compiler_options.target, "Generate code for the given target")->capture_default_str()->group(group_backend_codegen_options);
        CLI::Option *arch_option = app.add_option("--arch", arch_args, "Generate code for the selected instruction-set architecture (`native` for the host)")->allow_extra_args(false)->group(group_backend_codegen_options);
        CLI::Option *cpu_option = app.add_option("--cpu", cpu_args, "Generate and tune code for the selected CPU (`native` for the host); --arch and --tune override its parts")->allow_extra_args(false)->group(group_backend_codegen_options);
        CLI::Option *tune_option = app.add_option("--tune", tune_args, "Tune code for the selected CPU without changing the instruction set (`native` for the host)")->allow_extra_args(false)->group(group_backend_codegen_options);
        CLI::Option *march_option = app.add_option("--march", march_args, "Deprecated spelling of --arch")->allow_extra_args(false)->group(group_hidden);
        CLI::Option *mcpu_option = app.add_option("--mcpu", mcpu_args, "Deprecated spelling of --cpu")->allow_extra_args(false)->group(group_hidden);
        CLI::Option *mtune_option = app.add_option("--mtune", mtune_args, "Deprecated spelling of --tune")->allow_extra_args(false)->group(group_hidden);
        CLI::Option *code_model_option = app.add_option("--code-model", code_model_args, "Select the LLVM code model (tiny, small, kernel, medium, large)")->allow_extra_args(false)->group(group_backend_codegen_options);
        CLI::Option *mcmodel_option = app.add_option("--mcmodel", mcmodel_args, "Unsupported spelling of --code-model")->allow_extra_args(false)->group(group_hidden);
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
        CLI::Option *print_leading_space_option = app.add_flag("--print-leading-space", compiler_options.print_leading_space, "Print leading white space if format is unspecified")->group(group_miscellaneous_options);
        app.add_flag("--interactive-parse", compiler_options.interactive, "Use interactive parse")->group(group_miscellaneous_options);
        app.add_flag("--verbose", compiler_options.po.verbose, "Print debugging statements")->group(group_miscellaneous_options);
        app.add_flag("--fast", compiler_options.po.fast, "Best performance (disable strict standard compliance)")->group(group_miscellaneous_options);
        app.add_flag("--fast-safe", compiler_options.po.fast_safe, "Optimizations of --fast, with runtime checks on")->group(group_miscellaneous_options);
        app.add_flag("--no-fast-math", compiler_options.po.no_fast_math, "Disable fast-math optimizations (preserve NaN/Inf semantics)")->group(group_miscellaneous_options);
        CLI::Option *realloc_lhs_option = app.add_flag("--realloc-lhs-arrays", realloc_lhs, "Reallocate left hand side automatically for arrays")->group(group_miscellaneous_options);
        CLI::Option *no_realloc_lhs_option = app.add_flag("--no-realloc-lhs-arrays", no_realloc_lhs, "Do not reallocate left hand side automatically for arrays")->group(group_miscellaneous_options);
        CLI::Option *disable_realloc_lhs_option = app.add_flag("--disable-realloc-lhs-arrays", no_realloc_lhs, "Deprecated spelling of --no-realloc-lhs-arrays")->group(group_hidden);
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

        // The arguments in command line order, without the program name
        std::vector<std::string> raw_args;
        if (argv != nullptr) {
            for (int i = 1; i < argc; i++) raw_args.push_back(argv[i]);
        } else {
            raw_args = args;
        }

        std::vector<std::string> terminated;
        // The input files as given: CLI11 takes a positional `[a,b]` for
        // the files `a` and `b`, and `[]` for none
        std::vector<std::string> raw_files;
        std::vector<OptionOccurrence> occurrences
            = main_option_occurrences(app, raw_args, terminated, raw_files);
        if (!terminated.empty()) {
            throw CLI::ExtrasError(terminated);
        }
        for (const OptionOccurrence &occurrence : occurrences) {
            const std::string &name = occurrence.name;
            if ((name == "-f" || name == "-W") && !occurrence.has_value) {
                throw lc::LCompilersException("error: unsupported option '"
                    + name + "' with a separate argument");
            }
            if (!startswith(name, "--") || !occurrence.has_value) {
                continue;
            }
            // CLI11 converts only the last value of a flag and takes any
            // number as true; every value of a boolean flag must be one
            const CLI::Option *option = app.get_option_no_throw(name);
            if (option != nullptr && option->get_items_expected_max() == 0
                    && option != app.get_help_ptr()
                    && option != warnings_option
                    && option != no_warnings_option
                    && option != warnings_as_errors_option
                    && option != no_warnings_as_errors_option
                    && option != openmp_lib_dir_option
                    && option != linker_option
                    && option != linker_path_option) {
                parse_flag_value(name, occurrence.value);
            }
            // CLI11 turns the value `{}` into the default of a flag
            for (const CLI::Option *selector_option : {warnings_option,
                    no_warnings_option, warnings_as_errors_option,
                    no_warnings_as_errors_option}) {
                if (option == selector_option && !occurrence.value.empty()
                        && !lc::is_warning_selector(occurrence.value)) {
                    throw lc::LCompilersException("error: unknown warning '"
                        + occurrence.value + "' in '" + name + "="
                        + occurrence.value + "'; see '--help=warnings'");
                }
            }
            if (!occurrence.value.empty()) {
                continue;
            }
            const std::string token = name + "=";
            for (const CLI::Option *option : {warnings_option,
                    no_warnings_option, warnings_as_errors_option,
                    no_warnings_as_errors_option}) {
                if (name == "--" + option->get_single_name()) {
                    throw lc::LCompilersException("error: missing warning "
                        "name in '" + token + "'; see '--help=warnings'");
                }
            }
            // CLI11 accepts an empty attached value unless it is last
            if (option != nullptr && option->get_items_expected_min() > 0) {
                throw lc::LCompilersException("error: missing value in '"
                    + token + "'");
            }
        }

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

        // The options in command line order: the parse order has one entry
        // per option value
        std::vector<DeprecatedOptionUse> deprecated_uses;
        std::map<const CLI::Option *, size_t> value_index;
        auto next_value = [&](const CLI::Option *option,
                const std::vector<std::string> &values) -> const std::string & {
            size_t &index = value_index[option];
            if (index >= values.size()) {
                throw lc::LCompilersException("error: cannot read the values "
                    "of '" + option->get_name() + "' in command line order");
            }
            return values[index++];
        };
        const auto &parse_order = app.parse_order();
        size_t file_count = std::count(parse_order.begin(), parse_order.end(),
            files_option);
        std::vector<std::string> expanded_files;
        for (const std::string &file : raw_files) {
            expand_file(file, expanded_files);
        }
        // The files as given only if they are the positionals that CLI11
        // parsed, not just as many
        if (file_count == raw_files.size()
                && expanded_files == opts.arg_files) {
            opts.arg_files = raw_files;
        } else {
            throw lc::LCompilersException("error: cannot read the input "
                "files in command line order; write a file name that starts "
                "with '[' and ends with ']' as './<name>'");
        }
        auto required_value = [&](const CLI::Option *option,
                const std::vector<std::string> &values) -> const std::string & {
            const std::string &value = next_value(option, values);
            if (value.empty()) {
                throw lc::LCompilersException("error: missing value in '"
                    + option->get_name() + "='");
            }
            return value;
        };
        // The value of this occurrence of a boolean flag; its variable has
        // only the last value of all the spellings that share it
        auto flag_value = [&](const CLI::Option *option) {
            return parse_flag_value("--" + option->get_single_name(),
                next_value(option, option->results()));
        };
        // The use of the temporary spelling `option` just read by
        // `flag_value`, whose replacement `new_name` takes the same value
        auto deprecated_flag = [&](const CLI::Option *option,
                const std::string &new_name, bool default_enabled) {
            const std::string name = "--" + option->get_single_name();
            const std::string &value
                = option->results()[value_index[option] - 1];
            add_deprecated_use(deprecated_uses, name, replacement_message(
                flag_spelling(name, value), flag_spelling(new_name, value)),
                default_enabled);
        };
        auto add_linker_arg = [&](const std::string &arg) {
            opts.linker_args.push_back(arg);
            opts.link_inputs.push_back({LinkInput::Kind::LinkerArg, arg});
        };
        // 0 unless the option or its negation is given; then 1 or -1 for
        // the last one
        int implicit_typing_state = 0;
        int implicit_argument_casting_state = 0;
        int realloc_lhs_state = 0;
        int style_suggestions_state = 0;
        int separate_compilation_state = 0;
        int fixed_form_state = 0;
        int implicit_interface_state = 0;
        int print_leading_space_state = 0;
        int logical_casting_state = 0;
        int legacy_array_sections_state = 0;
        int default_integer_kind = 0;
        int default_real_kind = 0;
        lc::RelocationModel relocation = lc::RelocationModel::Default;
        std::vector<lc::WarningControl> &warning_controls
            = compiler_options.warning_controls;
        for (const CLI::Option *option : parse_order) {
            if (option == define_option) {
                compiler_options.c_preprocessor_macro_options.push_back(
                    {false, next_value(option, defines)});
            } else if (option == undefine_option) {
                compiler_options.c_preprocessor_macro_options.push_back(
                    {true, next_value(option, undefines)});
            } else if (option == files_option) {
                opts.link_inputs.push_back({LinkInput::Kind::File,
                    next_value(option, opts.arg_files)});
            } else if (option == library_dir_option) {
                opts.link_inputs.push_back({LinkInput::Kind::LibraryDir,
                    next_value(option, opts.arg_L)});
            } else if (option == library_option) {
                opts.link_inputs.push_back({LinkInput::Kind::Library,
                    next_value(option, opts.arg_l)});
            } else if (option == linker_arg_option) {
                add_linker_arg(required_value(option, linker_arg_args));
            } else if (option == w_option) {
                const std::string &value = next_value(option, w_flags);
                std::string spelling = "-W" + value;
                if (startswith(value, "l,") && value.size() > 2) {
                    std::string replacement;
                    std::string payload = value.substr(2);
                    if (payload.front() == ',' || payload.back() == ','
                            || payload.find(",,") != std::string::npos) {
                        throw lc::LCompilersException("error: empty linker "
                            "argument in '" + spelling + "'; use "
                            "'--linker-arg=ARG' for each argument");
                    }
                    for (const std::string &arg
                            : string_split(payload, ",", false)) {
                        add_linker_arg(arg);
                        if (!replacement.empty()) replacement += " ";
                        replacement += "--linker-arg=" + arg;
                    }
                    add_deprecated_use(deprecated_uses, "-Wl",
                        replacement_message(spelling, replacement), false);
                } else if (value == "l" || value == "l,") {
                    throw lc::LCompilersException("error: missing linker "
                        "arguments in '" + spelling + "'; use "
                        "'--linker-arg=ARG' for each argument");
                } else {
                    std::string hint = retired_option_hint(spelling);
                    if (!hint.empty()) {
                        throw lc::LCompilersException(retired_option_error(
                            spelling, hint));
                    }
                    throw lc::LCompilersException("error: unsupported option '"
                        + spelling + "'; see '--help=warnings' for the "
                        "warning options and use '--linker-arg=ARG' for the "
                        "linker");
                }
            } else if (option == f_option) {
                const std::string &value = next_value(option, f_flags);
                std::string spelling = "-f" + value;
                if (value == "PIC" || value == "PIE") {
                    relocation = value == "PIC" ? lc::RelocationModel::PIC
                        : lc::RelocationModel::PIE;
                    add_deprecated_use(deprecated_uses, spelling,
                        replacement_message(spelling, value == "PIC"
                            ? "--pic" : "--pie"), false);
                } else if (value == "default-integer-8") {
                    default_integer_kind = 8;
                    add_deprecated_use(deprecated_uses, spelling,
                        replacement_message(spelling,
                            "--default-integer-kind=8"), false);
                } else if (value == "default-real-8") {
                    default_real_kind = 8;
                    add_deprecated_use(deprecated_uses, spelling,
                        replacement_message(spelling,
                            "--default-real-kind=8"), true);
                } else if (value == "default-double-8") {
                    // Double precision stays kind 8, even with
                    // --default-real-kind=8
                    add_deprecated_use(deprecated_uses, spelling,
                        "'" + spelling + "' is deprecated and has no "
                        "effect; omit it (double precision already stays "
                        "kind 8, even with '--default-real-kind=8')", true);
                } else {
                    std::string hint = retired_option_hint(spelling);
                    if (!hint.empty()) {
                        throw lc::LCompilersException(retired_option_error(
                            spelling, hint));
                    }
                    throw lc::LCompilersException("error: unsupported option '"
                        + spelling + "'");
                }
            } else if (option == warnings_option
                    || option == no_warnings_option
                    || option == warnings_as_errors_option
                    || option == no_warnings_as_errors_option) {
                const std::vector<std::string> &values =
                    option == warnings_option ? warnings_args
                    : option == no_warnings_option ? no_warnings_args
                    : option == warnings_as_errors_option
                        ? warnings_as_errors_args : no_warnings_as_errors_args;
                lc::WarningControlKind kind =
                    option == warnings_option ? lc::WarningControlKind::Show
                    : option == no_warnings_option ? lc::WarningControlKind::Hide
                    : option == warnings_as_errors_option
                        ? lc::WarningControlKind::Error
                        : lc::WarningControlKind::NoError;
                std::string selector = next_value(option, values);
                if (selector == warning_option_global) {
                    selector.clear();
                } else if (!lc::is_warning_selector(selector)) {
                    throw lc::LCompilersException("error: unknown warning '"
                        + selector + "' in '--" + option->get_single_name()
                        + "=" + selector + "'; see '--help=warnings'");
                }
                warning_controls.push_back({kind, selector});
            } else if (option == arch_option || option == march_option) {
                const std::string &value = required_value(option,
                    option == arch_option ? arch_args : march_args);
                compiler_options.march = value;
                opts.arch_values.push_back(value);
                if (option == march_option) {
                    add_deprecated_use(deprecated_uses, "--march",
                        replacement_message("--march=" + value,
                            "--arch=" + value), true);
                }
            } else if (option == cpu_option || option == mcpu_option) {
                const std::string &value = required_value(option,
                    option == cpu_option ? cpu_args : mcpu_args);
                compiler_options.mcpu = value;
                opts.cpu_values.push_back(value);
                if (option == mcpu_option) {
                    add_deprecated_use(deprecated_uses, "--mcpu",
                        replacement_message("--mcpu=" + value,
                            "--cpu=" + value), true);
                }
            } else if (option == tune_option || option == mtune_option) {
                const std::string &value = required_value(option,
                    option == tune_option ? tune_args : mtune_args);
                compiler_options.mtune = value;
                opts.tune_values.push_back(value);
                if (option == mtune_option) {
                    add_deprecated_use(deprecated_uses, "--mtune",
                        replacement_message("--mtune=" + value,
                            "--tune=" + value), true);
                }
            } else if (option == code_model_option) {
                const std::string &value = next_value(option, code_model_args);
                if (value == "tiny") {
                    compiler_options.code_model = lc::CodeModel::Tiny;
                } else if (value == "small") {
                    compiler_options.code_model = lc::CodeModel::Small;
                } else if (value == "kernel") {
                    compiler_options.code_model = lc::CodeModel::Kernel;
                } else if (value == "medium") {
                    compiler_options.code_model = lc::CodeModel::Medium;
                } else if (value == "large") {
                    compiler_options.code_model = lc::CodeModel::Large;
                } else if (value.empty()) {
                    throw lc::LCompilersException(
                        "missing code model value in `--code-model`; "
                        "valid values are: tiny, small, kernel, medium, large");
                } else {
                    throw lc::LCompilersException(
                        "unsupported code model '" + value
                        + "'; valid values are: tiny, small, kernel, medium, large");
                }
                opts.code_model_values.push_back(compiler_options.code_model);
            } else if (option == mcmodel_option) {
                const std::string &value = next_value(option, mcmodel_args);
                throw lc::LCompilersException(value.empty()
                    ? retired_option_error("--mcmodel", "'--code-model=VALUE'")
                    : retired_option_error("--mcmodel=" + value,
                        "'--code-model=" + value + "'"));
            } else if (option == fixed_line_length_option) {
                // Only affects fixed-form source; it does not select it
                compiler_options.fixed_form_line_length = parse_fixed_line_length(
                    next_value(option, fixed_line_length_args));
            } else if (option == default_integer_kind_option) {
                default_integer_kind = parse_default_kind("--default-integer-kind",
                    next_value(option, default_integer_kind_args));
            } else if (option == default_real_kind_option) {
                default_real_kind = parse_default_kind("--default-real-kind",
                    next_value(option, default_real_kind_args));
            } else if (option == pic_option || option == pie_option) {
                // A false value turns off its own mode only, if selected
                lc::RelocationModel mode = option == pic_option
                    ? lc::RelocationModel::PIC : lc::RelocationModel::PIE;
                if (flag_value(option)) {
                    relocation = mode;
                } else if (relocation == mode) {
                    relocation = lc::RelocationModel::Default;
                }
            } else if (option == implicit_typing_option) {
                implicit_typing_state = flag_value(option) ? 1 : -1;
            } else if (option == no_implicit_typing_option
                    || option == disable_implicit_typing_option) {
                implicit_typing_state = flag_value(option) ? -1 : 1;
                if (option == disable_implicit_typing_option) {
                    deprecated_flag(option, "--no-implicit-typing", false);
                }
            } else if (option == implicit_argument_casting_option) {
                implicit_argument_casting_state = flag_value(option) ? 1 : -1;
            } else if (option == no_implicit_argument_casting_option
                    || option == disable_implicit_argument_casting_option) {
                implicit_argument_casting_state = flag_value(option) ? -1 : 1;
                if (option == disable_implicit_argument_casting_option) {
                    deprecated_flag(option, "--no-implicit-argument-casting",
                        true);
                }
            } else if (option == realloc_lhs_option) {
                realloc_lhs_state = flag_value(option) ? 1 : -1;
            } else if (option == no_realloc_lhs_option
                    || option == disable_realloc_lhs_option) {
                realloc_lhs_state = flag_value(option) ? -1 : 1;
                if (option == disable_realloc_lhs_option) {
                    deprecated_flag(option, "--no-realloc-lhs-arrays", true);
                }
            } else if (option == style_suggestions_option) {
                style_suggestions_state = flag_value(option) ? 1 : -1;
            } else if (option == no_style_suggestions_option) {
                style_suggestions_state = flag_value(option) ? -1 : 1;
            } else if (option == separate_compilation_option
                    || option == legacy_generate_object_code) {
                separate_compilation_state = flag_value(option) ? 1 : -1;
                if (option == legacy_generate_object_code) {
                    deprecated_flag(option, "--separate-compilation", true);
                }
            } else if (option == fixed_form_option) {
                fixed_form_state = flag_value(option) ? 1 : -1;
            } else if (option == implicit_interface_option) {
                implicit_interface_state = flag_value(option) ? 1 : -1;
            } else if (option == print_leading_space_option) {
                print_leading_space_state = flag_value(option) ? 1 : -1;
            } else if (option == logical_casting_option) {
                logical_casting_state = flag_value(option) ? 1 : -1;
            } else if (option == legacy_array_sections_option) {
                legacy_array_sections_state = flag_value(option) ? 1 : -1;
            }
        }

        // A forwarded linker option takes its operand from the next linker
        // argument; otherwise the linker would take the next file or
        // library instead. An option that only some linkers take with an
        // operand is followed both ways, so that neither linker takes a file
        // for an operand. `via[i]` is -2 if no way reaches the input `i` as
        // an option or a file, -1 if a way without such an option does, and
        // otherwise the first such option on a way to it.
        size_t n_inputs = opts.link_inputs.size();
        const int unreached = -2;
        std::vector<int> via(n_inputs + 2, unreached);
        via[0] = -1;
        auto reach = [&](size_t j, int from) {
            if (via[j] == unreached || from == -1) via[j] = from;
        };
        auto possible_error = [&](size_t i) {
            const std::string &option = opts.link_inputs[i].value;
            std::vector<std::string> abbreviated
                = lc::linker_option_abbreviations(option);
            if (abbreviated.empty()) {
                return lc::LCompilersException("error: linkers differ in "
                    "whether linker option '" + option + "' takes an "
                    "operand; write '-" + option + "'");
            }
            std::string names = "'" + abbreviated[0] + "'";
            for (size_t j = 1; j < abbreviated.size(); j++) {
                names += (j + 1 == abbreviated.size() ? " or '" : ", '")
                    + abbreviated[j] + "'";
            }
            return lc::LCompilersException("error: linker option '" + option
                + "' may abbreviate " + names + ", which "
                + (abbreviated.size() == 1 ? "takes" : "take")
                + " an operand; write the full name");
        };
        for (size_t i = 0; i < n_inputs; i++) {
            if (via[i] == unreached) continue;
            const LinkInput &input = opts.link_inputs[i];
            if (input.kind != LinkInput::Kind::LinkerArg) {
                reach(i + 1, via[i]);
                continue;
            }
            // The rest are files on this way
            if (input.value == "--") continue;
            bool next_is_linker_arg = i + 1 < n_inputs
                && opts.link_inputs[i + 1].kind == LinkInput::Kind::LinkerArg;
            // The size of `-G` is optional with GNU ld
            if (input.value == "-G") {
                reach(next_is_linker_arg && lc::is_gpsize_operand(
                    opts.link_inputs[i + 1].value) ? i + 2 : i + 1, via[i]);
                continue;
            }
            lc::LinkerOperand operand
                = lc::linker_path_option_takes_operand(input.value)
                ? lc::LinkerOperand::Next
                : lc::linker_option_operand(input.value);
            int from = via[i];
            if (operand == lc::LinkerOperand::Possible && from == -1) {
                from = static_cast<int>(i);
            }
            if (operand != lc::LinkerOperand::Next) reach(i + 1, from);
            if (operand == lc::LinkerOperand::None) continue;
            if (next_is_linker_arg) {
                reach(i + 2, from);
                continue;
            }
            if (operand == lc::LinkerOperand::Possible) {
                throw possible_error(i);
            }
            // Each way to this option passes an option that linkers take
            // differently
            if (via[i] >= 0) throw possible_error(via[i]);
            throw lc::LCompilersException("error: missing operand of linker "
                "option '" + input.value + "'; pass it with another "
                "'--linker-arg'");
        }

        report_deprecated_uses(deprecated_uses, warning_controls,
            opts.option_warnings);

        if (default_integer_kind != 0) {
            compiler_options.po.default_integer_kind = default_integer_kind;
            // Kind 8 integers index arrays of more than 2**31 elements
            if (default_integer_kind == 8) {
                compiler_options.descriptor_index_64 = true;
            }
        }
        if (default_real_kind != 0) {
            compiler_options.po.default_real_kind = default_real_kind;
        }
        compiler_options.relocation_model = relocation;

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

        if (opts.arg_standard == "" || opts.arg_standard == "lf") {
            // The default LFortran behavior, do nothing
        } else if (opts.arg_standard == "f23") {
            compiler_options.show_style_suggestions = false;
            compiler_options.implicit_typing = true;
            compiler_options.implicit_argument_casting = true;
            compiler_options.implicit_interface = true;
            compiler_options.print_leading_space = true;
            compiler_options.logical_casting = false;
            compiler_options.po.realloc_lhs_arrays = true;
            compiler_options.std_f23_conformance = true;
        } else if (opts.arg_standard == "legacy") {
            // f23
            compiler_options.show_style_suggestions = false;
            compiler_options.implicit_typing = true;
            compiler_options.implicit_argument_casting = true;
            compiler_options.implicit_interface = true;
            compiler_options.print_leading_space = true;
            compiler_options.logical_casting = false;

            // legacy options
            compiler_options.fixed_form = true;
            compiler_options.legacy_array_sections = true;
            compiler_options.separate_compilation = true;
        } else {
            throw lc::LCompilersException(
                "The option `--std=" + opts.arg_standard + "` is not supported"
            );
        }

        // An explicit setting takes precedence over the preset of `--std`,
        // in either order
        if (style_suggestions_state != 0) {
            compiler_options.show_style_suggestions = style_suggestions_state > 0;
        }
        if (implicit_typing_state != 0) {
            compiler_options.implicit_typing = implicit_typing_state > 0;
        }
        if (implicit_argument_casting_state != 0) {
            compiler_options.implicit_argument_casting
                = implicit_argument_casting_state > 0;
        }
        if (realloc_lhs_state != 0) {
            compiler_options.po.realloc_lhs_arrays = realloc_lhs_state > 0;
        }
        if (separate_compilation_state != 0) {
            compiler_options.separate_compilation
                = separate_compilation_state > 0;
        }
        if (fixed_form_state != 0) {
            compiler_options.fixed_form = fixed_form_state > 0;
        }
        if (implicit_interface_state != 0) {
            compiler_options.implicit_interface = implicit_interface_state > 0;
        }
        if (print_leading_space_state != 0) {
            compiler_options.print_leading_space
                = print_leading_space_state > 0;
        }
        if (logical_casting_state != 0) {
            compiler_options.logical_casting = logical_casting_state > 0;
        }
        if (legacy_array_sections_state != 0) {
            compiler_options.legacy_array_sections
                = legacy_array_sections_state > 0;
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
        bool explicit_bounds_on = array_bounds_checking->count() > 0;
        bool explicit_bounds_off = no_array_bounds_checking->count() > 0;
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
        if (opts.fixed_form_infer && (endswith(source_file, ".f") || endswith(source_file, ".F"))) {
            compiler_options.fixed_form = true;
        }

        if (opts.cpp && opts.no_cpp) {
            throw LCompilers::LCompilersException("Cannot use --cpp and --no-cpp at the same time");
        } else if(opts.cpp) {
            compiler_options.c_preprocessor = true;
        } else if(opts.no_cpp) {
            compiler_options.c_preprocessor = false;
        // Decide if a file gets preprocessing based on the extension
        // Gfortran does the same thing
        } else if (opts.cpp_infer && (endswith(source_file, ".F90") || endswith(source_file, ".F"))) {
            compiler_options.c_preprocessor = true;
        } else {
            compiler_options.c_preprocessor = false;
        }

        // Propagate descriptor_index_64 to PassOptions
        if (compiler_options.descriptor_index_64) {
            compiler_options.po.descriptor_index_64 = true;
        }
    }

} // namespace LCompilers::CommandLineInterface
