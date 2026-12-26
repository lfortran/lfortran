#include <bin/lfortran_option_docs.h>
#include <libasr/warning_controls.h>

#include <algorithm>
#include <cctype>
#include <cstdio>
#include <iostream>
#include <map>
#include <memory>
#include <sstream>

namespace LCompilers::CommandLineInterface {

    namespace lc = LCompilers;

    std::string canonical_option_key(const CLI::Option *opt) {
        if (!opt) return "";
        for (const std::string &l : opt->get_lnames()) {
            if (opt->check_fname(l) && opt->get_flag_value(l, "") == "false") {
                continue;
            }
            return "--" + l;
        }
        if (!opt->get_snames().empty()) {
            return "-" + opt->get_snames().front();
        }
        return opt->get_name(false, true);
    }

    bool option_supports_no_negation(const CLI::Option *opt) {
        if (!opt) return false;
        for (const std::string &l : opt->get_lnames()) {
            if (opt->check_fname(l) && opt->get_flag_value(l, "") == "false") {
                return true;
            }
        }
        std::string key = canonical_option_key(opt);
        return key == "--warnings" || key == "--warnings-as-errors";
    }

    static std::string to_lower_copy(const std::string &s) {
        std::string out = s;
        std::transform(out.begin(), out.end(), out.begin(),
            [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
        return out;
    }

    static std::string group_key_for_json(const std::string &group_name) {
        std::string key;
        for (char c : group_name) {
            if (c == ' ') break;
            key += static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
        }
        return key;
    }

    static std::string strip_markdown_inline(const std::string &s) {
        // Keep backticks and plain text readable in a terminal; strip markdown
        // links `[text](url)` to `text` and bold `**text**` to `text`.
        std::string out;
        out.reserve(s.size());
        for (std::size_t i = 0; i < s.size(); ) {
            if (s[i] == '[' ) {
                std::size_t close_b = s.find(']', i + 1);
                if (close_b != std::string::npos && close_b + 1 < s.size()
                        && s[close_b + 1] == '(') {
                    std::size_t close_p = s.find(')', close_b + 2);
                    if (close_p != std::string::npos) {
                        out.append(s, i + 1, close_b - i - 1);
                        i = close_p + 1;
                        continue;
                    }
                }
            }
            if (i + 1 < s.size() && s[i] == '*' && s[i + 1] == '*') {
                i += 2;
                continue;
            }
            out.push_back(s[i++]);
        }
        return out;
    }

    static void wrap_paragraph(const std::string &para, std::size_t width,
                               const std::string &first_prefix,
                               const std::string &cont_prefix,
                               std::ostringstream &out) {
        std::istringstream words(para);
        std::string word;
        std::string line;
        bool first = true;
        while (words >> word) {
            const std::string &prefix = first ? first_prefix : cont_prefix;
            std::size_t avail = width > prefix.size() ? width - prefix.size() : 20;
            if (line.empty()) {
                line = word;
            } else if (line.size() + 1 + word.size() <= avail) {
                line += " " + word;
            } else {
                out << prefix << line << "\n";
                line = word;
                first = false;
            }
        }
        if (!line.empty()) {
            const std::string &prefix = first ? first_prefix : cont_prefix;
            out << prefix << line << "\n";
        }
    }

    static void render_markdown_for_terminal(const std::string &md,
                                             std::size_t width,
                                             std::ostringstream &out) {
        std::istringstream in(md);
        std::string raw_line;
        std::string para;
        bool in_code_block = false;
        bool need_blank = false;
        bool prev_was_list = false;

        auto flush_para = [&]() {
            if (para.empty()) return;
            if (need_blank) out << "\n";
            wrap_paragraph(strip_markdown_inline(para), width, "", "", out);
            para.clear();
            need_blank = true;
            prev_was_list = false;
        };

        while (std::getline(in, raw_line)) {
            if (!raw_line.empty() && raw_line.back() == '\r') {
                raw_line.pop_back();
            }
            if (raw_line.rfind("```", 0) == 0) {
                if (!in_code_block) {
                    flush_para();
                    if (need_blank) out << "\n";
                    in_code_block = true;
                    prev_was_list = false;
                } else {
                    in_code_block = false;
                    need_blank = true;
                }
                continue;
            }
            if (in_code_block) {
                out << "  " << raw_line << "\n";
                continue;
            }
            if (raw_line.empty()) {
                flush_para();
                continue;
            }
            if (raw_line.rfind("- ", 0) == 0 || raw_line.rfind("* ", 0) == 0) {
                flush_para();
                if (need_blank && !prev_was_list) {
                    out << "\n";
                }
                wrap_paragraph(strip_markdown_inline(raw_line.substr(2)),
                    width, "  * ", "    ", out);
                need_blank = true;
                prev_was_list = true;
                continue;
            }
            if (!para.empty()) para += " ";
            para += raw_line;
        }
        flush_para();
    }

    std::string format_option_help_terminal(const CLI::App &app,
                                            const CLI::Option *opt,
                                            std::size_t width) {
        auto fmt = std::static_pointer_cast<CLI::Formatter>(app.get_formatter());
        std::string label = fmt->make_option_name(opt, false)
            + fmt->make_option_opts(opt);
        std::string group = opt->get_group();
        std::string short_desc = opt->get_description();
        std::string key = canonical_option_key(opt);
        const char *long_doc = get_option_long_doc(key);

        std::ostringstream out;
        std::string header = label;
        if (!group.empty()) {
            header += "  (" + group + ")";
        }
        out << header << "\n";
        if (!short_desc.empty()) {
            wrap_paragraph(short_desc, width, "  ", "  ", out);
        }
        if (option_supports_no_negation(opt)) {
            std::string neg = key;
            if (neg.rfind("--", 0) == 0) {
                neg = "--no-" + neg.substr(2);
                if (key == "--warnings" || key == "--warnings-as-errors") {
                    neg += "[=W]";
                }
                out << "  Negation: " << neg << "\n";
            }
        }
        if (long_doc != nullptr && long_doc[0] != '\0') {
            out << "\n";
            render_markdown_for_terminal(long_doc, width, out);
        }
        return out.str();
    }

    const CLI::Option *find_option_for_help(const CLI::App &app,
                                            const std::string &query) {
        if (query.empty()) return nullptr;
        std::string bare = query;
        if (bare.rfind("--", 0) == 0) {
            bare = bare.substr(2);
        } else if (bare.rfind("-", 0) == 0) {
            bare = bare.substr(1);
        }
        std::string lower_bare = to_lower_copy(bare);

        for (const CLI::Option *opt : app.get_options()) {
            if (opt->get_group().empty() || opt->get_positional()) {
                continue;
            }
            for (const std::string &s : opt->get_snames()) {
                if (s == bare) return opt;
            }
            for (const std::string &l : opt->get_lnames()) {
                if (to_lower_copy(l) == lower_bare) return opt;
            }
            std::string key = canonical_option_key(opt);
            if (key == "--warnings" && lower_bare == "no-warnings") return opt;
            if (key == "--warnings-as-errors" && lower_bare == "no-warnings-as-errors") return opt;
        }
        return nullptr;
    }

    static std::string json_escape(const std::string &s) {
        std::string out;
        out.reserve(s.size() + 8);
        for (unsigned char c : s) {
            switch (c) {
                case '"':  out += "\\\""; break;
                case '\\': out += "\\\\"; break;
                case '\b': out += "\\b";  break;
                case '\f': out += "\\f";  break;
                case '\n': out += "\\n";  break;
                case '\r': out += "\\r";  break;
                case '\t': out += "\\t";  break;
                default:
                    if (c < 0x20) {
                        char buf[8];
                        std::snprintf(buf, sizeof(buf), "\\u%04x", c);
                        out += buf;
                    } else {
                        out.push_back(static_cast<char>(c));
                    }
            }
        }
        return out;
    }

    void dump_cli_docs_json(const CLI::App &app, std::ostream &out) {
        auto fmt = std::static_pointer_cast<CLI::Formatter>(app.get_formatter());

        // Preserve option group order as registered on `app`
        std::vector<std::string> group_names;
        for (const CLI::Option *opt : app.get_options()) {
            std::string g = opt->get_group();
            if (g.empty() || opt->get_positional()) continue;
            if (std::find(group_names.begin(), group_names.end(), g) == group_names.end()) {
                group_names.push_back(g);
            }
        }

        out << "{\n";
        out << "  \"groups\": [\n";
        for (std::size_t gi = 0; gi < group_names.size(); ++gi) {
            const std::string &g = group_names[gi];
            out << "    {\n";
            out << "      \"name\": \"" << json_escape(g) << "\",\n";
            out << "      \"key\": \"" << json_escape(group_key_for_json(g)) << "\",\n";
            out << "      \"options\": [\n";
            std::vector<const CLI::Option *> opts_in_group;
            for (const CLI::Option *opt : app.get_options()) {
                if (!opt->get_positional() && opt->get_group() == g) {
                    opts_in_group.push_back(opt);
                }
            }
            for (std::size_t oi = 0; oi < opts_in_group.size(); ++oi) {
                const CLI::Option *opt = opts_in_group[oi];
                std::string key = canonical_option_key(opt);
                std::string label = fmt->make_option_name(opt, false)
                    + fmt->make_option_opts(opt);
                const char *ldoc = get_option_long_doc(key);
                std::string long_desc = ldoc ? ldoc : "";
                out << "        {\n";
                out << "          \"key\": \"" << json_escape(key) << "\",\n";
                out << "          \"label\": \"" << json_escape(label) << "\",\n";
                out << "          \"short_desc\": \"" << json_escape(opt->get_description()) << "\",\n";
                out << "          \"long_desc\": \"" << json_escape(long_desc) << "\",\n";
                out << "          \"supports_no_negation\": "
                    << (option_supports_no_negation(opt) ? "true" : "false") << ",\n";
                out << "          \"takes_value\": "
                    << (opt->get_expected_max() > 0 ? "true" : "false") << "\n";
                out << "        }" << (oi + 1 < opts_in_group.size() ? "," : "") << "\n";
            }
            out << "      ]\n";
            out << "    }" << (gi + 1 < group_names.size() ? "," : "") << "\n";
        }
        out << "  ],\n";

        // Subcommands (skip build-conditional `server` from #ifdef WITH_LSP
        // so generated docs and completion are identical across build configs)
        std::vector<const CLI::App *> subcommands;
        for (const CLI::App *sc : app.get_subcommands({})) {
            if (sc->get_name() == "server") {
                continue;
            }
            subcommands.push_back(sc);
        }
        out << "  \"subcommands\": [\n";
        for (std::size_t i = 0; i < subcommands.size(); ++i) {
            out << "    {\"name\": \"" << json_escape(subcommands[i]->get_name())
                << "\", \"description\": \"" << json_escape(subcommands[i]->get_description())
                << "\"}" << (i + 1 < subcommands.size() ? "," : "") << "\n";
        }
        out << "  ],\n";

        // Warnings
        const auto &winfos = lc::warning_infos();
        out << "  \"warnings\": [\n";
        for (std::size_t i = 0; i < winfos.size(); ++i) {
            std::string state = winfos[i].name == lc::WarningName::DeprecatedOption
                ? "on by default, except quiet aliases"
                : "on by default";
            out << "    {\"selector\": \"" << json_escape(winfos[i].selector)
                << "\", \"description\": \"" << json_escape(winfos[i].description)
                << "\", \"default\": \"" << json_escape(state)
                << "\"}" << (i + 1 < winfos.size() ? "," : "") << "\n";
        }
        out << "  ],\n";

        // Warning groups
        const auto &wgroups = lc::warning_groups();
        out << "  \"warning_groups\": [\n";
        for (std::size_t i = 0; i < wgroups.size(); ++i) {
            out << "    {\"selector\": \"" << json_escape(wgroups[i].selector)
                << "\", \"description\": \"" << json_escape(wgroups[i].description)
                << "\"}" << (i + 1 < wgroups.size() ? "," : "") << "\n";
        }
        out << "  ],\n";

        // Deprecated options
        const auto &deps = get_deprecated_option_docs();
        out << "  \"deprecated\": [\n";
        for (std::size_t i = 0; i < deps.size(); ++i) {
            out << "    {\"old\": \"" << json_escape(deps[i].old_spelling)
                << "\", \"replacement\": \"" << json_escape(deps[i].replacement)
                << "\", \"warns_by_default\": "
                << (deps[i].warns_by_default ? "true" : "false")
                << "}" << (i + 1 < deps.size() ? "," : "") << "\n";
        }
        out << "  ]\n";
        out << "}\n";
    }

    const std::vector<DeprecatedOptionDoc> &get_deprecated_option_docs() {
        static const std::vector<DeprecatedOptionDoc> docs = {
            // Warn by default
            {"--march=VALUE", "--arch=VALUE", true},
            {"--mcpu=VALUE", "--cpu=VALUE", true},
            {"--mtune=VALUE", "--tune=VALUE", true},
            {"--disable-implicit-argument-casting", "--no-implicit-arg-casting", true},
            {"--disable-realloc-lhs-arrays", "--no-realloc-lhs-arrays", true},
            {"-fdefault-real-8", "--default-real-kind=8", true},
            {"-fdefault-double-8", "omit it; double precision already stays kind 8, even with --default-real-kind=8", true},
            {"--generate-object-code", "--separate-compilation (not -c)", true},
            {"--dump-all-passes", "--dump-passes", true},
            {"--dump-all-passes-fortran", "--dump-passes-f90", true},
            {"--clean-temp", "--clean-temps", true},
            {"--module-mangling", "--mangle=mod", true},
            {"--intrinsic-module-mangling", "--mangle=intrinsic-mod", true},
            {"--global-mangling", "--mangle=global", true},
            {"--intrinsic-mangling", "--mangle=intrinsic", true},
            {"--all-mangling", "--mangle=all", true},
            {"--bindc-mangling", "--mangle=bindc", true},
            {"--apply-fortran-mangling", "--mangle=fortran", true},
            // Quiet by default (reported with --warnings=deprecated-option, extra, or all)
            {"-fPIC", "--pic", false},
            {"-fPIE", "--pie", false},
            {"-Wl,ARG1,ARG2", "--linker-arg=ARG1 --linker-arg=ARG2 (one per argument, in order)", false},
            {"-fdefault-integer-8", "--default-integer-kind=8", false},
            {"--disable-implicit-typing", "--no-implicit-typing", false},
            {"--no-color", "--color=never", false},
            {"--array-bounds-checking, --no-array-bounds-checking", "--bounds-check, --no-bounds-check", false},
            {"--strict-array-bounds-checking", "--strict-bounds-check", false},
            {"--implicit-argument-casting, --no-implicit-argument-casting", "--implicit-arg-casting, --no-implicit-arg-casting", false},
            {"--print-targets", "--show-targets", false},
            {"--print-c-include-dir", "--show-c-include-dir", false},
            {"--show-gpu-kernel-source", "--show-gpu-kernel", false},
            {"--verify-all-passes", "--verify-passes", false},
            {"--with-intrinsic-mods", "--intrinsic-mods", false},
            {"--print-leading-space", "--leading-space", false},
            {"--internal-procedure-thunks=N", "--max-proc-thunks=N", false},
            {"--device-compiler=CMD", "--gpu-compiler=CMD", false},
            {"--gpu-allow-cpu-fallback", "--gpu-cpu-fallback", false},
            {"--gpu-loop-transforms=LIST", "--gpu-loop-opts=LIST", false},
            {"--gpu-split-min-iterations=N", "--gpu-split-min=N", false},
            {"--mangle-underscore", "--mangle=underscore", false},
            {"--mangle-underscore-external", "--mangle=underscore-ext", false},
        };
        return docs;
    }

    static const std::map<std::string, const char *> &option_long_doc_map() {
        static const std::map<std::string, const char *> docs = {
            // ================================================================
            // Standard Driver Options
            // ================================================================
            {"--help",
R"(Print the command-line usage summary and exit. Passing `--help=<category>`
prints only the options in that category (for example, `--help=warnings`
lists every warning selector, group, and precedence rule; `--help=optimization`
prints optimization options).

Passing `--help=<option>` (for example, `lfortran --help=fast` or
`lfortran --help=-O`) prints the full documentation for that individual option
formatted for an 80-column terminal.)"},

            {"-S",
R"(Stop after compiling Fortran source to target assembly (`.s`) without
assembling or linking. Unless `-o FILE` is specified, the output file is
written to `<stem>.s` in the current working directory.

Only supported with the LLVM backend (`--backend=llvm`). Combining `-o` with
multiple input files is rejected.)"},

            {"-c",
R"(Compile and assemble each input source file to an object file (`.o`) without
linking. Unless `-o FILE` is specified, each input writes `<stem>.o` in the
current working directory. Multiple input files may be compiled in a single
invocation, with per-file extension inference (`--fixed-form-infer`,
`--cpp-infer`), unless `-o` is also given.

In the default monolithic mode of the LLVM backend, `-c` embeds pre-pass ASR
into a `.lfortran_asr` section inside the object file so ASR passes and native
codegen can run across the whole program at link time. Pass
`--separate-compilation` to emit standalone native object code immediately.)"},

            {"-o",
R"(Write the compiler's output to `FILE` instead of the default output path
(`<stem>.out` or `<stem>.exe` on Windows for executables, `<stem>.o` for `-c`,
`<stem>.s` for `-S`, or `stdout` for `-E`).

Cannot be combined with multiple input files when `-c`, `-S`, or `-E` is
specified.

```console
lfortran -o hello hello.f90
lfortran -c -o build/mod.o src/mod.f90
```)"},

            {"-v",
R"(Enable verbose driver output, printing each external command executed by
LFortran (such as C/C++ compiler invocations, LLD or external linker command
lines, and executed programs) as well as verbose interactive prompt output.

Unlike `--verbose` (which traces internal ASR pass start and end events to
`stderr`), `-v` focuses on external toolchain and driver actions.)"},

            {"-E",
R"(Run LFortran's built-in C preprocessor on the input file and exit without
compiling, assembling, or linking. Preprocessed source is written to `-o FILE`
if given, or to `stdout` otherwise.

Preprocessing runs unconditionally with `-E` even if `--cpp` is not passed,
and honors `-D`, `-U`, `-I`, and warning controls. Cannot be combined with
`--from-asr` or with `-o` and multiple input files.

```console
lfortran -E -DREAL32 foo.F90 -o foo.f90
```)"},

            {"-l",
R"(Link against the library named `LIB` (repeatable). LFortran preserves the
exact command-line order of input files, `-L`, `-l`, and `--linker-arg` when
invoking the linker, so library dependencies and archive grouping flags
(`--whole-archive` / `--no-whole-archive`) behave as written.

```console
lfortran main.f90 -L/opt/lib -llapack -lblas -o main
```)"},

            {"-L",
R"(Add directory `DIR` to the linker's library search path (repeatable). Preserved
in command-line order alongside input files, `-l`, and `--linker-arg`. When
using the built-in LLD linker, user `-L` directories are searched before system
library paths.)"},

            {"-I",
R"(Add directory `DIR` to the search path for both Fortran `INCLUDE` / C
preprocessor `#include` files and compiled `.mod` module files (repeatable).
For `INCLUDE` statements, the directory containing the current source file is
always searched first. For `.mod` files, `-J DIR` (or `.` when `-J` is unset)
is searched before `-I` directories.)"},

            {"-J",
R"(Specify the directory `DIR` where compiled `.mod` module files are written.
`DIR` is also the first user directory searched when loading `.mod` files,
ahead of `-I` directories and the current working directory. If `-J` is
repeated, the last value wins.

```console
lfortran -c -J build/mod src/my_mod.f90 -o build/my_mod.o
```)"},

            {"-g",
R"(Emit DWARF debugging information in LLVM IR so debuggers (`gdb`, `lldb`) can
inspect source locations and variables. When LFortran is built with runtime
stacktrace support, linking with `-g` also invokes `llvm-dwarfdump` (and
`dsymutil` on macOS) to embed source-line tables for runtime error stacktraces.)"},

            {"-D",
R"(Define a C preprocessor macro `MACRO` with value `VALUE`, or `1` if `=VALUE` is
omitted (repeatable). `-D` does not enable C preprocessing on its own; pass
`--cpp`, `--cpp-infer` (by file extension), or `-E` for macros to take
effect.

`-D` and `-U` are applied strictly in command-line order, so `-DX -UX` leaves
`X` undefined while `-UX -DX` defines it.

```console
lfortran --cpp -DREAL32 -DOPEN_MPI=yes -c solver.f90
```)"},

            {"-U",
R"(Undefine a C preprocessor macro `MACRO`, including predefined macros such as
`__LFORTRAN__` (repeatable). Applied in command-line order together with `-D`
when C preprocessing is active (`--cpp`, `--cpp-infer`, or `-E`).)"},

            {"--version",
R"(Print LFortran's version string, platform, linked LLVM version, default target
triple, and (when built with LSP support) language server version information,
then exit with status 0.)"},

            {"--connect",
R"(Connect the interactive LFortran prompt to an already running Jupyter kernel
described by connection file `FILE`, instead of starting a new kernel. Only
applies when no source files are passed. Exiting a `--connect` prompt detaches
without stopping the kernel, so the session continues until the kernel itself
stops.

```console
lfortran --connect /tmp/lfortran-0123abcd.json
```)"},

            {"--fpe-trap",
R"(Enable runtime floating-point exception trapping at program startup. Accepts a
comma-separated list of exception names (whitespace around names is ignored):
`invalid`, `zero`, `overflow`, `underflow`, `inexact`, and `denormal`. An
unrecognized name is a command-line error.

Supported on Linux (`feenableexcept` plus x86 MXCSR for `denormal`), macOS
x86_64 and ARM64, and Windows (`_controlfp_s`). On WebAssembly and unsupported
targets, the generated program prints a runtime warning instead of trapping.

```console
lfortran --fpe-trap=invalid,zero,overflow prog.f90 -o prog
```)"},

            // ================================================================
            // Optimization Options
            // ================================================================
            {"--fast",
R"(Recommended release mode for best performance on the host CPU (alias:
`-Ofast`). Runs LFortran's aggressive ASR optimization passes (dead-code
removal, procedure/frame argument specialization, compile-time constant
folding, function inlining, allocatable promotion, loop fusion, blocked matrix
multiplication, etc.) together with LLVM `-O3`.

Implies native host CPU targeting (`--cpu=native`) unless `--arch`, `--cpu`,
`--tune`, or `--target` is explicitly specified. Turns runtime checks off
(pass `--bounds-check` to re-enable array bounds checks) and tells LLVM that
the corresponding runtime errors cannot happen (`nsw`, `noalias`, TBAA, and
fast-math `nnan`/`ninf`). Add `--no-fast-math` if your code relies on strict
IEEE `NaN`/`Inf` semantics.

Cannot be combined with `--fast-safe`. Passing `--no-fast` cancels an earlier
`--fast` or `-Ofast`.

```console
lfortran --fast prog.f90 -o prog
lfortran --fast --no-fast-math prog.f90 -o prog
```)"},

            {"--fast-safe",
R"(Run the full `--fast` ASR and LLVM `-O3` optimization pipeline and native CPU
selection while keeping every runtime check enabled. Unlike `--fast`, LLVM is
not told that runtime errors cannot happen (no `nsw`, `noalias`/TBAA UB
assumptions, or fast-math), so any failing runtime check is reported cleanly
rather than becoming undefined behavior.

Cannot be combined with `--fast` or `-Ofast`. Explicit `--bounds-check` or
`--no-bounds-check` overrides the array bounds check setting.

```console
lfortran --fast-safe prog.f90 -o prog
```)"},

            {"--fast-math",
R"(Allow fast-math floating-point optimizations (`nnan`/`ninf` flags and glibc
`libmvec` vectorized math on Linux) when compiling with `--fast` or `-Ofast`
(default: on under `--fast`).

Pass `--no-fast-math` alongside `--fast` or `-Ofast` to preserve IEEE `NaN`
and `Inf` semantics while keeping the rest of `--fast`'s optimizations. Has no
effect without `--fast` (levels `-O1`, `-O2`, `-O3`, and `-Os` always preserve
IEEE floating-point semantics).

```console
lfortran --fast --no-fast-math ieee_code.f90 -o ieee_code
```)"},

            {"--bounds-check",
R"(Enable runtime array bounds checking (default: on). Automatically disabled by
`--fast` / `-Ofast`, but kept on by default under `-O0`, `-O1`, `-O2`, `-O3`,
`-Os`, and `--fast-safe`.

An explicit `--bounds-check` or `--no-bounds-check` always overrides the mode
default (for example, `--fast --bounds-check` or `-O2 --no-bounds-check`).
Passing `--no-bounds-check` also disables `--strict-bounds-check`.)"},

            {"--strict-bounds-check",
R"(Enable strict runtime array bounds checking in addition to standard bounds
checks, requiring arrays passed to procedures (and dummy/return/struct arrays)
to match expected sizes exactly (default: off).

Cleared automatically if `--no-bounds-check` is passed or if `--fast` disables
bounds checking.)"},

            {"--stack-arrays",
R"(Allocate automatic, local, and eligible temporary arrays (including numeric
function-result and elementwise-expression temporaries passed to `CALL`
statements) on the call stack (`alloca`) instead of the heap (`malloc`)
(default: off).

Stack allocation avoids heap overhead for small arrays and reclaims storage on
statement or procedure exit, while user-declared `allocatable` variables and
`allocatable`/`pointer` function results retain heap semantics. Large arrays
may exceed the OS stack limit.

```console
lfortran --fast --stack-arrays prog.f90 -o prog
```)"},

            {"-O",
R"(Select an LLVM optimization level: `0` (default), `1`, `2`, `3`, `s` (optimize
for code size), or `fast` (alias for `--fast`). Accepted primarily for
compatibility with build systems such as CMake that pass `-O2`/`-O3`; for
LFortran release builds, `--fast` (with `--no-fast-math` if IEEE `NaN`/`Inf`
semantics are required) or `--fast-safe` is recommended.

Without `-O` or with `-O0`, the LLVM backend runs no IR optimization passes
(WebAssembly targets keep LLVM's default codegen level so per-function locals
stay within engine limits). Levels `-O1`, `-O2`, `-O3`, and `-Os` wire directly
to the corresponding LLVM optimization pipeline and target-machine codegen
level while keeping runtime array bounds checking on (`--no-bounds-check` to
disable), preserving IEEE floating-point semantics (no fast-math), and
targeting a portable CPU (no `--cpu=native`).

When repeated, the last `-O` flag wins. A later `-O0`..`-O3`/`-Os` overrides
an earlier `-Ofast` unless `--fast` was also passed explicitly, and `--no-fast`
cancels an earlier `--fast` or `-Ofast`.

```console
lfortran -O2 prog.f90 -o prog
lfortran -O2 --no-bounds-check prog.f90 -o prog
```)"},

            // ================================================================
            // Warning Options
            // ================================================================
            {"--warnings",
R"(Control which compiler warnings are reported. Accepts an optional selector
attached with `=`: a specific warning name (`implicit-save`,
`deprecated-option`) or a group (`all`, `extra`). Run `lfortran --help=warnings`
to list all warning names, groups, and defaults.

Without a selector, `--warnings` restores every warning to its default state,
and `--no-warnings` silences all warnings. Specificity precedence is: warning
name > group > global option; at equal specificity, the last option wins.
Style suggestions are controlled separately by `--style-suggestions`.

```console
lfortran --no-warnings --warnings=implicit-save prog.f90
lfortran --warnings=deprecated-option prog.f90
```)"},

            {"--warnings-as-errors",
R"(Promote reported warnings matching the optional selector `=W` (or all reported
warnings when `=W` is omitted) to compilation errors. Use
`--no-warnings-as-errors[=W]` to keep matching warnings as warnings.

Uses the same selector names, groups, and specificity rules as `--warnings`.
A hidden warning is never promoted to an error, and style suggestions are never
made errors.

```console
lfortran --warnings-as-errors --no-warnings-as-errors=deprecated-option prog.f90
```)"},

            {"--style-suggestions",
R"(Report Fortran style suggestions (default: on in `--std=lf`, off in `--std=f23`
and `--std=legacy`). An explicit `--style-suggestions` or
`--no-style-suggestions` overrides the `--std` preset in either order. Style
suggestions are independent of `--warnings` and are never turned into errors by
`--warnings-as-errors`.)"},

            {"--error-banner",
R"(Append the bug-reporting footer note after rendered diagnostics when using
`--error-format=human` (default: on). Pass `--no-error-banner` to omit the
note from diagnostic output.)"},

            {"--error-format",
R"(Select the diagnostic output format: `human` (default, multi-line output with
source snippets, carets, and optional error banner) or `short` (single-line
compact diagnostics suitable for editors and log parsers, with no banner).

```console
lfortran --error-format=short prog.f90
```)"},

            // ================================================================
            // Language Options
            // ================================================================
            {"--std",
R"(Select a Fortran standard/dialect preset: `lf` (default LFortran mode), `f23`
(ISO Fortran 2023 conformance), or `legacy` (older Fortran 77/legacy codebases).
Cannot be combined with `--infer`. Any explicit language option overrides the
preset's default in either order.

- `--std=f23`: enables stricter Fortran 2023 conformance checks and defaults
  `--no-style-suggestions`, `--implicit-typing`, `--implicit-arg-casting`,
  `--implicit-interface`, `--leading-space`, `--no-logical-casting`, and
  `--realloc-lhs-arrays`.
- `--std=legacy`: applies the same defaults as `f23` except it leaves
  `--realloc-lhs-arrays` off and strict F2023 checks off, and additionally
  defaults `--fixed-form`, `--legacy-array-sections`, and
  `--separate-compilation`.

```console
lfortran --std=f23 --no-implicit-typing prog.f90
lfortran --std=legacy old_code.f
```)"},

            {"--infer",
R"(Enable scripting-style type inference mode (default: off), where the first
plain `=` assignment to an undeclared variable declares it with the inferred
type and `:=` declarations emit no warning. Cannot be combined with `--std`.)"},

            {"--fixed-form",
R"(Parse input files as fixed-form Fortran (columns 1–5 statement labels, column 6
continuation character, `C`/`*` in column 1 comments; default: off, enabled by
`--std=legacy`). An explicit `--fixed-form` or `--no-fixed-form` overrides
`--fixed-form-infer` for all files in the invocation.)"},

            {"--fixed-form-infer",
R"(Automatically select fixed-form parsing per file based on its filename
extension: `.f`, `.for`, `.ftn` and `.fpp` (also in uppercase) are parsed as
fixed form, while `.f90`, `.f95`, `.f03`, `.f08`, `.f18` and `.f23` (also with an
uppercase `F`) are parsed as free form (default: off). Useful when compiling
mixed Fortran 77 and modern Fortran codebases such as LAPACK. Overridden by an
explicit `--fixed-form` or `--no-fixed-form`.)"},

            {"--fixed-line-length",
R"(Set the active line length for fixed-form Fortran source files (default: `72`).
Characters past column `N` are ignored and continued character literals are
padded with blanks to column `N`. Accepts an integer `>= 7`, or `none` (or `0`)
for unlimited line length with no truncation or padding.

Repeatable (every value is validated and the last wins). Does not enable
`--fixed-form` on its own and has no effect in free-form mode.

```console
lfortran --fixed-form --fixed-line-length=132 old.f
lfortran --fixed-form --fixed-line-length=none wide.f
```)"},

            {"--implicit-typing",
R"(Allow standard Fortran implicit typing (`I`–`N` default to `integer`, other
initial letters to `real`) in program units without `implicit none` (default:
off in `--std=lf`, on in `--std=f23` and `--std=legacy`). Explicit
`--implicit-typing` / `--no-implicit-typing` overrides `--std` in either order.)"},

            {"--implicit-interface",
R"(Allow calling external procedures without an explicit `interface` block
(default: off in `--std=lf`, on in `--std=f23` and `--std=legacy`). Explicit
`--implicit-interface` / `--no-implicit-interface` overrides `--std` in either
order.)"},

            {"--implicit-arg-casting",
R"(Allow implicit type casting of actual arguments to match dummy argument types
in procedure calls (default: off in `--std=lf`, on in `--std=f23` and
`--std=legacy`). Explicit `--implicit-arg-casting` /
`--no-implicit-arg-casting` overrides `--std` in either order.)"},

            {"--logical-casting",
R"(Allow implicit conversions between `logical` and `integer` values in
assignments and array initializers (default: off, including under `--std=f23`
and `--std=legacy`). Explicit `--logical-casting` / `--no-logical-casting`
overrides `--std` in either order.)"},

            {"--logical-short-circuit",
R"(Short-circuit evaluation of logical `.and.` and `.or.` expressions so the
right-hand operand is skipped when the left-hand operand already determines the
result (default: off). Permitted (though not required) by the Fortran standard,
and useful for legacy code such as `if (i >= 1 .and. a(i) == x)`.)"},

            {"--realloc-lhs-arrays",
R"(Automatically reallocate allocatable left-hand-side arrays on assignment when
unallocated or when the shape differs from the right-hand side, per Fortran
2003+ semantics (default: off in `--std=lf` and `--std=legacy`, on in
`--std=f23`). Allocatable scalars are always reallocated automatically.)"},

            {"--legacy-array-sections",
R"(Allow Fortran 77 storage-sequence association, such as passing an array element
`a(i)` where an array dummy argument is expected and referencing elements past
a trailing dimension of `1` (as in `a(lda, 1)` used like `a(lda, *)`)
(default: off, enabled by `--std=legacy`).)"},

            {"--default-integer-kind",
R"(Set the kind of the default `integer` type to `4` (default) or `8` (ILP64).
Setting `--default-integer-kind=8` also automatically enables
`--descriptor-index-64` so array descriptors can index arrays with more than
2^31 elements. Repeatable; the last valid value wins.

```console
lfortran --default-integer-kind=8 -c ilp64_solver.f90
```)"},

            {"--default-real-kind",
R"(Set the kind of the default `real` type and undecorated real literals to `4`
(default) or `8`. `double precision` and `d`-exponent literals (`1.0d0`)
always remain kind `8`. Repeatable; the last valid value wins.)"},

            {"--descriptor-index-64",
R"(Use 64-bit integer indices (`integer(8)`) inside array descriptors and array
indexing intrinsics so arrays with more than 2^31 elements are supported
(default: off; implied automatically by `--default-integer-kind=8`). Propagated
into `.mod` metadata for separate compilation.)"},

            {"--coarray",
R"(Enable Fortran coarray support via LFortran's PRIF/Caffeine lowering pass
(default: off). When linking, automatically links `libcaffeine-smp-seq.a` and
`libgasnet-smp-seq.a` from the resolved coarray library directory unless a
caffeine library is already provided or `--coarray-lib-dir=none` is set.

```console
lfortran --coarray coarray_prog.f90 -o coarray_prog
```)"},

            {"--coarray-lib-dir",
R"(Specify the directory containing the coarray runtime archives
(`libcaffeine-smp-seq.a`, `libgasnet-smp-seq.a`), or pass `none` to disable
automatic coarray library linking.

Resolution order: `--coarray-lib-dir`, then the `LFORTRAN_COARRAY_LIB_DIR`
environment variable, then auto-detection relative to LFortran's runtime
library directory (`../caffeine/lib`, `caffeine/lib`, and the runtime library
directory itself).

```console
lfortran --coarray --coarray-lib-dir=/opt/caffeine/lib prog.f90 -o prog
```)"},

            // ================================================================
            // Preprocessing Options
            // ================================================================
            {"--cpp",
R"(Run LFortran's built-in C preprocessor before prescanning and parsing
(default: off). Explicit `--cpp` or `--no-cpp` overrides `--cpp-infer` for all
files in the invocation. Honors `-D`, `-U`, and `-I`.

Under `--cpp`, `#line <number> ["filename"]` and numeric line markers
(`# <number> ["filename"] [flags]`) set the logical location used by `__LINE__`
and `__FILE__`. Omitting the filename keeps the current logical name; C string
escapes such as `\056` and `\x2E` are decoded (with NUL terminating the name);
`#line` operands expand macros while numeric markers do not; and included files
restore the caller's logical location on return. Logical filenames do not alter
include search paths or parser diagnostic remapping.

```console
lfortran --cpp -DDEBUG=1 prog.f90 -o prog
```)"},

            {"--cpp-infer",
R"(Automatically enable C preprocessing per file based on its filename extension:
names with an uppercase `F`, such as `.F90`, `.F95`, `.F` and `.FOR`, and `.fpp`
are preprocessed, while `.f90`, `.f95`, `.f` and `.for` are not (default: off).
Overridden by an explicit `--cpp` or `--no-cpp`.)"},

            {"--prescan",
R"(Run LFortran's prescanner before tokenization and parsing (default: on).
Prescanning handles line continuations, fixed-form column truncation
(`--fixed-line-length`), Fortran `INCLUDE` expansion, and free-form `!$`
conditional compilation lines when `--openmp` is active. Fixed-form files
always run prescanning even if `--no-prescan` is passed.)"},

            {"--show-prescan",
R"(Run C preprocessing (if enabled) and prescanning on the input file, print the
resulting source code to `stdout`, and exit without compiling.)"},
            // ================================================================
            // Output and Debugging Options
            // ================================================================
            {"--show-tokens",
R"(Lex the prescanned input file, print the pickled token stream one token per
line to `stdout`, and exit without parsing or compiling. Honors `--cpp`,
`--prescan`, `--fixed-form`, and warning controls.)"},

            {"--show-ast",
R"(Parse the input Fortran file into an Abstract Syntax Tree (AST), print it to
`stdout`, and exit without running semantic analysis. Output formatting is
controlled by `--tree`, `--json`, `--visualize`, `--indent`/`--no-indent`,
`--color`, and `--loc`/`--no-loc`.)"},

            {"--show-ast-f90",
R"(Parse the input file into an AST, reconstruct Fortran source code directly from
the AST via `ast_to_src`, print it to `stdout` (colored according to `--color`),
and exit.)"},

            {"--show-asr",
R"(Parse and semantically analyze the input file into an Abstract Semantic
Representation (ASR), print it to `stdout`, and exit without code generation.
By default no ASR passes are run; combine with `--pass` (and optionally
`--cumulative`) to inspect ASR after specific passes.

Output format is controlled by `--tree`, `--json`, `--clojure`, `--visualize`,
`--indent`/`--no-indent`, `--loc`/`--no-loc`, `--member-names`/`--no-member-names`,
`--intrinsic-mods`, and `--color`. Also accepts `--from-asr` / `.asr` inputs.)"},

            {"--show-llvm",
R"(Run the ASR pass pipeline (default passes, or those selected with `--pass`),
lower ASR to LLVM IR (applying `--fast` or `-O1`..`-O3`/`-Os` LLVM passes when
enabled), print the LLVM IR to `stdout`, and exit. Supports `--from-asr` /
`.asr` inputs and requires an LLVM-enabled build.)"},

            {"--show-mlir",
R"(Run the ASR pass pipeline, lower ASR to MLIR, print the resulting MLIR to
`stdout`, and exit. Requires LFortran built with `-DWITH_MLIR=yes`.)"},

            {"--show-llvm-from-mlir",
R"(Run the ASR pass pipeline, lower ASR to MLIR and then to LLVM IR, print the
resulting LLVM IR to `stdout`, and exit. Requires LFortran built with
`-DWITH_MLIR=yes`.)"},

            {"--show-c",
R"(Run the C-backend ASR passes, translate ASR to C source code, print it to
`stdout`, and exit without invoking a C compiler.)"},

            {"--show-cpp",
R"(Translate ASR to C++ (Kokkos) source code, print it to `stdout`, and exit
without invoking a C++ compiler.)"},

            {"--show-asm",
R"(Compile the input file through the LLVM backend (honoring `--pass`, `--fast`,
`-O*`, and target options), print the target assembly to `stdout`, and exit.
Requires an LLVM-enabled build.)"},

            {"--show-wat",
R"(Lower ASR through LFortran's native WebAssembly backend to WASM bytes, decode
them to WebAssembly Text (WAT) format, print the WAT to `stdout`, and exit.)"},

            {"--show-julia",
R"(Translate ASR to Julia source code, print it to `stdout`, and exit.)"},

            {"--show-lean",
R"(Translate ASR to Lean 4 source code (prototype verification/modeling output,
distinct from `--backend=lean`), print it to `stdout`, and exit.)"},

            {"--show-fortran",
R"(Run the `unique_symbols` pass (or the pass list given by `--pass`), lower ASR
back to Fortran source code via `asr_to_fortran`, print it to `stdout`, and
exit. Useful for inspecting the effect of ASR transformation passes.)"},

            {"--show-gpu-kernel",
R"(Run GPU offloading ASR passes for the backend selected by `--gpu` (`cuda`,
`cuda_cpu`, `hip`, or `metal`) and print the generated CUDA/HIP or Metal kernel
source to `stdout`, then exit. Requires `--gpu` to be set.

```console
lfortran --gpu=cuda --show-gpu-kernel loop.f90
```)"},

            {"--show-targets",
R"(Print the list of CPU/GPU targets registered in the linked LLVM libraries and
exit with status 0. Requires an LLVM-enabled build.)"},

            {"--show-c-include-dir",
R"(Print the directory containing LFortran's `ISO_Fortran_binding.h` C header and
exit with status 0. Useful in build scripts compiling C code that interoperates
with LFortran via `ISO_C_BINDING` / CFI descriptors.)"},

            {"--show-stacktrace",
R"(Prepend LFortran's internal C++ call stack to rendered compiler error messages
when using `--error-format=human` (default: off). Intended for debugging
internal compiler errors and filing bug reports.)"},

            {"--from-asr",
R"(Parse the input file as lossless ASR text (the Clojure/EDN format produced by
`--show-asr --clojure`) instead of Fortran source. Enabled automatically when a
single `.asr` input file is passed.

Supports `--verify-asr`, `--show-asr`, `--show-llvm`, `-S`, `-c`, and linking
with `--backend=llvm`. Cannot be mixed with Fortran source files or `.ll` files.)"},

            {"--verify-asr",
R"(Parse a standalone ASR text file (`--from-asr` or `.asr`) and run LFortran's
internal `asr_verify` invariant checker without executing any passes, then exit
(`0` if valid, `1` if verification fails, `2` if parsing fails). Cannot be
combined with `--show-asr`, `--show-llvm`, `-S`, `-c`, `--pass`, or
`--skip-pass`.)"},

            {"--intrinsic-mods",
R"(Include intrinsic module symbol tables when printing ASR via `--show-asr`
(pickle, `--tree`, `--json`, `--visualize`) or `--dump-passes` (default: off,
so output focuses on user code).)"},

            {"--color",
R"(Control ANSI color output for diagnostics, AST/ASR dumps, `fmt`, and `mod`:
`auto` (default), `always`, or `never` (quiet alias: `--no-color`). Repeatable;
the last value wins.

In `auto` mode, colors are disabled if the `NO_COLOR` environment variable is
set to any non-empty value (per https://no-color.org). Otherwise colors are
enabled only when every relevant output stream is a terminal (`stderr` for
normal compilation; both `stderr` and `stdout` for `--show-prescan`,
`--show-tokens`, `--show-ast`, `--show-asr`, and `--show-ast-f90`; `stdout` for
`fmt` and `mod --show-asr`). In `kernel` mode, `auto` enables colors unless
`NO_COLOR` is set. For binaries compiled with `-g`, `--color=never` also
disables stacktrace colors.

```console
lfortran --color=never prog.f90
lfortran --color=always --show-asr prog.f90 | less -R
```)"},

            {"--runtime-color",
R"(Enable ANSI colors in runtime error diagnostics emitted by compiled programs
(default: off). In LLVM codegen, emits a startup call to enable colored runtime
error output to `stderr`.)"},

            {"--indent",
R"(Indent printed AST and ASR output (`--show-ast`, `--show-asr`, including
`--clojure` EDN; default: on). Pass `--no-indent` for compact single-line
output.)"},

            {"--loc",
R"(Include source location metadata in JSON AST/ASR output (`--json`,
`--visualize`, and `--dump-passes --json`; default: on). Pass `--no-loc` to
omit location fields for smaller diffs.)"},

            {"--member-names",
R"(Include ASR field/member names in `--show-asr --clojure` EDN output (default:
on). Passing `--no-member-names` emits compact positional EDN form and requires
both `--show-asr` and `--clojure`.)"},

            {"--tree",
R"(Format `--show-ast` or `--show-asr` output as an ASCII tree (default: off).
When combined with `--dump-passes`, also writes `pass_tree_<NN>_<pass>.txt`
files after each pass.)"},

            {"--json",
R"(Format `--show-ast` or `--show-asr` output as JSON, respecting `--loc` /
`--no-loc` (default: off). When combined with `--dump-passes`, also writes
`pass_json_<NN>_<pass>.json` files after each pass.)"},

            {"--clojure",
R"(Print lossless ASR in canonical Clojure/EDN format with `--show-asr` (also
supported with `--lookup-name`; default: off). Output round-trips back into
LFortran via `--from-asr` or `.asr` files and respects `--indent`/`--no-indent`
and `--member-names`/`--no-member-names`.

```console
lfortran --show-asr --clojure prog.f90 > prog.asr
lfortran --verify-asr prog.asr
```)"},

            {"--visualize",
R"(Generate an interactive HTML AST/ASR visualization (`visualize<hash>.html` in
the current working directory) and open it in the default web browser when
combined with `--show-ast` or `--show-asr` (default: off). When combined with
`--dump-passes`, writes `pass_viz_<NN>_<pass>.html` files without opening a
browser.)"},

            {"--time-report",
R"(Print a compilation timing breakdown (allocator usage, file reading, Src-to-ASR,
per-pass ASR timings, `.mod` generation, LLVM IR creation, LLVM optimization,
object emission, linking, and total time in milliseconds) to `stdout` (default:
off).)"},

            {"--save-temps",
R"(Preserve the private temporary build directory (`$TMPDIR/lfortran-<host>-<pid>-<id>`)
instead of deleting it when compilation finishes, and print its path to
`stderr` if any temporary files were created (default: off). Useful for
inspecting intermediate objects, C/GPU sources, and linker inputs.)"},

            {"--clean-temps",
R"(Scan `TMPDIR` (default `/tmp`) for stale `lfortran-<host>-<pid>-*` temporary
directories owned by the current user on this host whose compiler process no
longer exists (for example, after `SIGKILL` or a power loss), remove them,
print each removed path to `stdout`, and exit with status 0.)"},

            // ================================================================
            // Pass and Transformation Options
            // ================================================================
            {"--pass",
R"(Run only the specified comma-separated list of ASR pass names (case-insensitive,
whitespace ignored) instead of the default pass pipeline. Unknown pass names
print all supported passes to `stderr` and exit with status 1.

Works with `--show-asr`, `--show-llvm`, `--show-c`, `--show-fortran`, `-c`,
`-S`, and linking. Combine with `--cumulative` to run the entire default
pipeline up to the named pass.

```console
lfortran --show-asr --pass=implied_do_loops,array_op prog.f90
lfortran --show-asr --cumulative --pass=nested_vars prog.f90
```)"},

            {"--skip-pass",
R"(Skip the specified comma-separated list of ASR pass names during compilation or
`--dump-passes`. All pass names are validated against LFortran's pass registry.

```console
lfortran --show-llvm --skip-pass=unused_functions prog.f90
```)"},

            {"--verify-passes",
R"(Run LFortran's `asr_verify` invariant checker after every ASR pass (default:
off in Release builds; always on in Debug/assertion builds). If an invariant
violation is detected, prints diagnostics and exits with status 3.)"},

            {"--dump-passes",
R"(Run the default ASR pass pipeline on the input file and write pickled ASR files
(`pass_<NN>_<pass>.clj`) to the current directory after each pass, then
continue normal compilation (default: off). Also writes `.json`, `.txt`, or
`.html` per-pass files when `--json`, `--tree`, or `--visualize` is set, and
writes generated Metal/CUDA device code when `--gpu` is active. Cannot be used
with `--from-asr`.)"},

            {"--dump-passes-f90",
R"(Run the default ASR pass pipeline on the input file and write ASR lowered back
to Fortran (`pass_fortran_<NN>_<pass>.f90`) after each pass, then continue
normal compilation (default: off). Cannot be used with `--from-asr`.)"},

            {"--cumulative",
R"(When combined with `--pass`, execute every pass in the default ASR pipeline
from the beginning up to and including the named pass, rather than running only
the named pass in isolation (default: off).)"},

            {"--max-proc-thunks",
R"(Set the maximum number of active host-procedure instances that can
simultaneously hold a procedure value (procedure pointer, dummy procedure, or
`c_funloc`) of one of its internal procedures that captures host variables
(default: `8`, valid range: `1` to `1000000`).

LFortran compiles a static pool of `K` small thunk procedures instead of
executable-stack trampolines so procedure values remain plain C code addresses
without requiring an executable stack. If more than `K` recursive host
activations hold a thunk at the same time, the program stops with an error;
recompile with a larger `--max-proc-thunks` (for example, Knuth's "man or boy"
test with `k = 10` needs `384`).

```console
lfortran --max-proc-thunks=384 man_or_boy.f90 -o man_or_boy
```)"},

            {"--mangle",
R"(Enable symbol mangling options using a comma-separated list (repeatable; empty
values and trailing commas are rejected). Valid values:

- `mod`: mangle module names.
- `intrinsic-mod`: mangle intrinsic module names and their symbols.
- `global`: mangle symbols inside global symbol modules.
- `intrinsic`: mangle compiler-generated `_lcompilers_*` intrinsic helpers.
- `bindc`: include `BIND(C)` procedures and variables in mangling.
- `fortran`: prefix leading-underscore symbol names with `f` for valid Fortran
  identifiers (useful with `--show-fortran`).
- `underscore`: mangle by appending `_` instead of a per-unit unique ID.
- `underscore-ext`: append one trailing `_` to global procedure definitions and
  external interfaces (excluding `BIND(C)` with a binding label) for
  GFortran/LAPACK ABI compatibility.
- `all`: mangle all eligible symbols.

Note: `mod`, `intrinsic-mod`, `global`, `intrinsic`, `bindc`, and `all` take
effect when combined with `--separate-compilation` or one of `underscore`,
`fortran`, or `underscore-ext`.

```console
lfortran --mangle=underscore-ext -c lapack_caller.f90
lfortran --mangle=mod,global,underscore -c a.f90
```)"},

            // ================================================================
            // Backend and Codegen Options
            // ================================================================
            {"--backend",
R"(Select the code generation backend: `llvm` (default), `c`, `cpp`, `x86`,
`wasm`, `fortran`, `mlir`, or `lean`.

- `llvm`: default native/WASM backend via LLVM.
- `c`: translate to C and compile with `LFORTRAN_CC` / `CC` / `gcc`.
- `cpp`: translate to C++ (Kokkos) and compile with `g++`.
- `x86`: LFortran's direct x86 machine-code backend (without LLVM).
- `wasm`: LFortran's direct WebAssembly backend (without LLVM).
- `fortran`: translate to Fortran and compile with `gfortran`.
- `mlir`: lower via MLIR (requires `-DWITH_MLIR=yes`).
- `lean`: executable Lean 4 backend (single input file; cannot use `-c`/`-S`).

```console
lfortran --backend=c hello.f90 -o hello
```)"},

            {"--openmp",
R"(Enable OpenMP directive parsing, lowering, and runtime linking (`libomp` on
LLVM/MSVC/LLD, `-fopenmp` on C++; default: off). Pass `--openmp` at both
compile and link steps. Also enables free-form `!$` conditional compilation
lines during prescanning.)"},

            {"--openmp-lib-dir",
R"(Specify the directory containing the OpenMP runtime library (`libomp.so`/`.a`,
`libomp.dylib`, or `libomp.lib`), overriding `LFORTRAN_OPENMP_LIB_DIR` and
automatic discovery across `OpenMP_ROOT`, `CONDA_PREFIX`, Homebrew/MacPorts,
and LFortran's runtime directory.

```console
lfortran --openmp --openmp-lib-dir="$CONDA_PREFIX/lib" prog.f90 -o prog
```)"},

            {"--rtlib",
R"(Retain runtime library procedures in generated LLVM IR by skipping the
`unused_functions` ASR pass (default: off).)"},

            {"--separate-compilation",
R"(Compile each translation unit directly into standalone native `.o` object code
instead of monolithic `.lfortran_asr` object embedding (default: off; enabled
by `--std=legacy`). Modules imported via `.mod` files are treated as defined in
other translation units, and per-unit symbol mangling is enabled for compiler
intrinsics.

```console
lfortran -c --separate-compilation mod.f90
lfortran --separate-compilation main.f90 mod.o -o main
```)"},

            {"--linker-arg",
R"(Pass a single argument `ARG` directly to the linker (repeatable; empty values
are rejected). Preserved in exact command-line order alongside input files,
`-L`, and `-l`, so position-sensitive flags such as `--whole-archive` /
`--no-whole-archive` apply only to the intended libraries.

For CUDA links (`nvcc`), arguments are forwarded via `-Xlinker`. A file after
`--` stays a file for the linker even if its name starts with `-`.

```console
lfortran main.o --linker-arg=-rpath --linker-arg=/opt/lib -lfoo -o main
lfortran --linker-arg=--whole-archive -lfoo --linker-arg=--no-whole-archive main.o -o main
```)"},

            {"--static",
R"(Create a statically linked executable, linking against `lfortran_runtime_static`
and passing `-static` to the linker (omitted on macOS; default: off). Cannot be
combined with `--shared`.)"},

            {"--shared",
R"(Build a shared library (`-shared`; default: off). Cannot be combined with
`--static`. In monolithic mode, automatically exports public symbols, defaults
the relocation model to `--pic` if unset, and does not require a main program.)"},

            {"--linker",
R"(Select the linker for the LLVM backend: `lld` (built-in LLD, the default on
native Linux and macOS builds without MLIR), or an external compiler driver
such as `clang` or `gcc` (also configurable via `LFORTRAN_LINKER`). Windows
always uses `link.exe`.

```console
lfortran --linker=gcc main.f90 -o main
```)"},

            {"--linker-path",
R"(Specify the directory containing the external linker executable (also
configurable via `LFORTRAN_LINKER_PATH`). Ignored when the built-in LLD linker
is used; also used to locate `clang` when building the Metal GPU runtime.)"},

            {"--linker-crt",
R"(Select the C runtime startup files and compiler builtins used by the built-in
Linux ELF LLD linker: `lfortran` (default: bundled/installed `compiler-rt` with
GCC fallback), `gcc` (system CRT and GCC runtime), or `compiler-rt` (system CRT
and LLVM `compiler-rt` explicitly). Only supported with built-in Linux LLD.)"},

            {"--sysroot",
R"(Specify an explicit target C runtime sysroot directory for the built-in Linux
ELF LLD linker. Must be an existing directory; enables strict sysroot mode so
host libraries are not mixed with target libraries. Only supported with
built-in Linux LLD.

```console
lfortran --sysroot=/opt/sysroot --linker-crt=gcc main.f90 -o main
```)"},

            {"--target",
R"(Generate code for the given LLVM target triple (default: host target triple).
Automatically updates `c_long_double_kind` and `c_pointer_kind` for
`ISO_C_BINDING` and suppresses `--fast`'s implicit `--cpu=native`. Supports
cross-linking targets such as `wasm32-unknown-emscripten` (`EMSDK_PATH`) and
`wasm32-wasi` (`WASI_SDK_PATH`).

```console
lfortran --target=wasm32-unknown-emscripten hello.f90 -o hello.js
```)"},

            {"--arch",
R"(Select the target instruction-set architecture for an LLVM-based backend (`llvm`
or `mlir`; repeatable, last wins). Pass `native` to detect the host ISA.
Overrides the instruction-set portion of `--cpu` in either order, and
suppresses `--fast`'s implicit `--cpu=native`.

```console
lfortran --fast --arch=x86-64-v3 --tune=znver4 prog.f90 -o prog
```)"},

            {"--cpu",
R"(Select both the target CPU instruction set and scheduling model for an
LLVM-based backend (repeatable, last wins). Pass `native` for the host CPU.
Explicit `--arch` and `--tune` override the respective parts in either order.
Under `--fast` and `--fast-safe`, defaults to `native` unless `--arch`,
`--cpu`, `--tune`, or `--target` is specified.)"},

            {"--tune",
R"(Tune instruction scheduling for the specified CPU without changing the target
instruction set for an LLVM-based backend (repeatable, last wins). Pass
`native` for the host CPU. Overrides the tuning portion of `--cpu` in either
order.)"},

            {"--code-model",
R"(Select the LLVM code model: `tiny`, `small`, `kernel`, `medium`, or `large`
(repeatable; every value is validated and the last wins). Requires an
LLVM-based backend (`llvm` or `mlir`) and is validated against target support
(for example, `--code-model=medium` on x86-64 for programs with more than 2 GB
of static data).

```console
lfortran --code-model=medium large_static.f90 -o large_static
```)"},

            {"--pic",
R"(Generate position-independent code suitable for shared libraries (BigPIC;
default: off). Preserved in command-line order with `--pie` and `--no-pic`.
WebAssembly targets always retain their static relocation model.)"},

            {"--pie",
R"(Generate position-independent code suitable for a position-independent
executable (marking non-interposable definitions `dso_local`; default: off).
Does not pass `-pie` to the linker; add `--linker-arg=-pie` to link a PIE
executable. WebAssembly targets retain their static relocation model.)"},

            {"--wasm-html",
R"(When linking with `--target=wasm*-emscripten` (`EMSDK_PATH` required), append
`.html` to the `-o` output path so `emcc` generates `.html`, `.js`, and `.wasm`
files (default: off).)"},

            {"--emcc-embed",
R"(Forward `--embed-file PATH` to `emcc` when linking with
`--target=wasm*-emscripten`, embedding a file or directory into the Emscripten
virtual filesystem.

```console
lfortran --target=wasm32-unknown-emscripten --wasm-html --emcc-embed=data/ app.f90 -o app
```)"},

            {"-s",
R"(Forward a `-sSETTING[=VALUE]` option to the Emscripten driver (`emcc`) when
linking with an LLVM-based backend and a `wasm*-emscripten` target (repeatable;
accepts `-sSETTING` or `-s SETTING`). User settings are appended after
LFortran's default stack and memory settings so they can override them.

```console
lfortran --target=wasm32-unknown-emscripten -sMODULARIZE -sEXPORT_ES6 prog.f90 -o prog.js
```)"},

            {"--gpu",
R"(Enable GPU offloading for `do concurrent` (and `!$omp parallel do` when
`--gpu-offload-omp-loops` is set). Valid values: `metal` (macOS Metal), `cuda`
(NVIDIA CUDA via `nvcc`), `cuda_cpu` (CPU emulation of CUDA device code via
host `c++`, testable without a GPU), and `hip` (AMD ROCm HIP via `hipcc`).
Without `--fast` (or `--fast-safe`) the device code is not optimized: each
kernel is the plain lowering of its loop.

```console
lfortran --gpu=cuda --gpu-arch=sm_90 prog.f90 -o prog
```)"},

            {"--gpu-compiler",
R"(Select the device compiler driver used to compile and link GPU kernels
(defaults to `nvcc` for `--gpu=cuda`, `hipcc` for `--gpu=hip`, and `c++` for
`--gpu=cuda_cpu`). Not used for `--gpu=metal`.)"},

            {"--gpu-arch",
R"(Specify the target GPU architecture for `--gpu=cuda` (for example, `sm_90`,
`sm_120`) or `--gpu=hip` (for example, `gfx942`). Defaults to `native` (the
GPU(s) of the compiling machine). Ignored under `--gpu=cuda_cpu`.)"},

            {"--gpu-overlap",
R"(Enable CUDA programmatic dependent launch on `sm_90` or newer GPUs so a kernel
can start launching while the previous kernel in the stream finishes (default:
off). Only active for `--gpu=cuda` when `--gpu-arch` is unset or `sm_90`+.)"},

            {"--gpu-lazy-init",
R"(Defer CUDA/HIP device context creation until the program's first GPU call
instead of initializing the context at program startup (default: off).)"},

            {"--gpu-offload-omp-loops",
R"(Offload `!$omp parallel do` loops onto the selected GPU backend in addition to
`do concurrent` loops (default: off, where `!$omp parallel do` targets host
threads).)"},

            {"--gpu-cpu-fallback",
R"(Run a parallel loop that uses a construct unsupported by the selected GPU
(such as `real(8)` on Metal, `real(10)`/`real(16)`, or I/O) on the CPU with a
warning instead of failing compilation (default: off). Internal GPU offloading
errors still fail compilation.)"},

            {"--gpu-loop-opts",
R"(Select device loop transformations applied before GPU offloading on CUDA-family
backends (`cuda`, `cuda_cpu`, `hip`): `all` (default), `none`, or a
comma-separated subset of `fuse`, `swap`, `split`, `jam`, and `skew`. Takes
effect only with `--fast` or `--fast-safe`; without them no loop
transformation runs.

```console
lfortran --gpu=cuda --fast --gpu-loop-opts=fuse,split prog.f90 -o prog
```)"},

            {"--gpu-cache-bytes",
R"(Override the assumed GPU last-level cache size in bytes used by GPU loop
transformations (default: `-1`, which queries the device cache size at
runtime). Takes effect only with `--fast` or `--fast-safe`.)"},

            {"--gpu-split-min",
R"(Minimum iteration count required for GPU index-set loop splitting (default:
`131072`). Smaller loops run unsplit; pass `0` to split every eligible loop
that has an interior. Takes effect only with `--fast` or `--fast-safe`.)"},

            // ================================================================
            // Symbol and Lookup Options
            // ================================================================
            {"--lookup-name",
R"(Look up the ASR symbol definition at the 1-based `--line` and `--column`
coordinates in the input file, print a JSON array of symbol definitions
(`kind`, `location`, `name`, `filename`) to `stdout`, and exit. Cannot be used
with `--from-asr`.

```console
lfortran --lookup-name --line=5 --column=12 prog.f90
```)"},

            {"--rename-symbol",
R"(Find all occurrences of the symbol at the 1-based `--line` and `--column`
coordinates in the input file, print a JSON array of their locations to
`stdout`, and exit without modifying any files. Cannot be used with
`--from-asr`.)"},

            {"--line",
R"(1-based source line number required by `--lookup-name` and `--rename-symbol`.)"},

            {"--column",
R"(1-based source column number required by `--lookup-name` and
`--rename-symbol`.)"},

            {"--symtab-only",
R"(Run only the AST-to-ASR symbol table pass and skip executable statement bodies
(default: off). Useful with `--show-asr` or `--semantics-only` to inspect
declarations without checking or lowering procedure bodies.)"},

            // ================================================================
            // Miscellaneous Options
            // ================================================================
            {"--continue-compilation",
R"(Continue past syntax and semantic errors (and across multiple input files) to
report as many diagnostics as possible in a single run (default: off). If any
error occurred, no `.mod` or `.o` files are written and LFortran exits with a
non-zero status.)"},

            {"--semantics-only",
R"(Run parsing and semantic analysis (AST to ASR), render any diagnostics, and
exit without running ASR passes or code generation (default: off). Cannot be
used with `--from-asr`.)"},

            {"--leading-space",
R"(Prepend a leading blank space `" "` to list-directed (`*`) `print` and `write`
output for compatibility with traditional Fortran line-printer carriage-control
conventions (default: off in `--std=lf`, on in `--std=f23` and `--std=legacy`).)"},

            {"--interactive-parse",
R"(Enable interactive/REPL cell parsing and evaluation rules (such as top-level
statements outside a `program` unit) when processing input files (default:
off). Primarily used for testing and debugging interactive mode.)"},

            {"--verbose",
R"(Print internal ASR pass start and end trace lines (`ASR Pass starts/ends`) to
`stderr` during compilation (default: off). Distinct from `-v`, which prints
external compiler and linker commands.)"},

            {"--ignore-pragma",
R"(Ignore compiler declaration pragmas (`!LF$`, `!GCC$`, `!DIR$`) during semantic
analysis (default: off).)"},

            {"--detect-leaks",
R"(Enable runtime memory-leak detection in executables built with the LLVM
backend (default: off). Switches runtime allocations to LFortran's tracked
debug allocator, frees module globals cleanly at exit, and prints a report of
any unfreed allocations when the program terminates.)"},

            // ================================================================
            // LSP Options
            // ================================================================
            {"--show-errors",
R"(Run AST-to-ASR semantic analysis with warning controls applied, print LSP-style
JSON diagnostics (`uri`, `diagnostics` with `range`, `message`, `severity`,
`source`) to `stdout`, and exit with status 0. Cannot be used with
`--from-asr`.)"},

            {"--show-document-symbols",
R"(Extract document symbols from the input Fortran file, print them as an
LSP-style JSON array (`kind`, `location`, `name`, `filename`) to `stdout`, and
exit with status 0. Cannot be used with `--from-asr`.)"},
        };
        return docs;
    }

    const char *get_option_long_doc(const std::string &canonical_name) {
        const auto &m = option_long_doc_map();
        auto it = m.find(canonical_name);
        if (it == m.end()) return nullptr;
        return it->second;
    }

    std::vector<std::string> get_all_documented_option_keys() {
        std::vector<std::string> keys;
        for (const auto &kv : option_long_doc_map()) {
            keys.push_back(kv.first);
        }
        return keys;
    }

} // namespace LCompilers::CommandLineInterface
