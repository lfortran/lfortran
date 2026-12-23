#include <algorithm>
#include <cctype>
#include <cstdio>
#include <cstring>
#include <ctime>
#include <deque>
#include <filesystem>
#include <string>
#include <vector>

#include <libasr/assert.h>
#include <libasr/string_utils.h>
#include <lfortran/parser/preprocessor_internal.h>
#include <lfortran/utils.h>

namespace LCompilers::LFortran {

using namespace cpp_detail;

namespace {

// ---------------------------------------------------------------------------
// Date/time helpers for __DATE__ and __TIME__
// ---------------------------------------------------------------------------

std::tm get_local_tm(std::time_t when) {
    std::tm tm;
#if defined(_WIN32)
    localtime_s(&tm, &when);
#else
    localtime_r(&when, &tm);
#endif
    return tm;
}

std::string format_date(const std::tm &tm) {
    static const char *months[] = {"Jan", "Feb", "Mar", "Apr", "May", "Jun",
        "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"};
    char buffer[16];
    std::snprintf(buffer, sizeof(buffer), "%s %2d %04d",
        months[tm.tm_mon], tm.tm_mday, tm.tm_year + 1900);
    return std::string(buffer);
}

std::string format_time(const std::tm &tm) {
    char buffer[16];
    std::snprintf(buffer, sizeof(buffer), "%02d:%02d:%02d",
        tm.tm_hour, tm.tm_min, tm.tm_sec);
    return std::string(buffer);
}

// ---------------------------------------------------------------------------
// Shared #define / #undef / -D / -U parsing
// ---------------------------------------------------------------------------

// Parses the parameter list of a function-like macro definition starting just
// after `(`. Returns "" with `cur` just after `)`, or the error message with
// `cur` at the offending character/comment.
std::string parse_macro_parameters(const unsigned char *&cur,
        std::vector<std::string> &args) {
    auto skip_space = [&cur]() {
        const unsigned char *comment = skip_directive_space(cur);
        if (comment != nullptr) cur = comment;
        return comment == nullptr;
    };
    if (!skip_space()) return "Unterminated comment";
    while (*cur != ')') {
        const unsigned char *arg_end = identifier_end(cur);
        if (arg_end == cur) return "syntax error in macro parameter list";
        std::string arg = slice(cur, arg_end);
        if (std::find(args.begin(), args.end(), arg) != args.end()) {
            return "duplicate macro parameter '" + arg + "'";
        }
        args.push_back(std::move(arg));
        cur = arg_end;
        if (!skip_space()) return "Unterminated comment";
        if (*cur == ',') {
            cur++;
            if (!skip_space()) return "Unterminated comment";
            if (*cur == ')') return "syntax error in macro parameter list";
        } else if (*cur != ')') {
            return "syntax error in macro parameter list";
        }
    }
    cur++;
    return "";
}

// Parses a macro definition starting at `cur` (after `#define` or `-D`).
// `body_end` is the end of the logical line (excluding `\n`).
// Returns "" on success, "variadic" for unsupported `...` parameter lists, or
// an error message with `err_pos` pointing at the offending character.
std::string parse_define_body(const unsigned char *cur,
        const unsigned char *body_end, std::string &name, CPPMacro &macro,
        const unsigned char *&err_pos) {
    const unsigned char *comment = skip_directive_space(cur);
    if (comment != nullptr) {
        err_pos = comment;
        return "Unterminated comment";
    }
    const unsigned char *name_end = identifier_end(cur);
    if (name_end == cur) {
        err_pos = cur;
        return "macro names must be identifiers";
    }
    name = slice(cur, name_end);
    cur = name_end;
    macro = CPPMacro{};
    if (*cur == '(') {
        macro.function_like = true;
        cur++;
        std::string error = parse_macro_parameters(cur, macro.args);
        if (!error.empty()) {
            err_pos = cur;
            if (cur[0] == '.' && cur[1] == '.' && cur[2] == '.') {
                return "variadic";
            }
            return error;
        }
        skip_blanks(cur);
    } else if (cur < body_end) {
        if (is_directive_blank(*cur)) {
            skip_blanks(cur);
        }
        // Otherwise (e.g. `#define X+1`, `#define X=1`, `#define X/**/2`),
        // the body starts immediately at `cur`.
    }
    const unsigned char *trimmed_end = trim_trailing_blanks(cur, body_end);
    if (trimmed_end > cur) {
        macro.expansion = slice(cur, trimmed_end);
    }
    return "";
}

std::string define_command_line_macro(cpp_symtab &macro_definitions,
        const std::string &option) {
    std::string text = option;
    std::size_t idx = text.find('=');
    if (idx != std::string::npos) {
        text[idx] = ' ';
    } else {
        text += " 1";
    }
    const unsigned char *start = reinterpret_cast<const unsigned char *>(text.c_str());
    const unsigned char *end = start + text.size();
    std::string name;
    CPPMacro md;
    const unsigned char *err_pos = start;
    std::string err = parse_define_body(start, end, name, md, err_pos);
    if (!err.empty()) {
        if (err == "variadic") return "syntax error in macro parameter list";
        return err;
    }
    macro_definitions[name] = std::move(md);
    return "";
}

std::string undefine_command_line_macro(cpp_symtab &macro_definitions,
        const std::string &option) {
    const unsigned char *start = reinterpret_cast<const unsigned char *>(option.c_str());
    const unsigned char *comment = skip_directive_space(start);
    if (comment != nullptr) return "Unterminated comment";
    const unsigned char *end = identifier_end(start);
    if (end == start) {
        if (*start == '\0') return "no macro name given";
        return "macro names must be identifiers";
    }
    macro_definitions.erase(slice(start, end));
    return "";
}

// ---------------------------------------------------------------------------
// Conditional compilation stack (#if / #ifdef / #ifndef / #elif* / #else / #endif)
// ---------------------------------------------------------------------------

enum class DirectiveType { If, Ifdef, Ifndef };

std::string to_string(DirectiveType type) {
    switch (type) {
        case DirectiveType::If:     return "if";
        case DirectiveType::Ifdef:  return "ifdef";
        case DirectiveType::Ifndef: return "ifndef";
    }
    return "unknown";
}

struct ConditionalFrame {
    bool active = true;
    bool branch_enabled = true;
    bool enabled_branch_executed = false;
    bool else_seen = false;
    DirectiveType type = DirectiveType::If;
    Location loc;
};

class ConditionalStack {
    std::vector<ConditionalFrame> stack_;
    bool enabled_ = true;

    [[noreturn]] static void after_else_error(const ConditionalFrame &frame,
            const std::string &directive_name, uint32_t first, uint32_t last) {
        Location loc;
        loc.first = first;
        loc.last = last;
        throw PreprocessorError(diag::Diagnostic(
            "#" + directive_name + " after #else", diag::Level::Error,
            diag::Stage::CPreprocessor, {
                diag::Label("", {loc}),
                diag::Label("the conditional began here", {frame.loc}, false)
            }));
    }

public:
    bool is_enabled() const { return enabled_; }

    // Enters a new `#if` / `#ifdef` / `#ifndef`. `eval_cond` is called only
    // when the enclosing branch is active. Returns whether the enclosing branch
    // was active (so the caller knows whether to drop_input).
    template <typename EvalFn>
    bool enter(DirectiveType type, const Location &loc, EvalFn &&eval_cond) {
        ConditionalFrame frame;
        frame.active = enabled_;
        frame.type = type;
        frame.loc = loc;
        if (frame.active) {
            bool cond = eval_cond();
            frame.branch_enabled = cond;
            frame.enabled_branch_executed = cond;
            enabled_ = cond;
        } else {
            frame.branch_enabled = false;
        }
        stack_.push_back(frame);
        return frame.active;
    }

    // Handles `#elif` / `#elifdef` / `#elifndef`. `eval_cond` is called only
    // when the conditional is active and no prior branch was taken.
    template <typename EvalFn>
    bool handle_elif(const std::string &directive_name, uint32_t first,
            uint32_t last, EvalFn &&eval_cond) {
        if (stack_.empty()) {
            Location loc{first, last};
            throw PreprocessorError("#" + directive_name
                + " encountered outside of #ifdef or #ifndef", loc);
        }
        ConditionalFrame &frame = stack_.back();
        if (frame.else_seen) {
            after_else_error(frame, directive_name, first, last);
        }
        if (!frame.active) return false;
        if (!frame.branch_enabled && !frame.enabled_branch_executed) {
            bool cond = eval_cond();
            frame.branch_enabled = cond;
            if (cond) frame.enabled_branch_executed = true;
        } else {
            frame.branch_enabled = false;
        }
        enabled_ = frame.branch_enabled;
        return true;
    }

    bool handle_else(uint32_t first, uint32_t last) {
        if (stack_.empty()) {
            Location loc{first, last};
            throw PreprocessorError(
                "#else encountered outside of #ifdef or #ifndef", loc);
        }
        ConditionalFrame &frame = stack_.back();
        if (frame.else_seen) {
            after_else_error(frame, "else", first, last);
        }
        frame.else_seen = true;
        if (!frame.active) return false;
        if (!frame.branch_enabled && !frame.enabled_branch_executed) {
            frame.branch_enabled = true;
            frame.enabled_branch_executed = true;
        } else {
            frame.branch_enabled = false;
        }
        enabled_ = frame.branch_enabled;
        return true;
    }

    bool handle_endif(uint32_t first, uint32_t last) {
        if (stack_.empty()) {
            Location loc{first, last};
            throw PreprocessorError(
                "#endif encountered outside of #ifdef or #ifndef", loc);
        }
        bool was_active = stack_.back().active;
        stack_.pop_back();
        if (was_active) enabled_ = true;
        return was_active;
    }

    void check_unterminated() const {
        if (!stack_.empty()) {
            const ConditionalFrame &frame = stack_.back();
            throw PreprocessorError("Unterminated #" + to_string(frame.type),
                frame.loc);
        }
    }
};

// ---------------------------------------------------------------------------
// Fortran line helpers (shared for free-form line joining & literal scanning)
// ---------------------------------------------------------------------------

// Returns the length of an OpenMP sentinel at `p` (`!$` conditional
// compilation sentinel or `!$omp` directive sentinel), or 0 if `p` starts a
// regular Fortran `!` comment.
size_t omp_sentinel_len(const unsigned char *p) {
    if (p[0] != '!' || p[1] != '$') return 0;
    unsigned char c = p[2];
    if (c == ' ' || c == '\t' || c == '&' || c == '\n' || c == '\r' || c == '\0') {
        return 2;
    }
    if ((p[2] == 'o' || p[2] == 'O')
            && (p[3] == 'm' || p[3] == 'M')
            && (p[4] == 'p' || p[4] == 'P')) {
        unsigned char after = p[5];
        if (!(std::isalnum(after) || after == '_')) {
            return 5;
        }
    }
    return 0;
}

// Joins each of the last `n_join` lines of the free-form Fortran text that a
// macro replacement wrote to `output` from `start` with the line after it, as
// the prescanner joins a continuation line, or removes it if it is a blank or
// comment line.
void join_surplus_lines(std::string &output, size_t start, size_t n_join) {
    struct Line {
        size_t begin, end;
        size_t last, comment;
        char begin_quote, quote;
        bool directive;
    };
    const size_t none = std::string::npos;
    std::vector<Line> lines;
    size_t begin = start;
    while (begin > 0 && output[begin - 1] != '\n') begin--;
    Line line = {begin, 0, none, none, 0, 0, false};
    char quote = 0;
    bool leading = false;
    bool first = output.find_first_not_of(directive_blanks, begin) >= start;
    for (size_t i = start; i < output.size(); i++) {
        char c = output[i];
        if (c == '\n') {
            line.end = i;
            line.quote = quote;
            lines.push_back(line);
            line = {i + 1, 0, none, none, quote, 0, false};
            leading = true;
            first = true;
            continue;
        }
        if (line.comment != none || line.directive
                || is_directive_blank(static_cast<unsigned char>(c))) {
            continue;
        }
        bool first_char = first;
        first = false;
        if (first_char && quote == 0 && c == '#') {
            line.directive = true;
        } else if (leading && c == '&') {
            leading = false;
        } else if (quote == 0 && c == '!') {
            line.comment = i;
        } else {
            leading = false;
            line.last = i;
            if (quote != 0) {
                if (c == quote) quote = 0;
            } else if (c == '"' || c == '\'') {
                quote = c;
            }
        }
    }
    LCOMPILERS_ASSERT(n_join <= lines.size());
    for (size_t k = lines.size(); k-- > lines.size() - n_join;) {
        const Line &l = lines[k];
        if (l.directive) continue;
        size_t next = l.end + 1;
        size_t next_end = std::min(output.find('\n', next), output.size());
        bool sentinel = l.comment != none
            && output.compare(l.comment, 2, "!$") == 0;
        if (l.begin >= start && l.begin_quote == 0 && l.last == none
                && !sentinel) {
            output.erase(l.begin, next - l.begin);
        } else if (l.last != none && output[l.last] == '&') {
            size_t q = std::min(output.find_first_not_of(directive_blanks, next),
                output.size());
            if (q < next_end && output[q] == '&') {
                output.erase(l.last, q + 1 - l.last);
            } else if (l.quote == 0 && q < next_end && output[q] != '!'
                    && output[q] != '#') {
                output.erase(l.last, q - l.last);
            }
        }
    }
}

// ---------------------------------------------------------------------------
// OutputWriter: centralizes output, LocationManager intervals & -E newlines
// ---------------------------------------------------------------------------

class OutputWriter {
    LocationManager &lm_;
    const std::string &input_;
    const unsigned char *string_start_;
    bool fixed_form_;
    std::string output_;
    size_t pending_newlines_ = 0;
    size_t pending_start_ = 0;
    std::vector<uint32_t> include_starts_;
    std::vector<LocationManager::FileLocations> includes_;

    void interval_end(size_t output_len, size_t input_len,
            size_t input_interval_len, uint32_t interval_type) {
        lm_.files.back().out_start0.push_back(source_offset(output_len));
        lm_.files.back().in_start0.push_back(source_offset(input_len));
        lm_.files.back().in_size0.push_back(source_offset(input_interval_len));
        lm_.files.back().interval_type0.push_back(interval_type);
    }

    void interval_end_type_0(size_t output_len, size_t input_len) {
        size_t input_interval_len = output_len - lm_.files.back().out_start0.back();
        interval_end(output_len, input_len, input_interval_len, 0);
    }

    void emit_pending_newlines(size_t input_pos) {
        interval_end_type_0(output_.size(), input_pos);
        output_.append(pending_newlines_, '\n');
        interval_end_type_0(output_.size(), input_pos);
        pending_newlines_ = 0;
    }

    void add_pending_newlines(const unsigned char *src_start,
            const unsigned char *src_end, size_t output_start) {
        size_t n = std::count(src_start, src_end, '\n');
        size_t kept = std::count(output_.begin() + output_start, output_.end(), '\n');
        if (kept > n && !fixed_form_) {
            join_surplus_lines(output_, output_start, kept - n);
            kept = std::count(output_.begin() + output_start, output_.end(), '\n');
        }
        if (pending_newlines_ > 0 && kept > 0) {
            output_.insert(output_.find('\n', output_start) + 1,
                pending_newlines_, '\n');
            pending_newlines_ = 0;
        }
        if (n <= kept) return;
        if (pending_newlines_ == 0) pending_start_ = output_.size();
        pending_newlines_ += n - kept;
    }

public:
    OutputWriter(LocationManager &lm, const std::string &input, bool fixed_form)
        : lm_(lm), input_(input),
          string_start_(reinterpret_cast<const unsigned char *>(input.c_str())),
          fixed_form_(fixed_form) {
        lm_.files.back().out_start0.push_back(0);
        lm_.files.back().in_start0.push_back(0);
    }

    void flush_pending_if_at_newline(const unsigned char *cur) {
        if (pending_newlines_ > 0 && output_.size() > pending_start_
                && output_.back() == '\n') {
            emit_pending_newlines(cur - string_start_);
        }
    }

    void append_char(char c) { output_.push_back(c); }

    void append_verbatim(const unsigned char *start, const unsigned char *end) {
        output_.append(reinterpret_cast<const char *>(start), end - start);
    }

    // Appends a multiline literal, emitting pending newlines after its first `\n`.
    void append_literal(const unsigned char *start, const unsigned char *end) {
        const unsigned char *nl = std::find(start, end, '\n');
        if (pending_newlines_ == 0 || nl == end) {
            append_verbatim(start, end);
            return;
        }
        append_verbatim(start, nl + 1);
        emit_pending_newlines(nl + 1 - string_start_);
        append_verbatim(nl + 1, end);
    }

    // Drops input up to `input_end`, keeping one `\n` per dropped line.
    void drop_input(const unsigned char *input_end_ptr) {
        size_t input_end = input_end_ptr - string_start_;
        const LocationManager::FileLocations &fl = lm_.files.back();
        size_t pos = fl.in_start0.back() + (output_.size() - fl.out_start0.back());
        for (; pos < input_end; pos++) {
            if (input_[pos] == '\n') {
                interval_end_type_0(output_.size(), pos);
                output_ += '\n';
            }
        }
        interval_end_type_0(output_.size(), input_end);
    }

    // Drops a C comment `[start, end)`, preserving line count via pending newlines.
    void drop_comment(const unsigned char *start, const unsigned char *end) {
        interval_end_type_0(output_.size(), end - string_start_);
        add_pending_newlines(start, end, output_.size());
    }

    // Emits a macro replacement or rewritten line directive.
    void emit_replacement(const unsigned char *src_start,
            const unsigned char *src_end, const std::string &replacement,
            size_t input_interval_len, bool sync_newlines = true) {
        interval_end_type_0(output_.size(), src_start - string_start_);
        size_t output_start = output_.size();
        output_.append(replacement);
        if (sync_newlines) add_pending_newlines(src_start, src_end, output_start);
        interval_end(output_.size(), src_end - string_start_,
            input_interval_len, 1);
    }

    // Emits an `#include`d file's output and registers its `FileLocations`.
    void emit_include(const unsigned char *dir_start, const unsigned char *dir_end,
            const std::string &included_text,
            LocationManager::FileLocations &&included_fl) {
        if (!included_text.empty()) {
            include_starts_.push_back(source_offset(output_.size()));
            includes_.push_back(std::move(included_fl));
        }
        interval_end_type_0(output_.size(), dir_start - string_start_);
        output_.append(included_text);
        interval_end(output_.size(), dir_end - string_start_,
            (dir_end - dir_start) > 0 ? (dir_end - dir_start - 1) : 0, 1);
    }

    std::string finish() {
        if (pending_newlines_ > 0) emit_pending_newlines(input_.size());
        auto &fl = lm_.files.back();
        fl.out_start0.push_back(source_offset(output_.size()));
        fl.in_start0.push_back(source_offset(input_.size()));
        size_t N = fl.out_start0.size() - 2;
        fl.in_size0.push_back(fl.out_start0[N + 1] - fl.out_start0[N]);
        fl.interval_type0.push_back(0);
        fl.cpp_include_starts = std::move(include_starts_);
        fl.cpp_includes = std::move(includes_);
        return std::move(output_);
    }
};

// ---------------------------------------------------------------------------
// Diagnostic relocation helpers
// ---------------------------------------------------------------------------

void locate_in_include(diag::Diagnostics &diagnostics, size_t first,
        const std::string &text, const std::string &filename,
        const std::vector<LocationManager::FileLocations::LineDirective>
            &line_directives) {
    std::vector<uint32_t> newlines;
    for (uint32_t pos = 0; pos < text.size(); pos++) {
        if (text[pos] == '\n') newlines.push_back(pos);
    }
    for (size_t i = first; i < diagnostics.diagnostics.size(); i++) {
        for (auto &label : diagnostics.diagnostics[i].labels) {
            for (auto &span : label.spans) {
                if (span.located) continue;
                LocationManager::file_pos_to_linecol(newlines, span.loc.first,
                    span.first_line, span.first_column);
                LocationManager::file_pos_to_linecol(newlines, span.loc.last,
                    span.last_line, span.last_column);
                if (span.last_line < span.first_line
                        || (span.last_line == span.first_line
                            && span.last_column < span.first_column)) {
                    span.last_line = span.first_line;
                    span.last_column = span.first_column;
                }
                span.filename = filename;
                span.line_directives = line_directives;
                span.located = true;
            }
        }
    }
}

void locate_in_invocation(diag::Diagnostics &diagnostics, size_t first,
        const Location &invocation) {
    for (size_t i = first; i < diagnostics.diagnostics.size(); i++) {
        for (auto &label : diagnostics.diagnostics[i].labels) {
            for (auto &span : label.spans) {
                if (span.located) continue;
                span.loc = invocation;
            }
        }
    }
}

} // namespace

// ---------------------------------------------------------------------------
// CPreprocessor constructor & entry points
// ---------------------------------------------------------------------------

CPreprocessor::CPreprocessor(CompilerOptions &compiler_options)
    : compiler_options{compiler_options} {
    CPPMacro md;
    md.expansion = "1";
    macro_definitions["__LFORTRAN__"] = md;
    md.expansion = "\"" + std::string(LFORTRAN_VERSION) + "\"";
    macro_definitions["__VERSION__"] = md;
    md.expansion = std::to_string(LFORTRAN_MAJOR);
    macro_definitions["__LFORTRAN_MAJOR__"] = md;
    md.expansion = std::to_string(LFORTRAN_MINOR);
    macro_definitions["__LFORTRAN_MINOR__"] = md;
    md.expansion = std::to_string(LFORTRAN_PATCHLEVEL);
    macro_definitions["__LFORTRAN_PATCHLEVEL__"] = md;
    md.expansion = "9";  // PRIF revision 0.9: https://doi.org/10.25344/S4PS37
    macro_definitions["__LFORTRAN_PRIF_REV__"] = md;
    if (compiler_options.platform == Platform::Windows) {
        md.expansion = "1";
        macro_definitions["_WIN32"] = md;
    } else if (compiler_options.platform == Platform::macOS_ARM
        || compiler_options.platform == Platform::macOS_PowerPC
        || compiler_options.platform == Platform::macOS_Intel) {
        md.expansion = "1";
        macro_definitions["__APPLE__"] = md;
        if (compiler_options.platform == Platform::macOS_ARM) {
            md.expansion = "1";
            macro_definitions["__aarch64__"] = md;
        } else if (compiler_options.platform == Platform::macOS_PowerPC) {
            md.expansion = "1";
            macro_definitions["__POWERPC__"] = md;
        } else {
            md.expansion = "1";
            macro_definitions["__x86_64__"] = md;
        }
    } else if (compiler_options.platform == Platform::FreeBSD) {
        md.expansion = "1";
        macro_definitions["__FreeBSD__"] = md;
    } else if (compiler_options.platform == Platform::OpenBSD) {
        md.expansion = "1";
        macro_definitions["__OpenBSD__"] = md;
    } else {
        md.expansion = "1";
        macro_definitions["__linux__"] = md;
    }
#ifdef __ELF__
    md.expansion = std::to_string(__ELF__);
    macro_definitions["__ELF__"] = md;
#endif
#ifdef __SIZEOF_POINTER__
    md.expansion = std::to_string(__SIZEOF_POINTER__);
    macro_definitions["__SIZEOF_POINTER__"] = md;
#endif
#ifdef __SIZEOF_SIZE_T__
    md.expansion = std::to_string(__SIZEOF_SIZE_T__);
    macro_definitions["__SIZEOF_SIZE_T__"] = md;
#endif
#ifdef __linux__
#ifdef __x86_64__
    md.expansion = std::to_string(__x86_64__);
    macro_definitions["__x86_64__"] = md;
#endif
#ifdef __i386__
    md.expansion = std::to_string(__i386__);
    macro_definitions["__i386__"] = md;
#endif
#endif
    md.expansion = "\"\"";
    macro_definitions["__FILE__"] = md;
    md.expansion = "0";
    macro_definitions["__LINE__"] = md;
    std::time_t now = std::time(nullptr);
    std::tm tm = get_local_tm(now);
    md.expansion = "\"" + format_date(tm) + "\"";
    macro_definitions["__DATE__"] = md;
    md.expansion = "\"" + format_time(tm) + "\"";
    macro_definitions["__TIME__"] = md;
    if (compiler_options.openmp) {
        md.expansion = "201511";
        macro_definitions["_OPENMP"] = md;
    }
    // After the predefined macros, which -U can undefine
    for (const CPreprocessorMacroOption &option
            : compiler_options.c_preprocessor_macro_options) {
        std::string error = option.undefine
            ? undefine_command_line_macro(macro_definitions, option.text)
            : define_command_line_macro(macro_definitions, option.text);
        if (!error.empty()) {
            define_errors.push_back(std::string("invalid ")
                + (option.undefine ? "-U" : "-D") + " option '"
                + option.text + "': " + error);
        }
    }
}

Result<std::string> CPreprocessor::run(const std::string &input,
        LocationManager &lm, cpp_symtab &macro_definitions,
        diag::Diagnostics &diagnostics,
        const std::string *logical_filename) const {
    if (!define_errors.empty()) {
        for (const std::string &error : define_errors) {
            diagnostics.add(diag::Diagnostic(error, diag::Level::Error,
                diag::Stage::CPreprocessor));
        }
        lm.init_simple(input);
        lm.files.back().preprocessor = false;
        return Error();
    }
    const std::string &filename = logical_filename
        ? *logical_filename : lm.files.back().in_filename;
    std::string spliced;
    SpliceMap splices;
    if (!splice_lines(input, spliced, splices)) {
        return run_spliced(input, lm, macro_definitions, diagnostics,
            nullptr, filename);
    }
    size_t n_newlines0 = lm.files.back().in_newlines0.size();
    size_t n_newlines = lm.files.back().in_newlines.size();
    size_t n_starts = lm.files.back().out_start0.size();
    size_t n_intervals = lm.files.back().in_size0.size();
    size_t n_diagnostics = diagnostics.diagnostics.size();
    Result<std::string> res = run_spliced(spliced, lm, macro_definitions,
        diagnostics, &splices.newlines, filename);
    for (size_t i = n_diagnostics; i < diagnostics.diagnostics.size(); i++) {
        for (auto &label : diagnostics.diagnostics[i].labels) {
            for (auto &span : label.spans) {
                unsplice_location(span.loc, splices);
            }
        }
    }
    LocationManager::FileLocations &fl = lm.files.back();
    if (!res.ok) {
        if (!fl.preprocessor) {
            fl.in_newlines.resize(n_newlines);
            lm.init_simple(input);
        }
        return res;
    }
    unsplice_file_locations(lm, input, splices, n_newlines0, n_starts, n_intervals);
    return res;
}

// ---------------------------------------------------------------------------
// Source-file preprocessing loop (two-step directive dispatcher + pull expander)
// ---------------------------------------------------------------------------

Result<std::string> CPreprocessor::run_spliced(const std::string &input,
        LocationManager &lm, cpp_symtab &macro_definitions,
        diag::Diagnostics &diagnostics,
        const std::vector<uint32_t> *newlines,
        const std::string &filename) const {
    LCOMPILERS_ASSERT(input[input.size()] == '\0');
    const unsigned char *string_start =
        reinterpret_cast<const unsigned char *>(input.c_str());
    const unsigned char *cur = string_start;
    const unsigned char *first_line_start = string_start + utf8_bom_size(input);

    lm.files.back().preprocessor = true;
    std::vector<uint32_t> input_newlines;
    if (!newlines) {
        lm.get_newlines(input, input_newlines);
        newlines = &input_newlines;
    }
    lm.files.back().in_newlines0.insert(lm.files.back().in_newlines0.end(),
        newlines->begin(), newlines->end());

    OutputWriter writer(lm, input, compiler_options.fixed_form);
    ConditionalStack conditionals;
    std::string logical_filename = filename;
    std::string current_dir = parent_path(filename);
    int64_t line_offset = 0;

    auto physical_line_at = [&](const unsigned char *pos) {
        return static_cast<uint32_t>(std::lower_bound(newlines->begin(),
            newlines->end(), source_offset(pos - string_start)) - newlines->begin() + 1);
    };
    auto logical_line_at = [&](const unsigned char *pos) {
        return static_cast<uint32_t>(physical_line_at(pos) + line_offset);
    };
    auto builtin_expansion = [&](const std::string &name, uint32_t offset) {
        return name == "__LINE__"
            ? std::to_string(logical_line_at(string_start + offset))
            : quote_line_filename(logical_filename);
    };

    auto fail = [&]() -> Result<std::string> {
        lm.init_simple(input);
        lm.files.back().preprocessor = false;
        return Error();
    };

    auto at_line_start = [&](const unsigned char *p) {
        while (p > first_line_start && is_directive_blank(p[-1])) p--;
        return p == first_line_start || (p > string_start && p[-1] == '\n');
    };

    auto directive_line_at = [&](const unsigned char *p) {
        skip_blanks(p);
        return *p == '#';
    };

    // Fortran comment line check (free form `!`, fixed form `c`/`C`/`*` in col 1
    // or `!` not in column 6). When `--openmp` is active, conditional
    // compilation lines (`!$` in free form; `!$`, `c$`, `*$` in fixed form)
    // are code rather than comments.
    bool fixed_form = compiler_options.fixed_form;
    bool openmp_free_form = compiler_options.openmp && !fixed_form;
    bool openmp_fixed_form = compiler_options.openmp && fixed_form;
    auto comment_line_at = [&](const unsigned char *p) {
        if (openmp_fixed_form && fixed_form_omp_sentinel_len(p) == 2) {
            return false;
        }
        if (fixed_form && (*p == 'c' || *p == 'C' || *p == '*')) return true;
        const unsigned char *q = p;
        while (*q == ' ' || *q == '\t') q++;
        bool column_6 = (q - p == 5)
            && std::all_of(p, q, [](unsigned char c) { return c == ' '; });
        if (*q == '!' && openmp_free_form && omp_sentinel_len(q) == 2) {
            return false;
        }
        return *q == '!' && !(fixed_form && column_6);
    };

    // Scans a Fortran character literal delimited by `quote` to its closing
    // quote (returns true) or to a directive line (returns false).
    unsigned char open_quote = 0;
    auto scan_literal = [&](const unsigned char *&p, unsigned char quote) {
        bool line_start = p > string_start && p[-1] == '\n';
        while (*p != '\0') {
            if (line_start) {
                line_start = false;
                if (directive_line_at(p)) return false;
                if (comment_line_at(p)) {
                    while (*p != '\n' && *p != '\0') p++;
                    if (*p == '\n') p++;
                    line_start = true;
                    continue;
                }
            }
            if (*p == quote) {
                p++;
                if (*p != quote) return true;
            } else if (*p == '\n') {
                line_start = true;
            }
            p++;
        }
        return false;
    };

    // Macro-expands the operands `[control_start, control_end)` of `#line` or
    // computed `#include` using C quoting and comments.
    auto expand_line_control_operands = [&](const unsigned char *control_start,
            const unsigned char *control_end) -> std::string {
        std::string text = slice(control_start, control_end);
        const unsigned char *op_start =
            reinterpret_cast<const unsigned char *>(text.c_str());
        const unsigned char *op_cur = op_start;
        uint32_t base_offset = source_offset(control_start - string_start);
        auto op_builtin = [&](const std::string &name, uint32_t rel_offset) {
            return builtin_expansion(name, base_offset + rel_offset);
        };
        try {
            std::vector<PPToken> toks = lex_pp_tokens(op_start, op_cur,
                PPTokenMode::LineControl);
            if (!toks.empty() && toks.back().kind == PPTokenKind::Eof) {
                toks.pop_back();
            }
            std::vector<PPToken> expanded = expand_pp_tokens(std::move(toks),
                macro_definitions, PPTokenMode::LineControl, op_builtin);
            return tokens_to_string(expanded);
        } catch (PreprocessorError &e) {
            // Shift error locations from operand-relative to source-relative
            for (auto &label : e.d.labels) {
                for (auto &span : label.spans) {
                    if (!span.located) {
                        span.loc.first += base_offset;
                        span.loc.last += base_offset;
                    }
                }
            }
            throw;
        }
    };

    // Buffered tokens for the pull-based macro expander: tokens pushed back
    // after a failed `(` peek (`from_include == false`) or tokens injected by
    // `#include` inside a macro argument list (`from_include == true`).
    std::deque<PPToken> pushed_back;

    // Includes `inc_filename` for `#include` starting at `dir_start`, ending at `cur`.
    auto include_file = [&](std::string inc_filename, bool quoted,
            const Location &name_loc, const unsigned char *dir_start,
            bool inside_macro_arg) -> bool {
        std::vector<std::filesystem::path> include_dirs;
        std::string main_dir = parent_path(lm.files.back().in_filename);
        if (quoted && current_dir != main_dir) {
            include_dirs.push_back(current_dir);
        }
        include_dirs.push_back(main_dir);
        include_dirs.insert(include_dirs.end(),
            compiler_options.po.include_dirs.begin(),
            compiler_options.po.include_dirs.end());

        bool file_found = false;
        std::string include_text;
        if (is_relative_path(inc_filename)) {
            for (auto &path : include_dirs) {
                std::string filepath = join_paths({path.generic_string(), inc_filename});
                file_found = read_file(filepath, include_text);
                if (file_found) {
                    inc_filename = filepath;
                    break;
                }
            }
        } else {
            file_found = read_file(inc_filename, include_text);
        }
        if (!file_found) {
            throw PreprocessorError("Include file '" + inc_filename
                + "' not found. If an include path is available, please use the `-I` option to specify it.",
                name_loc);
        }
        include_text.erase(0, utf8_bom_size(include_text));
        if (include_text.empty() || include_text.back() != '\n') {
            include_text.push_back('\n');
        }

        LocationManager lm_tmp;
        lm_tmp.files.emplace_back();
        lm_tmp.files.back().in_filename = lm.files.back().in_filename;
        size_t n_diagnostics = diagnostics.diagnostics.size();
        Result<std::string> res = run(include_text, lm_tmp, macro_definitions,
            diagnostics, &inc_filename);
        locate_in_include(diagnostics, n_diagnostics, include_text, inc_filename,
            lm_tmp.files.back().line_directives);
        if (!res.ok) return false;

        if (inside_macro_arg) {
            // Lex included text into tokens and feed them to the macro argument
            // collector instead of writing directly to `writer` mid-invocation.
            Location inc_loc{source_offset(dir_start - string_start),
                             source_offset(cur - 1 - string_start)};
            std::vector<PPToken> inc_tokens = lex_pp_string(res.result,
                PPTokenMode::Fortran, false);
            for (auto it = inc_tokens.rbegin(); it != inc_tokens.rend(); ++it) {
                it->loc = inc_loc;
                it->from_include = true;
                pushed_back.push_front(std::move(*it));
            }
            return true;
        }

        lm_tmp.files.back().in_filename = inc_filename;
        writer.emit_include(dir_start, cur, res.result,
            std::move(lm_tmp.files.back()));
        return true;
    };

    // -----------------------------------------------------------------------
    // Two-step directive dispatcher: called at `#` at the start of a line.
    // Returns false only if an `#include` failed (diagnostics already added).
    // -----------------------------------------------------------------------
    auto handle_directive = [&](const unsigned char *hash,
            bool inside_macro_arg) -> bool {
        const unsigned char *p = hash + 1;
        // Skip horizontal blanks and /* */ comments before the directive name
        const unsigned char *unterm = skip_directive_space(p);
        if (unterm != nullptr) {
            Location loc{source_offset(unterm - string_start),
                         source_offset(unterm - string_start)};
            throw PreprocessorError("Unterminated comment", loc);
        }

        // Null directive: `#` followed only by blanks, `//`, `/* */`, and `\n` or EOF
        if (*p == '\n' || *p == '\0' || (*p == '/' && p[1] == '/')) {
            if (*p == '/' && p[1] == '/') {
                while (*p != '\n' && *p != '\0') p++;
            }
            if (*p == '\n') p++;
            cur = p;
            if (conditionals.is_enabled() && !inside_macro_arg) {
                writer.drop_input(cur);
            }
            return true;
        }

        // Line marker `# <digits> ...`
        if (std::isdigit(*p)) {
            if (!conditionals.is_enabled()) {
                directive_end(string_start, p, cur);
                return true;
            }
            std::string control;
            while (*p != '\n' && *p != '\0') {
                if (!consume_line_control_token(control, string_start, p)) {
                    control += static_cast<char>(*p++);
                }
            }
            if (*p == '\n') p++;
            cur = p;
            uint32_t line;
            std::string next_filename = logical_filename;
            if (parse_line_control(control, /*marker=*/true, line, next_filename)) {
                uint32_t next_line = physical_line_at(cur);
                line_offset = static_cast<int64_t>(line) - next_line;
                logical_filename = next_filename;
                lm.files.back().line_directives.push_back(
                    {next_line, line, next_filename});
            }
            if (!inside_macro_arg) {
                std::string dir = "# " + control + "\n";
                if (dir == slice(hash, cur)) {
                    writer.append_verbatim(hash, cur);
                } else {
                    writer.emit_replacement(hash, cur, dir, cur - hash,
                        /*sync_newlines=*/false);
                }
            }
            return true;
        }

        // Read directive keyword
        const unsigned char *kw_start = p;
        const unsigned char *kw_end = identifier_end(p);
        std::string kw = slice(kw_start, kw_end);
        p = kw_end;

        // `#line ...`
        if (kw == "line" && (is_directive_blank(*p) || (p[0] == '/' && p[1] == '*'))) {
            if (!conditionals.is_enabled()) {
                directive_end(string_start, p, cur);
                return true;
            }
            const unsigned char *control_start = p;
            std::string control;
            while (*p != '\n' && *p != '\0') {
                if (!consume_line_control_token(control, string_start, p)) {
                    control += static_cast<char>(*p++);
                }
            }
            const unsigned char *control_end = p;
            if (*p == '\n') p++;
            cur = p;
            std::string expanded = expand_line_control_operands(
                control_start, control_end);
            uint32_t line;
            std::string next_filename = logical_filename;
            if (parse_line_control(expanded, /*marker=*/false, line, next_filename)) {
                uint32_t next_line = physical_line_at(cur);
                line_offset = static_cast<int64_t>(line) - next_line;
                logical_filename = next_filename;
                lm.files.back().line_directives.push_back(
                    {next_line, line, next_filename});
            }
            if (!inside_macro_arg) {
                std::string dir = "#line" + expanded + "\n";
                if (dir == slice(hash, cur)) {
                    writer.append_verbatim(hash, cur);
                } else {
                    writer.emit_replacement(hash, cur, dir, cur - hash,
                        /*sync_newlines=*/false);
                }
            }
            return true;
        }

        // `#define`
        if (kw == "define") {
            const unsigned char *rest_end = directive_end(string_start, p, cur);
            if (!conditionals.is_enabled()) return true;
            std::string macro_name;
            CPPMacro macro;
            const unsigned char *err_pos = p;
            std::string err = parse_define_body(p, rest_end, macro_name, macro, err_pos);
            if (err == "variadic") {
                // Variadic macros are not supported yet: leave to Fortran tokenizer
                cur = hash + 1;
                if (!inside_macro_arg) writer.append_char('#');
                return true;
            }
            if (!err.empty()) {
                Location loc{source_offset(err_pos - string_start),
                             source_offset(err_pos - string_start)};
                throw PreprocessorError(err, loc);
            }
            macro_definitions[macro_name] = std::move(macro);
            if (!inside_macro_arg) writer.drop_input(cur);
            return true;
        }

        // `#undef`
        if (kw == "undef") {
            directive_end(string_start, p, cur);
            if (!conditionals.is_enabled()) return true;
            skip_directive_space(p);
            const unsigned char *name_end = identifier_end(p);
            if (name_end == p) {
                // Unrecognized `#undef` without identifier: pass through as before
                cur = hash + 1;
                if (!inside_macro_arg) writer.append_char('#');
                return true;
            }
            macro_definitions.erase(slice(p, name_end));
            if (!inside_macro_arg) writer.drop_input(cur);
            return true;
        }

        // `#ifdef` / `#ifndef`
        if (kw == "ifdef" || kw == "ifndef") {
            directive_end(string_start, p, cur);
            DirectiveType dtype = (kw == "ifdef")
                ? DirectiveType::Ifdef : DirectiveType::Ifndef;
            Location loc{source_offset(hash - string_start),
                         source_offset(hash - string_start)};
            bool active = conditionals.enter(dtype, loc, [&]() {
                skip_directive_space(p);
                const unsigned char *name_end = identifier_end(p);
                if (name_end == p) macro_name_error(string_start, p, kw);
                bool defined = macro_definitions.find(slice(p, name_end))
                    != macro_definitions.end();
                return dtype == DirectiveType::Ifdef ? defined : !defined;
            });
            if (active && !inside_macro_arg) writer.drop_input(cur);
            return true;
        }

        // `#if`
        if (kw == "if") {
            Location loc{source_offset(hash - string_start),
                         source_offset(hash - string_start)};
            bool active = conditionals.enter(DirectiveType::If, loc, [&]() {
                const unsigned char *expr_cur = p;
                bool result = evaluate_expression(string_start, expr_cur,
                    macro_definitions, "#if", builtin_expansion);
                cur = expr_cur;
                return result;
            });
            if (!active) {
                directive_end(string_start, p, cur);
            } else if (!inside_macro_arg) {
                writer.drop_input(cur);
            }
            return true;
        }

        // `#elif` / `#elifdef` / `#elifndef`
        if (kw == "elif" || kw == "elifdef" || kw == "elifndef") {
            uint32_t first = source_offset(hash - string_start);
            uint32_t last = source_offset(kw_end - string_start) - 1;
            bool evaluated = false;
            bool active = conditionals.handle_elif(kw, first, last, [&]() {
                evaluated = true;
                if (kw == "elif") {
                    const unsigned char *expr_cur = p;
                    bool result = evaluate_expression(string_start, expr_cur,
                        macro_definitions, "#elif", builtin_expansion);
                    cur = expr_cur;
                    return result;
                }
                skip_directive_space(p);
                const unsigned char *name_end = identifier_end(p);
                if (name_end == p) {
                    directive_end(string_start, p, cur);
                    macro_name_error(string_start, p, kw);
                }
                directive_end(string_start, name_end, cur);
                bool defined = macro_definitions.find(slice(p, name_end))
                    != macro_definitions.end();
                return defined == (kw == "elifdef");
            });
            if (!evaluated) directive_end(string_start, p, cur);
            if (active && !inside_macro_arg) writer.drop_input(cur);
            return true;
        }

        // `#else`
        if (kw == "else") {
            directive_end(string_start, p, cur);
            uint32_t first = source_offset(hash - string_start);
            uint32_t last = source_offset(kw_end - string_start) - 1;
            if (conditionals.handle_else(first, last) && !inside_macro_arg) {
                writer.drop_input(cur);
            }
            return true;
        }

        // `#endif`
        if (kw == "endif") {
            directive_end(string_start, p, cur);
            uint32_t first = source_offset(hash - string_start);
            uint32_t last = source_offset(kw_end - string_start) - 1;
            if (conditionals.handle_endif(first, last) && !inside_macro_arg) {
                writer.drop_input(cur);
            }
            return true;
        }

        // `#warning` / `#error`
        if (kw == "warning" || kw == "error") {
            skip_blanks(p);
            std::string msg;
            directive_end(string_start, p, cur, &msg);
            if (!conditionals.is_enabled()) return true;
            Location loc;
            loc.first = source_offset(hash - string_start);
            loc.last = source_offset((cur > string_start ? cur - 1 : cur) - string_start);
            if (kw == "error") {
                throw PreprocessorError(diag::Diagnostic(
                    "#error " + msg, diag::Level::Error,
                    diag::Stage::CPreprocessor, { diag::Label("", {loc}) }));
            }
            diagnostics.add(diag::Diagnostic(
                "#warning " + msg, diag::Level::Warning,
                diag::Stage::CPreprocessor, { diag::Label("", {loc}) }));
            if (!inside_macro_arg) writer.drop_input(cur);
            return true;
        }

        // `#include` (unified direct `"file"` / `<file>` and computed macro-expanded form)
        if (kw == "include") {
            const unsigned char *operand_end = directive_end(string_start, p, cur);
            if (!conditionals.is_enabled()) return true;
            const unsigned char *operand = p;
            skip_directive_space(operand);
            operand_end = trim_trailing_blanks(operand, operand_end);

            // Direct `"file"` or `<file>` form
            if (operand < operand_end && (*operand == '"' || *operand == '<')) {
                unsigned char close_ch = (*operand == '"') ? '"' : '>';
                const unsigned char *close = operand + 1;
                while (close < operand_end && *close != close_ch) close++;
                if (close < operand_end) {
                    Location loc{source_offset(operand + 1 - string_start),
                                 source_offset((close > operand + 1 ? close - 1 : operand) - string_start)};
                    return include_file(slice(operand + 1, close),
                        *operand == '"', loc, hash, inside_macro_arg);
                }
            }

            // Computed `#include` (C11 6.10.2p4): macro-expand operands
            Location loc;
            if (operand == operand_end) {
                loc.first = source_offset(hash - string_start);
                loc.last = source_offset(kw_end - 1 - string_start);
            } else {
                loc.first = source_offset(operand - string_start);
                loc.last = source_offset(operand_end - 1 - string_start);
            }
            std::string expanded;
            if (operand < operand_end && *operand != '"') {
                expanded = expand_line_control_operands(p, operand_end);
            }
            size_t first = expanded.find_first_not_of(directive_blanks);
            size_t close = std::string::npos;
            if (first != std::string::npos
                    && (expanded[first] == '"' || expanded[first] == '<')) {
                close = expanded.find(expanded[first] == '"' ? '"' : '>', first + 1);
            }
            if (close == std::string::npos) {
                throw PreprocessorError(
                    "#include expects \"FILENAME\" or <FILENAME>", loc);
            }
            return include_file(expanded.substr(first + 1, close - first - 1),
                expanded[first] == '"', loc, hash, inside_macro_arg);
        }

        // Unknown directive (e.g. `#pragma`, `# 1`?): pass `#` through verbatim
        cur = hash + 1;
        if (conditionals.is_enabled() && !inside_macro_arg) {
            writer.append_char('#');
        }
        return true;
    };

    // -----------------------------------------------------------------------
    // Pull-based token feeder for macro expansion from source text
    // -----------------------------------------------------------------------
    uint32_t current_macro_line = 1;
    bool include_failed_in_arg = false;
    bool arg_in_bang_comment = false;

    SourceTokenPuller puller;
    puller.push_back = [&](PPToken tok) {
        pushed_back.push_front(std::move(tok));
    };
    puller.pull = [&](bool inside_args) -> PPToken {
        for (;;) {
            if (!pushed_back.empty()) {
                PPToken t = std::move(pushed_back.front());
                pushed_back.pop_front();
                return t;
            }
            if (*cur == '\0') {
                arg_in_bang_comment = false;
                PPToken eof;
                eof.kind = PPTokenKind::Eof;
                eof.loc.first = source_offset(cur - string_start);
                eof.loc.last = eof.loc.first;
                return eof;
            }
            // A `#` at the start of a line:
            // - While peeking for `(` (`!inside_args`), `#` stops the search.
            // - Inside `(...)` (`inside_args`), execute active directives
            //   (`#if`, `#ifdef`, `#warning`, etc.) and pass unknown ones (`#pragma`)
            //   through as tokens on their own line.
            if (*cur == '#' && at_line_start(cur)) {
                arg_in_bang_comment = false;
                if (!inside_args) {
                    PPToken eof;
                    eof.kind = PPTokenKind::Eof;
                    eof.loc.first = source_offset(cur - string_start);
                    eof.loc.last = eof.loc.first;
                    return eof;
                }
                const unsigned char *hash = cur;
                const unsigned char *save_cur = cur;
                if (!handle_directive(hash, /*inside_macro_arg=*/true)) {
                    include_failed_in_arg = true;
                    PPToken eof;
                    eof.kind = PPTokenKind::Eof;
                    return eof;
                }
                // Unknown directive (e.g. `#pragma`) left `cur == hash + 1`
                if (cur == save_cur + 1) {
                    if (!conditionals.is_enabled()) continue;
                    PPToken t;
                    t.kind = PPTokenKind::Hash;
                    t.text = "#";
                    t.loc.first = source_offset(hash - string_start);
                    t.loc.last = t.loc.first;
                    return t;
                }
                continue;
            }
            if (!conditionals.is_enabled()) {
                arg_in_bang_comment = false;
                // Skip leading blanks so indented directives (`  #else`,
                // `  #endif`, nested `  #if`) are recognized on the next iteration.
                if (at_line_start(cur)) {
                    skip_blanks(cur);
                    if (*cur == '#') continue;
                }
                while (*cur != '\n' && *cur != '\0') {
                    if (cur[0] == '/' && cur[1] == '*') {
                        const unsigned char *comment_start = cur;
                        cur += 2;
                        while (*cur != '\0' && !(cur[0] == '*' && cur[1] == '/')) cur++;
                        if (*cur == '\0') {
                            Location loc{source_offset(comment_start - string_start),
                                         source_offset(comment_start - string_start)};
                            throw PreprocessorError("Unterminated comment", loc);
                        }
                        cur += 2;
                        continue;
                    }
                    cur++;
                }
                if (*cur == '\n') cur++;
                continue;
            }
            // Inside macro arguments, an unterminated Fortran string literal
            // consumes to `\0` so `)` inside it does not close the arg list.
            if (inside_args && (*cur == '"' || *cur == '\'')) {
                const unsigned char *tok = cur;
                unsigned char quote = *cur++;
                while (*cur != '\0') {
                    if (*cur == quote) {
                        if (cur[1] == quote) {
                            cur += 2;
                            continue;
                        }
                        cur++;
                        break;
                    }
                    cur++;
                }
                PPToken t;
                t.kind = PPTokenKind::String;
                t.text = slice(tok, cur);
                t.loc.first = source_offset(tok - string_start);
                t.loc.last = source_offset(cur - 1 - string_start);
                return t;
            }
            // Inside a Fortran `!` comment within macro arguments, do not treat
            // `/*` as starting a C comment (matches `origin/main`).
            if (inside_args && arg_in_bang_comment && cur[0] == '/' && cur[1] == '*') {
                const unsigned char *tok = cur++;
                PPToken t;
                t.kind = PPTokenKind::Other;
                t.text = "/";
                t.loc.first = source_offset(tok - string_start);
                t.loc.last = t.loc.first;
                return t;
            }
            const unsigned char *tok_start = cur;
            PPToken t = lex_next_pp_token(string_start, cur, PPTokenMode::Fortran);
            if (t.kind == PPTokenKind::Newline) {
                arg_in_bang_comment = false;
            } else if (t.kind == PPTokenKind::Other && t.text == "!") {
                arg_in_bang_comment = true;
            } else if (t.kind == PPTokenKind::RParen) {
                current_macro_line = logical_line_at(tok_start);
            }
            return t;
        }
    };

    // -----------------------------------------------------------------------
    // Main source scanning loop (verbatim fast path for non-macro text)
    // -----------------------------------------------------------------------
    try {
        for (;;) {
            LCOMPILERS_ASSERT(pushed_back.empty());

            writer.flush_pending_if_at_newline(cur);

            if (*cur == '\0') {
                conditionals.check_unterminated();
                break;
            }

            // Continued character literal interrupted by a directive line
            if (open_quote != 0 && !(at_line_start(cur) && directive_line_at(cur))) {
                const unsigned char *tok = cur;
                if (!conditionals.is_enabled()) {
                    while (*cur != '\n' && *cur != '\0') cur++;
                    if (*cur == '\n') cur++;
                    continue;
                }
                if (scan_literal(cur, open_quote)) open_quote = 0;
                writer.append_verbatim(tok, cur);
                continue;
            }

            // Fixed-form comment line (`c`, `C`, `*` in column 1), except
            // OpenMP sentinels (`c$`, `c$omp`, `*$`, `*$omp`) with `--openmp`,
            // where the rest of the line is scanned for macro expansion.
            if (fixed_form && (cur == first_line_start
                        || (cur > string_start && cur[-1] == '\n'))
                    && (*cur == 'c' || *cur == 'C' || *cur == '*')) {
                if (openmp_fixed_form && conditionals.is_enabled()) {
                    if (size_t slen = fixed_form_omp_sentinel_len(cur)) {
                        const unsigned char *tok = cur;
                        cur += slen;
                        writer.append_verbatim(tok, cur);
                        continue;
                    }
                }
                const unsigned char *tok = cur;
                while (*cur != '\n' && *cur != '\0') cur++;
                if (*cur == '\n') cur++;
                if (conditionals.is_enabled()) writer.append_verbatim(tok, cur);
                continue;
            }

            // Directive line starting with `#`
            if (*cur == '#') {
                if (at_line_start(cur)) {
                    if (!handle_directive(cur, /*inside_macro_arg=*/false)) {
                        return fail();
                    }
                } else {
                    cur++;
                    if (conditionals.is_enabled()) writer.append_char('#');
                }
                continue;
            }

            // C multiline comment `/* ... */` (also skipped in disabled groups
            // so a directive inside a comment is not processed, and unterminated
            // comments are always reported)
            if (cur[0] == '/' && cur[1] == '*') {
                const unsigned char *tok = cur;
                cur += 2;
                while (*cur != '\0' && !(cur[0] == '*' && cur[1] == '/')) cur++;
                if (*cur == '\0') {
                    Location loc{source_offset(tok - string_start),
                                 source_offset(tok - string_start)};
                    throw PreprocessorError("Unterminated comment", loc);
                }
                cur += 2;
                if (conditionals.is_enabled()) writer.drop_comment(tok, cur);
                continue;
            }

            // Fortran `!` comment to end of line (except OpenMP `!$` / `!$omp`
            // sentinels with `--openmp`, where the rest of the line is scanned
            // for macro expansion)
            if (*cur == '!') {
                if (openmp_free_form && conditionals.is_enabled() && at_line_start(cur)) {
                    if (size_t slen = omp_sentinel_len(cur)) {
                        const unsigned char *tok = cur;
                        cur += slen;
                        writer.append_verbatim(tok, cur);
                        continue;
                    }
                } else if (openmp_fixed_form && conditionals.is_enabled()
                        && (cur == first_line_start
                            || (cur > string_start && cur[-1] == '\n'))) {
                    if (size_t slen = fixed_form_omp_sentinel_len(cur)) {
                        const unsigned char *tok = cur;
                        cur += slen;
                        writer.append_verbatim(tok, cur);
                        continue;
                    }
                }
                const unsigned char *tok = cur;
                while (*cur != '\n' && *cur != '\0') cur++;
                if (*cur == '\n') cur++;
                if (conditionals.is_enabled()) writer.append_verbatim(tok, cur);
                continue;
            }

            // Fortran character literal `'...'` or `"..."`
            if (*cur == '"' || *cur == '\'') {
                const unsigned char *tok = cur;
                unsigned char quote = *cur++;
                bool closed = scan_literal(cur, quote);
                if (!conditionals.is_enabled()) continue;
                if (!closed) open_quote = quote;
                writer.append_literal(tok, cur);
                continue;
            }

            // Identifier: fast verbatim copy unless it's a defined macro
            if (std::isalpha(*cur) || *cur == '_') {
                const unsigned char *tok = cur;
                cur = identifier_end(cur);
                if (!conditionals.is_enabled()) continue;
                std::string name = slice(tok, cur);
                auto it = macro_definitions.find(name);
                if (it == macro_definitions.end()) {
                    writer.append_verbatim(tok, cur);
                    continue;
                }
                // Function-like macro not followed by `(`: emit verbatim.
                // Skip blanks, newlines, and /* */ comments per C11 6.10.3p10.
                if (it->second.function_like) {
                    const unsigned char *next = cur;
                    for (;;) {
                        while (is_directive_blank(*next) || *next == '\n') next++;
                        if (next[0] == '/' && next[1] == '*') {
                            next += 2;
                            while (*next != '\0' && !(next[0] == '*' && next[1] == '/')) next++;
                            if (*next == '\0') break;
                            next += 2;
                            continue;
                        }
                        break;
                    }
                    if (*next != '(') {
                        writer.append_verbatim(tok, cur);
                        continue;
                    }
                }

                // Expand macro invocation using the unified Prosser expander
                size_t name_size = name.size();
                current_macro_line = logical_line_at(tok);
                PPToken start_tok;
                start_tok.kind = PPTokenKind::Name;
                start_tok.text = std::move(name);
                start_tok.loc.first = source_offset(tok - string_start);
                start_tok.loc.last = source_offset(cur - 1 - string_start);

                auto inv_builtin = [&](const std::string &bname, uint32_t) {
                    return bname == "__LINE__"
                        ? std::to_string(current_macro_line)
                        : quote_line_filename(logical_filename);
                };

                size_t n_diagnostics = diagnostics.diagnostics.size();
                include_failed_in_arg = false;
                arg_in_bang_comment = false;
                std::vector<PPToken> expanded;
                try {
                    expanded = expand_pp_tokens(
                        {std::move(start_tok)}, macro_definitions,
                        PPTokenMode::Fortran, inv_builtin,
                        /*join_free_form_args=*/!fixed_form, &puller);
                } catch (PreprocessorError &e) {
                    if (include_failed_in_arg) {
                        pushed_back.clear();
                        return fail();
                    }
                    if (e.in_replacement) {
                        if (!pushed_back.empty() && !pushed_back.front().from_include) {
                            cur = string_start + pushed_back.front().loc.first;
                        }
                        pushed_back.clear();
                        Location inv_loc{source_offset(tok - string_start),
                                         source_offset(cur - 1 - string_start)};
                        for (auto &label : e.d.labels) {
                            for (auto &span : label.spans) {
                                if (!span.located) span.loc = inv_loc;
                            }
                        }
                    }
                    throw;
                }

                // If the expander peeked past the invocation and pushed back
                // source tokens, rewind `cur` to the start of the first pushed-back
                // token so it stays in the source stream. Any leftover tokens from
                // an `#include` that closed `)` mid-file are appended after.
                std::string leftover_include;
                while (!pushed_back.empty() && pushed_back.front().from_include) {
                    leftover_include.append(pushed_back.front().text);
                    pushed_back.pop_front();
                }
                if (!pushed_back.empty()) {
                    cur = string_start + pushed_back.front().loc.first;
                    pushed_back.clear();
                }

                Location inv_loc{source_offset(tok - string_start),
                                 source_offset(cur - 1 - string_start)};
                locate_in_invocation(diagnostics, n_diagnostics, inv_loc);
                if (include_failed_in_arg) return fail();

                writer.emit_replacement(tok, cur,
                    tokens_to_string(expanded) + leftover_include, name_size);
                continue;
            }

            // Any other character
            const unsigned char *tok = cur++;
            if (conditionals.is_enabled()) writer.append_verbatim(tok, cur);
        }
    } catch (const PreprocessorError &e) {
        diagnostics.add(e.d);
        return fail();
    }

    return writer.finish();
}

} // namespace LCompilers::LFortran
