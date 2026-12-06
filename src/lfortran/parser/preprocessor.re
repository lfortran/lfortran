#include <algorithm>
#include <cctype>
#include <charconv>
#include <cstring>
#include <functional>
#include <iostream>
#include <iterator>
#include <limits>
#include <map>
#include <set>

#include <lfortran/parser/preprocessor.h>
#include <libasr/assert.h>
#include <lfortran/utils.h>
#include <libasr/string_utils.h>

namespace LCompilers::LFortran {

namespace {

void append_string_tokens(CPPStringTokens *output,
        const CPPStringTokens &input, size_t offset) {
    if (output) {
        for (const auto &token : input) {
            output->emplace(offset + token.first, token.second);
        }
    }
}

bool consume_expanded_string(std::string &text, unsigned char *string_start,
        unsigned char *&cur, const CPPStringTokens *input,
        CPPStringTokens *output) {
    if (!input) return false;
    auto token = input->find(cur - string_start);
    if (token == input->end()) return false;
    if (output) output->emplace(text.size(), token->second);
    text.append(reinterpret_cast<char *>(cur), token->second);
    cur += token->second;
    return true;
}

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

bool parse_line_filename(const char *&cur, const char *end, std::string &filename) {
    cur++;
    filename.clear();
    while (cur != end && *cur != '"') {
        char ch = *cur++;
        if (ch == '\\') {
            if (cur == end) return false;
            ch = *cur++;
            if (ch >= '0' && ch <= '7') {
                unsigned int value = ch - '0';
                for (int i = 1; i < 3 && cur != end && *cur >= '0' && *cur <= '7'; i++) {
                    value = 8 * value + (*cur++ - '0');
                }
                ch = static_cast<char>(value);
            } else if (ch == 'x' || ch == 'u' || ch == 'U') {
                const char *escape_end = end;
                if (ch != 'x') {
                    int digits = ch == 'u' ? 4 : 8;
                    if (end - cur < digits) return false;
                    escape_end = cur + digits;
                }
                uint32_t value;
                auto number = std::from_chars(cur, escape_end, value, 16);
                if (number.ec != std::errc()
                    || (ch != 'x' && number.ptr != escape_end)) return false;
                cur = number.ptr;
                if (ch == 'x') {
                    ch = static_cast<char>(value);
                } else {
                    if (value > 0x10ffff || (value >= 0xd800 && value <= 0xdfff)) return false;
                    utf8_encode_codepoint(filename, value);
                    continue;
                }
            } else {
                switch (ch) {
                    case 'a': ch = '\a'; break;
                    case 'b': ch = '\b'; break;
                    case 'f': ch = '\f'; break;
                    case 'n': ch = '\n'; break;
                    case 'r': ch = '\r'; break;
                    case 't': ch = '\t'; break;
                    case 'v': ch = '\v'; break;
                }
            }
        }
        filename += ch;
    }
    if (cur == end) return false;
    cur++;
    // Like GNU CPP, logical filenames end at the first decoded NUL.
    filename.erase(std::find(filename.begin(), filename.end(), '\0'), filename.end());
    return true;
}

std::string quote_line_filename(const std::string &filename) {
    std::string quoted = "\"";
    for (char ch : filename) {
        if (ch == '\n') {
            quoted += "\\n";
        } else {
            if (ch == '\\' || ch == '"') quoted += '\\';
            quoted += ch;
        }
    }
    return quoted + "\"";
}

} // namespace

bool parse_line_control(const std::string &text, bool marker,
        uint32_t &line, std::string &filename) {
    const char *cur = text.data(), *end = cur + text.size();
    auto skip_space = [&]() {
        while (cur != end && std::isspace(static_cast<unsigned char>(*cur))) cur++;
    };
    skip_space();
    auto number = std::from_chars(cur, end, line);
    if (number.ec != std::errc()) return false;
    cur = number.ptr;
    if (cur != end && *cur != '"' && !std::isspace(static_cast<unsigned char>(*cur))) return false;
    skip_space();
    std::string new_filename = filename;
    bool has_filename = cur != end && *cur == '"';
    if (has_filename) {
        if (!parse_line_filename(cur, end, new_filename)) return false;
        skip_space();
    }
    if (cur != end && (!marker || !has_filename)) return false;
    while (cur != end) {
        if (!std::isdigit(static_cast<unsigned char>(*cur))) return false;
        while (cur != end && std::isdigit(static_cast<unsigned char>(*cur))) cur++;
        if (cur != end && !std::isspace(static_cast<unsigned char>(*cur))) return false;
        skip_space();
    }
    filename = new_filename;
    return true;
}

// This exception is only used internally for the preprocessor, nowhere else.

class PreprocessorError
{
public:
    diag::Diagnostic d;
public:
    PreprocessorError(const std::string &msg, const Location &loc)
        : d{diag::Diagnostic(msg, diag::Level::Error, diag::Stage::CPreprocessor, {
            diag::Label("", {loc})
        })}
    { }

    PreprocessorError(const diag::Diagnostic &d) : d{d} { }
};


std::string define_command_line_macro(cpp_symtab &macro_definitions,
    const std::string &option);
std::string undefine_command_line_macro(cpp_symtab &macro_definitions,
    const std::string &option);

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
    md.expansion = "8";  // PRIF revision 0.8: https://doi.org/10.25344/S4Z88F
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
std::string CPreprocessor::token(unsigned char *tok, unsigned char* cur) const
{
    return std::string((char *)tok, cur - tok);
}

// The blanks that separate the parts of a directive (`blank`)
constexpr const char *directive_blanks = " \t\v\f\r";

bool is_directive_blank(unsigned char c) {
    return c != '\0' && std::strchr(directive_blanks, c) != nullptr;
}

// Skips the blanks (`whitespace`) at `cur`
void skip_blanks(unsigned char *&cur) {
    while (is_directive_blank(*cur)) cur++;
}

// Returns the end of the text from `start` to `end` without its trailing
// blanks, including the carriage return of a CRLF line ending: the line
// terminator is not part of the text (e.g. of a #define body)
unsigned char *trim_trailing_blanks(unsigned char *start, unsigned char *end) {
    while (end > start && is_directive_blank(end[-1])) end--;
    return end;
}

// Skips the blanks and /* */ comments (`directive_space`) at `cur`. Returns
// the start of a comment that is not terminated (`cur` is then at the end of
// the input), or nullptr.
unsigned char *skip_directive_space(unsigned char *&cur) {
    for (;;) {
        if (is_directive_blank(*cur)) {
            cur++;
        } else if (cur[0] == '/' && cur[1] == '*') {
            unsigned char *comment = cur;
            cur += 2;
            while (*cur != '\0' && !(cur[0] == '*' && cur[1] == '/')) cur++;
            if (*cur == '\0') return comment;
            cur += 2;
        } else {
            return nullptr;
        }
    }
}

// Returns the end of the identifier that starts at `name`, or `name` if
// none starts there
unsigned char *identifier_end(unsigned char *name) {
    if (!(std::isalpha(*name) || *name == '_')) return name;
    while (std::isalnum(*name) || *name == '_') name++;
    return name;
}

// Parses the parameter list of a function-like macro definition, which
// starts at `cur` just after its `(`, into `args` as cpp does: a
// comma-separated list of distinct identifiers, separated by blanks and
// comments. Returns "" with `cur` just after the closing `)`, or the error in
// the list with `cur` at the offending parameter, character or comment.
std::string parse_macro_parameters(unsigned char *&cur,
        std::vector<std::string> &args) {
    // Skips the directive space at `cur`, or moves `cur` to the start of an
    // unterminated comment there and returns false
    auto skip_space = [&cur]() {
        unsigned char *comment = skip_directive_space(cur);
        if (comment != nullptr) cur = comment;
        return comment == nullptr;
    };
    if (!skip_space()) return "Unterminated comment";
    while (*cur != ')') {
        unsigned char *arg_end = identifier_end(cur);
        if (arg_end == cur) return "syntax error in macro parameter list";
        std::string arg((char *)cur, arg_end - cur);
        if (std::find(args.begin(), args.end(), arg) != args.end()) {
            return "duplicate macro parameter '" + arg + "'";
        }
        args.push_back(arg);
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

// Defines the macro of the `-D` command line `option` as cpp does: as the
// directive `#define NAME 1` for `-DNAME`, or `#define NAME body` for
// `-DNAME=body`, where NAME may be followed by a parameter list, as in
// `-D'F(a,b)=a+b'`. Blanks and comments may precede NAME, as after `#define`.
// Returns the error in `option`, or "" if there is none.
std::string define_command_line_macro(cpp_symtab &macro_definitions,
        const std::string &option) {
    std::string text = option;
    std::size_t idx = text.find('=');
    if (idx != std::string::npos) {
        text[idx] = ' ';
    } else {
        text += " 1";
    }
    unsigned char *start = (unsigned char *)&text[0];
    skip_directive_space(start);
    unsigned char *cur = identifier_end(start);
    if (cur == start) return "macro names must be identifiers";
    std::string name((char *)start, cur - start);
    CPPMacro md;
    if (*cur == '(') {
        md.function_like = true;
        cur++;
        std::string error = parse_macro_parameters(cur, md.args);
        if (!error.empty()) return error;
    }
    skip_blanks(cur);
    md.expansion = std::string((char *)cur);
    macro_definitions[name] = md;
    return "";
}

// Undefines the macro of the `-U` command line `option` as cpp does: as the
// directive `#undef option`, so blanks and comments may surround the macro
// name, and text after it is ignored. Returns the error in `option`, or "" if
// there is none.
std::string undefine_command_line_macro(cpp_symtab &macro_definitions,
        const std::string &option) {
    std::string text = option;
    unsigned char *start = (unsigned char *)&text[0];
    skip_directive_space(start);
    unsigned char *end = identifier_end(start);
    if (end == start) {
        if (*start == '\0') return "no macro name given";
        return "macro names must be identifiers";
    }
    macro_definitions.erase(std::string((char *)start, end - start));
    return "";
}

// Reports the missing or invalid macro name at `name` (after the blanks and
// comments) of an #ifdef, #ifndef, #elifdef or #elifndef `directive`
[[noreturn]] void macro_name_error(unsigned char *string_start,
        unsigned char *name, const std::string &directive) {
    Location loc;
    loc.first = source_offset(name - string_start);
    loc.last = loc.first;
    if (*name == '\n' || *name == '\0') {
        throw PreprocessorError("no macro name given in #" + directive
            + " directive", loc);
    }
    throw PreprocessorError("macro names must be identifiers", loc);
}

void consume_string_literal(std::string &arg, unsigned char *&cur,
        unsigned char *string_start, const CPPStringTokens *string_tokens) {
    unsigned char quote = *cur;
    arg += *cur;
    cur++;
    while (*cur != '\0') {
        arg += *cur;
        if (*cur == quote) {
            if (*(cur + 1) == quote && !(string_tokens
                    && string_tokens->count(cur + 1 - string_start))) {
                // escaped quote (doubled): consume the second one too
                cur++;
                arg += *cur;
            } else {
                // closing quote
                return;
            }
        }
        cur++;
    }
}

// Line-control operands use C quoting and comment separators, including
// while expanding macros. Ordinary Fortran text keeps its own quoting rules.
bool consume_line_control_token(std::string &text,
        unsigned char *string_start, unsigned char *&cur) {
    unsigned char *start = cur;
    if (*cur == '"' || *cur == '\'') {
        unsigned char quote = *cur++;
        while (*cur != quote) {
            if (*cur == '\0' || *cur == '\n') {
                Location loc;
                loc.first = source_offset(start - string_start);
                loc.last = loc.first;
                throw PreprocessorError("unterminated string literal in line control", loc);
            }
            if (*cur == '\\' && cur[1] != '\0' && cur[1] != '\n') cur++;
            cur++;
        }
        cur++;
        text.append(reinterpret_cast<char *>(start), cur - start);
        return true;
    }
    if (*cur == '/' && cur[1] == '*') {
        cur += 2;
        while (*cur != '\0' && !(*cur == '*' && cur[1] == '/')) cur++;
        if (*cur == '\0') {
            Location loc;
            loc.first = source_offset(start - string_start);
            loc.last = loc.first;
            throw PreprocessorError("unterminated comment in line control", loc);
        }
        cur += 2;
        text += ' ';
        return true;
    }
    return false;
}

std::string match_parentheses(unsigned char *string_start, unsigned char *&cur,
        CPPTokenMode token_mode, const CPPStringTokens *input_tokens,
        CPPStringTokens *argument_tokens) {
    LCOMPILERS_ASSERT(*cur == '(')
    unsigned char *old_cur = cur;
    std::string arg;
    arg += *cur;
    cur++;
    while (*cur != ')') {
        if (*cur == '\0') {
            Location loc;
            loc.first = source_offset(old_cur - string_start);
            loc.last = loc.first;
            throw PreprocessorError("unmatched parentheses", loc);
        }
        if (consume_expanded_string(arg, string_start, cur,
                input_tokens, argument_tokens)) continue;
        if (token_mode == CPPTokenMode::LineControl
                && consume_line_control_token(arg, string_start, cur)) continue;
        if (*cur == '(') {
            CPPStringTokens nested_tokens;
            std::string nested = match_parentheses(string_start, cur, token_mode,
                input_tokens, &nested_tokens);
            append_string_tokens(argument_tokens, nested_tokens, arg.size());
            arg += nested;
            LCOMPILERS_ASSERT(*cur == ')')
        } else if (*cur == '"' || *cur == '\'') {
            consume_string_literal(arg, cur, string_start, input_tokens);
            // An unterminated literal ends at the end of the input,
            // which the check at the top of the loop reports
            if (*cur == '\0') continue;
        } else {
            arg += *cur;
        }
        cur++;
    }
    arg += *cur;
    return arg;
}

// Parse a macro call argument, e.g. in:
// ASSERT(fn(3, 5))
std::string parse_argument2(unsigned char *string_start, unsigned char *old_cur,
        unsigned char *&cur, CPPTokenMode token_mode,
        const CPPStringTokens *input_tokens, CPPStringTokens *argument_tokens) {
    std::string arg;
    while (*cur != ')' && *cur != ',') {
        if (*cur == '\0') {
            Location loc;
            loc.first = source_offset(old_cur - string_start);
            loc.last = loc.first;
            throw PreprocessorError("Argument list is not closed with ')'", loc);
        }
        if (consume_expanded_string(arg, string_start, cur,
                input_tokens, argument_tokens)) continue;
        if (token_mode == CPPTokenMode::LineControl
                && consume_line_control_token(arg, string_start, cur)) continue;
        if (*cur == '(') {
            CPPStringTokens nested_tokens;
            std::string nested = match_parentheses(string_start, cur, token_mode,
                input_tokens, &nested_tokens);
            append_string_tokens(argument_tokens, nested_tokens, arg.size());
            arg += nested;
            LCOMPILERS_ASSERT(*cur == ')')
        } else if (*cur == '"' || *cur == '\'') {
            consume_string_literal(arg, cur, string_start, input_tokens);
            // An unterminated literal ends at the end of the input,
            // which the check at the top of the loop reports
            if (*cur == '\0') continue;
        } else {
            arg += *cur;
        }
        cur++;
    }
    return arg;
}

std::vector<std::string> parse_arguments(unsigned char *string_start,
        unsigned char *&cur, CPPTokenMode token_mode=CPPTokenMode::Fortran,
        const CPPStringTokens *input_tokens=nullptr,
        std::vector<CPPStringTokens> *argument_tokens=nullptr) {
    std::vector<std::string> args;
    LCOMPILERS_ASSERT(*cur == '(');
    unsigned char *old_cur = cur;
    cur++;
    // Every comma separates two arguments, each of which may be empty, so
    // `M()` has one (empty) argument and `M(a,)` has two.
    for (;;) {
        CPPStringTokens tokens;
        args.push_back(parse_argument2(string_start, old_cur, cur, token_mode,
            input_tokens, &tokens));
        if (argument_tokens) argument_tokens->push_back(std::move(tokens));
        if (*cur != ',') break;
        cur++;
    }
    return args;
}

// Skips the text of a macro call argument list from `cur`, inside `depth`
// unmatched `(`, as `parse_arguments` reads it. Returns true with `cur` at
// the `)` that closes the list, or false with `cur` at the end of the input
// and `depth` set to the number of `(` still unmatched there.
bool skip_argument_list(unsigned char *string_start, unsigned char *&cur,
        size_t &depth, CPPTokenMode token_mode,
        const CPPStringTokens *input_tokens, const Location &loc) {
    std::string text;
    for (;;) {
        text.clear();
        if (*cur == '\0') return false;
        if (consume_expanded_string(text, string_start, cur,
                input_tokens, nullptr)) continue;
        if (token_mode == CPPTokenMode::LineControl
                && consume_line_control_token(text, string_start, cur)) continue;
        if (*cur == '"' || *cur == '\'') {
            consume_string_literal(text, cur, string_start, input_tokens);
            if (*cur == '\0') {
                throw PreprocessorError("Argument list is not closed with ')'", loc);
            }
        } else if (*cur == '(') {
            depth++;
        } else if (*cur == ')') {
            if (--depth == 0) return true;
        }
        cur++;
    }
}

// Replaces each newline in the free-form macro call argument `arg` by a
// blank, as a newline in an argument list is white space (C11 6.10.3p10):
// copied into the replacement, it would split the Fortran statement. A
// newline that ends a line with a trailing `&` continuation or a `!`
// comment, or that is in a character literal, belongs to the Fortran source
// and is kept. So is a newline that ends or precedes a directive line, so
// that the directive stays on its own line.
void join_argument_lines(std::string &arg) {
    char quote = 0;
    // The argument starts after `(` or `,`, not at the start of a line
    bool line_start = false, directive = false;
    bool comment = false, fortran_line_end = false;
    for (size_t i = 0; i < arg.size(); i++) {
        char c = arg[i];
        if (c == '\n') {
            size_t next = i + 1;
            while (next < arg.size() && (arg[next] == ' ' || arg[next] == '\t')) {
                next++;
            }
            bool before_directive = next < arg.size() && arg[next] == '#';
            if (quote == 0 && !fortran_line_end && !directive && !before_directive) {
                if (i > 0 && arg[i - 1] == '\r') arg[i - 1] = ' ';
                arg[i] = ' ';
            }
            line_start = true;
            directive = false;
            comment = false;
            fortran_line_end = false;
        } else if (comment || directive || c == ' ' || c == '\t' || c == '\r') {
            continue;
        } else if (quote != 0) {
            // A doubled quote closes and reopens the literal
            if (c == quote) quote = 0;
        } else {
            directive = line_start && c == '#';
            // Only a `&` that is the last token of the line continues it
            fortran_line_end = c == '&' || c == '!';
            comment = c == '!';
            if (c == '"' || c == '\'') quote = c;
        }
        if (c != '\n') line_start = false;
    }
}

// Joins each of the last `n_join` lines of the free-form Fortran text that a
// macro replacement wrote to `output` from `start` with the line after it, as
// the prescanner joins a continuation line, or removes it if it is a blank or
// comment line. A replacement that uses an argument continued over lines more
// than once keeps more newlines than its invocation spans; the last lines of
// the replacement are joined, whichever argument they come from, so the lines
// that come first, including those of the first copy of an argument, keep
// their continuations. The prescanner drops the `&`, the rest of the line, the
// newline and the leading blanks of the next line, and a leading `&` there,
// and so does the join. A line that cannot be joined is kept:
// one that does not end with a `&` continuation, that a blank, comment or
// directive line follows, or that ends in a character literal continued
// without a leading `&`. A directive line (its first nonblank character is
// `#`, outside a character literal) is kept on its own line, as
// `join_argument_lines()` keeps it. A comment line starting with the `!$`
// sentinel is kept, because with OpenMP a conditional compilation line (`!$`
// and a blank) is code. Fixed form is not joined: that would need the
// prescanner's line rules (comment lines, the tab form, column 72).
void join_surplus_lines(std::string &output, size_t start, size_t n_join) {
    struct Line {
        // The line is [begin, end), followed by a newline
        size_t begin, end;
        // Its last nonblank character, which is not in a comment, and the
        // start of a comment
        size_t last, comment;
        // The character literal open at its start and at its end
        char begin_quote, quote;
        // Whether it is a directive line
        bool directive;
    };
    const size_t none = std::string::npos;
    std::vector<Line> lines;
    size_t begin = start;
    while (begin > 0 && output[begin - 1] != '\n') begin--;
    Line line = {begin, 0, none, none, 0, 0, false};
    char quote = 0;
    bool leading = false;
    // No nonblank character precedes on the line
    bool first = output.find_first_not_of(" \t", begin) >= start;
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
        if (line.comment != none || line.directive || c == ' ' || c == '\t'
                || c == '\r') {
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
                // A doubled quote closes and reopens the literal
                if (c == quote) quote = 0;
            } else if (c == '"' || c == '\'') {
                quote = c;
            }
        }
    }
    LCOMPILERS_ASSERT(n_join <= lines.size())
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
            size_t q = std::min(output.find_first_not_of(" \t\r", next),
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

// Reports a call of the function-like macro `macro_name` with `n_args`
// arguments if it has a different number `n_params` of parameters.
void check_macro_argument_count(const std::string &macro_name,
        size_t n_params, size_t n_args, const Location &loc) {
    if (n_args != n_params) {
        auto arguments = [](size_t n) {
            return std::to_string(n) + (n == 1 ? " argument" : " arguments");
        };
        throw PreprocessorError("macro '" + macro_name + "' requires "
            + arguments(n_params) + ", but " + std::to_string(n_args)
            + " given", loc);
    }
}

// Match the arguments of a function-like macro call to the macro parameters.
// The single empty argument of `M()` means no arguments if `M` has no
// parameters.
void check_macro_arguments(const std::string &macro_name,
        const std::vector<std::string> &params, std::vector<std::string> &args,
        std::vector<CPPStringTokens> *argument_tokens, const Location &loc) {
    if (params.empty() && args.size() == 1
            && args[0].find_first_not_of(" \t\r\n") == std::string::npos) {
        args.clear();
        if (argument_tokens) argument_tokens->clear();
    }
    check_macro_argument_count(macro_name, params.size(), args.size(), loc);
}

void interval_end(LocationManager &lm, size_t output_len,
                size_t input_len, size_t input_interval_len,
                uint32_t interval_type) {
    lm.files.back().out_start0.push_back(source_offset(output_len));
    lm.files.back().in_start0.push_back(source_offset(input_len));
    lm.files.back().in_size0.push_back(source_offset(input_interval_len));
    lm.files.back().interval_type0.push_back(interval_type);
}

void interval_end_type_0(LocationManager &lm, size_t output_len,
                size_t input_len) {
    size_t input_interval_len = output_len - lm.files.back().out_start0.back();
    interval_end(lm, output_len, input_len, input_interval_len, 0);
}

// Ends the 1:1 interval where the output drops the input up to `input_end`:
// a directive and the lines of a skipped group before it. Like cpp, the
// output keeps each dropped newline, mapped to it, so that the output lines
// stay the lines of the input.
void drop_input(LocationManager &lm, std::string &output,
        const std::string &input, size_t input_end) {
    const LocationManager::FileLocations &fl = lm.files.back();
    size_t pos = fl.in_start0.back() + (output.size() - fl.out_start0.back());
    for (; pos < input_end; pos++) {
        if (input[pos] == '\n') {
            interval_end_type_0(lm, output.size(), pos);
            output += '\n';
        }
    }
    interval_end_type_0(lm, output.size(), input_end);
}

enum class DirectiveType {
    If,
    Ifdef,
    Ifndef
};

inline std::string to_string(DirectiveType type) {
    switch (type) {
        case DirectiveType::If:
            return "if";
        case DirectiveType::Ifdef:
            return "ifdef";
        case DirectiveType::Ifndef:
            return "ifndef";
        default:
            return "unknown";
    }
}

struct ConditionalDirective {
    // The conditional directive is active, meaning one of its branches might
    // get executed
    // Inactive conditional directive is in a dead branch of another conditional directive
    bool active=true;
    // The current branch of conditional directive is active
    bool branch_enabled=true;
    // ConditionalDirective's enabled branch has been executed, now we just need to process
    // and skip all `elif` and `else`.
    bool enabled_branch_executed=false;
    // The conditional directive's #else has been seen, so it can only be
    // followed by #endif
    bool else_seen=false;
    DirectiveType type;
    Location loc;
};

// A directive `#<directive_name>` from `first` to `last` that follows the
// #else of the conditional directive `directive`: #else must be the last
// group of a conditional (C11 6.10.1), whether or not it is skipped
[[noreturn]] void after_else_error(const ConditionalDirective &directive,
        const std::string &directive_name, uint32_t first, uint32_t last) {
    Location loc;
    loc.first = first;
    loc.last = last;
    throw PreprocessorError(diag::Diagnostic(
        "#" + directive_name + " after #else", diag::Level::Error,
        diag::Stage::CPreprocessor, {
            diag::Label("", {loc}),
            diag::Label("the conditional began here", {directive.loc}, false)
        }));
}

namespace {

// The replacement of the builtin macro `__LINE__` or `__FILE__` (the name)
// at an offset in the text of an #if or #elif expression
using CPPBuiltinExpansion = std::function<std::string(const std::string &,
    uint32_t)>;

bool evaluate_expression(unsigned char *string_start, unsigned char *&cur,
    const cpp_symtab &macro_definitions, const std::string &directive,
    const CPPBuiltinExpansion &builtin_expansion);

unsigned char *directive_end(unsigned char *string_start, unsigned char *rest,
    unsigned char *&cur, std::string *text=nullptr);

}

namespace {

// Piecewise linear map from offsets in the spliced text to offsets in the
// original text: offset `p >= spliced[k]` (the last such `k`) maps to
// `orig[k] + (p - spliced[k])`.
struct SpliceMap {
    std::vector<uint32_t> spliced{0};
    std::vector<uint32_t> orig{0};
    // Positions in the spliced text that end the original (physical) lines,
    // used to compute the original line numbers (e.g. for `__LINE__`). A
    // spliced newline is represented by the character preceding the splice.
    std::vector<uint32_t> newlines;

    void add(size_t spliced_pos, size_t orig_pos) {
        if (spliced.back() == spliced_pos) {
            orig.back() = source_offset(orig_pos);
        } else {
            spliced.push_back(source_offset(spliced_pos));
            orig.push_back(source_offset(orig_pos));
        }
    }

    // Index of the linear piece containing `pos`
    size_t piece(uint32_t pos) const {
        return std::upper_bound(spliced.begin(), spliced.end(), pos)
            - spliced.begin() - 1;
    }

    uint32_t map(uint32_t pos) const {
        size_t k = piece(pos);
        return orig[k] + (pos - spliced[k]);
    }
};

// Splice lines like the (traditional) C preprocessor does before anything
// else: every backslash followed by optional horizontal whitespace and a
// newline is removed, everywhere in the source. The removed newlines are
// emitted after the end of the logical line, so that the following lines keep
// their line numbers. Returns false if there is nothing to splice.
bool splice_lines(const std::string &input, std::string &out,
        SpliceMap &splices) {
    size_t n = input.size();
    size_t pending = 0;
    bool spliced = false;
    size_t i = 0;
    out.reserve(n);
    while (i < n) {
        char c = input[i];
        if (c == '\\') {
            size_t j = i + 1;
            while (j < n && (input[j] == ' ' || input[j] == '\t'
                    || input[j] == '\v' || input[j] == '\f'
                    || input[j] == '\r')) j++;
            if (j < n && input[j] == '\n') {
                spliced = true;
                splices.newlines.push_back(
                    source_offset(out.empty() ? 0 : out.size() - 1));
                pending++;
                i = j + 1;
                splices.add(out.size(), i);
                continue;
            }
        }
        if (c == '\n') splices.newlines.push_back(source_offset(out.size()));
        out.push_back(c);
        i++;
        if (c == '\n' && pending > 0) {
            splices.add(out.size(), i);
            out.append(pending, '\n');
            splices.add(out.size(), i);
            pending = 0;
        }
    }
    if (pending > 0) {
        splices.add(out.size(), i);
        out.append(pending, '\n');
        splices.add(out.size(), i);
    }
    return spliced;
}

// Map the location `loc` in the spliced text to the original text
void unsplice_location(Location &loc, const SpliceMap &splices) {
    uint32_t first = loc.first, last = loc.last;
    loc.first = splices.map(first);
    loc.last = last < first ? loc.first : splices.map(last);
}

// Locate the diagnostics from index `first` on, raised while preprocessing
// the text `text` of the file `filename` read by `#include`, in that file,
// whose line directives are `line_directives`. The location manager only
// knows the file that includes it, so the positions in `text` cannot be left
// for it to resolve.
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
                // Already located in a file included by this one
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

// Locate the diagnostics from index `first` on, raised while preprocessing
// an argument or the expansion of the macro invocation at `invocation`, at
// that invocation: their positions are relative to the preprocessed text,
// not to the input that contains the invocation.
void locate_in_invocation(diag::Diagnostics &diagnostics, size_t first,
        const Location &invocation) {
    for (size_t i = first; i < diagnostics.diagnostics.size(); i++) {
        for (auto &label : diagnostics.diagnostics[i].labels) {
            for (auto &span : label.spans) {
                // Already located in a file included by the text
                if (span.located) continue;
                span.loc = invocation;
            }
        }
    }
}

// The location manager for the nested run that expands a macro (or the
// operands of `#line`) at the line `current_line` of the file that `lm`
// describes. A nested run only reads the file name and the current line of
// it, and its locations are discarded, so `lm` is not copied: its intervals
// and newlines grow with the input, which would make preprocessing quadratic.
LocationManager nested_location_manager(const LocationManager &lm,
        uint32_t current_line) {
    LocationManager lm_tmp;
    lm_tmp.files.emplace_back();
    lm_tmp.files.back().in_filename = lm.files.back().in_filename;
    lm_tmp.files.back().current_line = current_line;
    return lm_tmp;
}

}

Result<std::string> CPreprocessor::run(const std::string &input, LocationManager &lm,
        cpp_symtab &macro_definitions, diag::Diagnostics &diagnostics,
        bool macro_expansion, const std::string *logical_filename,
        CPPTokenMode token_mode) const {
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
    if (macro_expansion || !splice_lines(input, spliced, splices)) {
        return run_spliced(input, lm, macro_definitions, diagnostics,
            macro_expansion, nullptr, filename, token_mode);
    }
    size_t n_newlines0 = lm.files.back().in_newlines0.size();
    size_t n_newlines = lm.files.back().in_newlines.size();
    size_t n_starts = lm.files.back().out_start0.size();
    size_t n_intervals = lm.files.back().in_size0.size();
    size_t n_diagnostics = diagnostics.diagnostics.size();
    Result<std::string> res = run_spliced(spliced, lm, macro_definitions,
        diagnostics, macro_expansion, &splices.newlines, filename, token_mode);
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
            // The location manager was reset to the (spliced) input
            fl.in_newlines.resize(n_newlines);
            lm.init_simple(input);
        }
        return res;
    }
    // Line numbers refer to the original text
    fl.in_newlines0.resize(n_newlines0);
    lm.get_newlines(input, fl.in_newlines0);
    // Map the intervals created for the spliced text to the original text,
    // splitting the 1:1 intervals where a line was spliced
    std::vector<uint32_t> out_start0(fl.out_start0.begin(),
        fl.out_start0.begin() + n_starts);
    std::vector<uint32_t> in_start0(fl.in_start0.begin(),
        fl.in_start0.begin() + n_starts);
    std::vector<uint32_t> in_size0(fl.in_size0.begin(),
        fl.in_size0.begin() + n_intervals);
    std::vector<uint32_t> interval_type0(fl.interval_type0.begin(),
        fl.interval_type0.begin() + n_intervals);
    size_t n_new = fl.in_size0.size() - n_intervals;
    for (size_t k = 0; k < n_new; k++) {
        uint32_t out = fl.out_start0[n_starts + k];
        uint32_t in = fl.in_start0[n_starts + k];
        uint32_t size = fl.in_size0[n_intervals + k];
        uint32_t type = fl.interval_type0[n_intervals + k];
        if (type == 0) {
            uint32_t in_end = in + (fl.out_start0[n_starts + k + 1] - out);
            for (;;) {
                size_t next = splices.piece(in) + 1;
                uint32_t piece_end = in_end;
                if (next < splices.spliced.size()
                        && splices.spliced[next] < in_end) {
                    piece_end = splices.spliced[next];
                }
                out_start0.push_back(out);
                in_start0.push_back(splices.map(in));
                in_size0.push_back(piece_end - in);
                interval_type0.push_back(0);
                if (piece_end == in_end) break;
                out += piece_end - in;
                in = piece_end;
            }
        } else {
            uint32_t orig_in = splices.map(in);
            out_start0.push_back(out);
            in_start0.push_back(orig_in);
            in_size0.push_back(size == 0 ? 0
                : splices.map(in + size - 1) + 1 - orig_in);
            interval_type0.push_back(type);
        }
    }
    out_start0.push_back(fl.out_start0.back());
    in_start0.push_back(source_offset(input.size()));
    fl.out_start0 = out_start0;
    fl.in_start0 = in_start0;
    fl.in_size0 = in_size0;
    fl.interval_type0 = interval_type0;
    return res;
}

Result<std::string> CPreprocessor::run_spliced(const std::string &input,
        LocationManager &lm, cpp_symtab &macro_definitions,
        diag::Diagnostics &diagnostics, bool macro_expansion,
        const std::vector<uint32_t> *newlines,
        const std::string &filename, CPPTokenMode token_mode,
        CPPStringTokens *string_tokens,
        const std::set<std::string> *hideset, size_t *open_name) const {
    LCOMPILERS_ASSERT(input[input.size()] == '\0');
    size_t trailing_open_name = std::string::npos;
    bool fixed_form_comments = compiler_options.fixed_form && !macro_expansion;
    unsigned char *string_start=(unsigned char*)(&input[0]);
    unsigned char *cur = string_start;
    std::string output;
    CPPStringTokens input_string_tokens;
    if (string_tokens) input_string_tokens.swap(*string_tokens);
    lm.files.back().preprocessor = true;
    bool source_fragment = macro_expansion && newlines != nullptr;
    std::vector<uint32_t> input_newlines;
    if (!newlines) {
        lm.get_newlines(input, input_newlines);
        newlines = &input_newlines;
    }
    lm.files.back().in_newlines0.insert(lm.files.back().in_newlines0.end(),
        newlines->begin(), newlines->end());
    lm.files.back().out_start0.push_back(0);
    lm.files.back().in_start0.push_back(0);
    std::vector<ConditionalDirective> ConditionalDirective_stack;
    bool branch_enabled = true;
    // Logical locations affect builtins, not physical diagnostic mappings or
    // the directory used to look up include files.
    std::string logical_filename = filename;
    // Like cpp, a quoted #include is searched first in the directory of the
    // file that contains the directive.
    std::string current_dir = parent_path(filename);
    int64_t line_offset = source_fragment
        ? static_cast<int64_t>(lm.files.back().current_line) - 1 : 0;
    auto physical_line_at = [&](unsigned char *pos) {
        // Consecutive splices can put several newline markers at one offset.
        return static_cast<uint32_t>(std::lower_bound(newlines->begin(),
            newlines->end(), source_offset(pos - string_start)) - newlines->begin() + 1);
    };
    auto logical_line_at = [&](unsigned char *pos) {
        return macro_expansion && !source_fragment ? lm.files.back().current_line
            : static_cast<uint32_t>(physical_line_at(pos) + line_offset);
    };
    auto builtin_expansion = [&](const std::string &name, uint32_t offset) {
        return name == "__LINE__"
            ? std::to_string(logical_line_at(string_start + offset))
            : quote_line_filename(logical_filename);
    };
    // The files read by `#include`, see `FileLocations::cpp_includes`
    std::vector<uint32_t> include_starts;
    std::vector<LocationManager::FileLocations> includes;
    // Leaves `lm` mapping `input` 1:1, as after an error raised in this run
    auto fail = [&]() -> Result<std::string> {
        lm.init_simple(input);
        lm.files.back().preprocessor = false;
        return Error();
    };
    // Outputs the input from `p` to the end unreplaced, as part of an
    // argument list left open by the input: the names hidden here stay
    // opaque when the arguments are replaced (C11 6.10.3.4p2)
    auto append_unreplaced = [&](unsigned char *p) {
        while (*p != '\0') {
            if (consume_expanded_string(output, string_start, p,
                    &input_string_tokens, string_tokens)) continue;
            if (*p == '"' || *p == '\'') {
                consume_string_literal(output, p, string_start,
                    &input_string_tokens);
                if (*p != '\0') p++;
            } else if (std::isalnum(*p) || *p == '_') {
                unsigned char *start = p;
                while (std::isalnum(*p) || *p == '_') p++;
                std::string t = token(start, p);
                if (hideset && hideset->count(t) > 0 && string_tokens
                        && !std::isdigit(*start)) {
                    string_tokens->emplace(output.size(), t.size());
                }
                output.append(t);
            } else {
                output += *p++;
            }
        }
        return p;
    };
    // A UTF-8 byte order mark (EF BB BF) at the start of a file is skipped
    // by the tokenizers, so the first line starts after it
    unsigned char *first_line_start = string_start;
    if (!macro_expansion) first_line_start += utf8_bom_size(input);
    // A preprocessing directive starts a line: only blanks may come before
    // its `#`
    auto at_line_start = [&](unsigned char *p) {
        while (p > first_line_start && (p[-1] == ' ' || p[-1] == '\t'
                || p[-1] == '\v' || p[-1] == '\f')) p--;
        return p == first_line_start || p[-1] == '\n';
    };
    // As in cpp, which processes each line that starts with `#` as a
    // directive, a character literal continued across lines is interrupted
    // by a directive line. `open_quote` is the quote of the literal that
    // continues after it (0 if none).
    unsigned char open_quote = 0;
    auto directive_line_at = [&](unsigned char *p) {
        while (*p == ' ' || *p == '\t' || *p == '\v' || *p == '\f') p++;
        return *p == '#';
    };
    // A comment line may come between the continuation lines of a character
    // literal: in free form, `!` after blanks; in fixed form, `c`, `C` or `*`
    // in column 1, or `!` in a column other than 6 (a continuation mark)
    auto comment_line_at = [&](unsigned char *p) {
        if (fixed_form_comments && (*p == 'c' || *p == 'C' || *p == '*')) {
            return true;
        }
        unsigned char *q = p;
        while (*q == ' ' || *q == '\t') q++;
        bool column_6 = q - p == 5
            && std::all_of(p, q, [](unsigned char c) { return c == ' '; });
        return *q == '!' && !(fixed_form_comments && column_6);
    };
    // Scans the character literal delimited by `quote` from `p` to after its
    // closing quote (returns true), or to the start of a directive line
    // (returns false). Comment lines are skipped, so that a quote in them
    // does not close the literal.
    auto scan_literal = [&](unsigned char *&p, unsigned char quote) {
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
    // Like the spliced newlines (`splice_lines()`), the newlines that a
    // comment or a macro invocation spanning lines drops are emitted after
    // the end of the output line, which they do not split, so that the
    // following lines keep their line numbers. The input [start, cur) was
    // replaced by the output from `output_start`; the newlines that the
    // replacement kept (such as after a `&` continuation in an argument) are
    // not dropped, and the newlines still pending follow the first of them.
    // The surplus newlines that the replacement keeps in addition when it
    // uses a continued argument more than once, the last ones of the
    // replacement, are joined in free form (`join_surplus_lines()`); in fixed
    // form they stay as extra lines.
    size_t pending_newlines = 0;
    size_t pending_start = 0;
    auto add_pending_newlines = [&](unsigned char *start, size_t output_start) {
        if (macro_expansion) return;
        size_t n = std::count(start, cur, '\n');
        size_t kept = std::count(output.begin() + output_start, output.end(), '\n');
        if (kept > n && !compiler_options.fixed_form) {
            join_surplus_lines(output, output_start, kept - n);
            kept = std::count(output.begin() + output_start, output.end(), '\n');
        }
        if (pending_newlines > 0 && kept > 0) {
            output.insert(output.find('\n', output_start) + 1,
                pending_newlines, '\n');
            pending_newlines = 0;
        }
        if (n <= kept) return;
        if (pending_newlines == 0) pending_start = output.size();
        pending_newlines += n - kept;
    };
    auto emit_pending_newlines = [&](size_t input_pos) {
        interval_end_type_0(lm, output.size(), input_pos);
        output.append(pending_newlines, '\n');
        interval_end_type_0(lm, output.size(), input_pos);
        pending_newlines = 0;
    };
    // A character literal continued over lines: the pending newlines follow
    // its first newline
    auto append_literal = [&](unsigned char *start) {
        unsigned char *newline = std::find(start, cur, '\n');
        if (pending_newlines == 0 || newline == cur) {
            output.append(token(start, cur));
            return;
        }
        output.append(token(start, newline + 1));
        emit_pending_newlines(newline + 1 - string_start);
        output.append(token(newline + 1, cur));
    };
    // A directive must end with a newline outside of comments. Rescanned
    // macro expansion text has none, so a directive there whose only
    // newline is in a comment is not taken as one (as in cpp, the result of
    // a macro expansion is never a directive): its `#` at `hash` stays text.
    // `rest` is where the directive's rest starts, see `directive_end()`.
    auto not_directive = [&](unsigned char *hash, unsigned char *rest) {
        unsigned char *end = rest;
        if (*directive_end(string_start, rest, end) == '\n') return false;
        cur = hash + 1;
        if (branch_enabled) output += '#';
        return true;
    };
    // Macro-expands the operands [control_start, control_end) of a #line
    // directive or of a computed #include, which use C quoting and comments
    auto expand_operands = [&](unsigned char *control_start,
            unsigned char *control_end) {
        // Keep original operand offsets until expansion; removing
        // comments here would lose builtin locations after them.
        std::vector<uint32_t> control_newlines;
        uint32_t start = source_offset(control_start - string_start);
        uint32_t end = source_offset(control_end - string_start);
        for (auto it = std::lower_bound(newlines->begin(), newlines->end(), start);
                it != newlines->end() && *it < end; ++it) {
            control_newlines.push_back(*it - start);
        }
        LocationManager lm_tmp = nested_location_manager(lm,
            logical_line_at(control_start));
        size_t n_diagnostics = diagnostics.diagnostics.size();
        Result<std::string> res = run_spliced(token(control_start, control_end),
            lm_tmp, macro_definitions, diagnostics, true,
            &control_newlines, logical_filename,
            CPPTokenMode::LineControl);
        // The nested run locates its diagnostics in the operands
        shift_diagnostics(diagnostics, n_diagnostics, start);
        return res;
    };
    // Includes the file `filename` named at `name_loc` by the #include
    // directive that starts at `directive` and ends at `cur`. A `quoted`
    // name ("file") is searched first in the directory of the file that
    // contains the directive. Returns false if preprocessing the file fails.
    auto include_file = [&](std::string filename, bool quoted,
            const Location &name_loc, unsigned char *directive) {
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
        std::string include = "";
        if (is_relative_path(filename)) {
            for (auto &path:include_dirs) {
                std::string filepath = join_paths({path.generic_string(), filename});
                file_found = read_file(filepath, include);
                if (file_found) {
                    filename = filepath;
                    break;
                }
            }
        } else {
            file_found = read_file(filename, include);
        }

        if (!file_found) {
            throw PreprocessorError("Include file '" + filename + "' not found. If an include path is available, please use the `-I` option to specify it.", name_loc);
        }
        // A byte order mark that starts the included file is not
        // part of its text, which goes into the middle of the output
        include.erase(0, utf8_bom_size(include));

        // The included file gets locations of its own. While it is
        // preprocessed it keeps the name of the file being compiled,
        // in whose directory the files it includes are searched too.
        LocationManager lm_tmp;
        lm_tmp.files.emplace_back();
        lm_tmp.files.back().in_filename = lm.files.back().in_filename;
        if (include.size() == 0 || include[include.size()-1] != '\n') {
            include.append("\n");
        }
        size_t n_diagnostics = diagnostics.diagnostics.size();
        Result<std::string> res = run(include, lm_tmp, macro_definitions,
            diagnostics, false, &filename);
        locate_in_include(diagnostics, n_diagnostics, include, filename,
            lm_tmp.files.back().line_directives);
        if (res.ok) {
            include = res.result;
        } else {
            return false;
        }
        if (!include.empty()) {
            lm_tmp.files.back().in_filename = filename;
            include_starts.push_back(source_offset(output.size()));
            includes.push_back(std::move(lm_tmp.files.back()));
        }

        // Prepare the start of the interval
        interval_end_type_0(lm, output.size(), directive-string_start);

        // Include
        output.append(include);

        // Prepare the end of the interval
        interval_end(lm, output.size(), cur-string_start,
            token(directive, cur).size()-1, 1);
        return true;
    };
    try {
    for (;;) {
        if (pending_newlines > 0 && output.size() > pending_start
                && output.back() == '\n') {
            emit_pending_newlines(cur - string_start);
        }
        unsigned char *tok = cur;
        unsigned char *mar;
        unsigned char *t1, *t2, *t3, *t4, *t5;
        std::string literal;
        if (consume_expanded_string(literal, string_start, cur,
                &input_string_tokens, nullptr)) {
            if (!branch_enabled) continue;
            if (string_tokens) string_tokens->emplace(output.size(), literal.size());
            output.append(literal);
            continue;
        }
        if (token_mode == CPPTokenMode::LineControl) {
            std::string text;
            if (consume_line_control_token(text, string_start, cur)) {
                interval_end_type_0(lm, output.size(), tok - string_start);
                output.append(text);
                interval_end(lm, output.size(), cur - string_start, cur - tok, 1);
                continue;
            }
        }
        if (!input_string_tokens.empty() && (*cur == '"' || *cur == '\'')) {
            // A generated C token next to a Fortran literal is not a doubled
            // Fortran quote; retain the boundary during argument rescanning.
            consume_string_literal(literal, cur, string_start, &input_string_tokens);
            if (*cur != '\0') cur++;
            if (!branch_enabled) continue;
            output.append(literal);
            continue;
        }
        if (open_quote != 0 && *cur != '\0'
                && !(at_line_start(cur) && directive_line_at(cur))) {
            if (!branch_enabled) {
                // A skipped line does not change the open literal
                while (*cur != '\n' && *cur != '\0') cur++;
                if (*cur == '\n') cur++;
                continue;
            }
            if (scan_literal(cur, open_quote)) open_quote = 0;
            output.append(token(tok, cur));
            continue;
        }
        if (fixed_form_comments && (cur == string_start || cur[-1] == '\n')
                && (*cur == 'c' || *cur == 'C' || *cur == '*')) {
            // Fixed-form comment line: copy it verbatim, so that quotes in
            // it do not start a string literal
            while (*cur != '\n' && *cur != '\0') cur++;
            if (*cur == '\n') cur++;
            if (!branch_enabled) continue;
            output.append(token(tok, cur));
            continue;
        }
        if (*cur == '#' && !at_line_start(cur)) {
            // A `#` after other text on its line is ordinary text
            cur++;
            if (!branch_enabled) continue;
            output += '#';
            continue;
        }
        /*!stags:re2c format = 'unsigned char *@@ = nullptr;\n'; */
        /*!re2c
            re2c:define:YYCURSOR = cur;
            re2c:define:YYMARKER = mar;
            re2c:yyfill:enable = 0;
            re2c:flags:tags = 1;
            re2c:define:YYCTYPE = "unsigned char";

            end = "\x00";
            newline = "\n";
            single_line_comment = "//" [^\n\x00]*;
            multi_line_comment = "/*" ([^*\x00] | "*"+[^*/\x00])* "*"+"/";
            unterminated_multi_line_comment = "/*" ([^*\x00] | "*"+[^*/\x00])* "*"* "\x00";
            comment = (single_line_comment | multi_line_comment);
            // Keep in sync with `directive_blanks`
            blank = [ \t\v\f\r];
            whitespace = blank+;
            // The rest of a physical directive line after a keyword or a
            // name: empty or starting with a character that cannot continue
            // the name. `directive_end()` finds where the directive ends.
            directive_rest = ([^a-zA-Z0-9_\n\x00] [^\n\x00]*)?;
            // A comment separates the parts of a directive like a blank
            directive_space = whitespace | multi_line_comment;
            digit = [0-9];
            digits = digit+;
            int_oct = "0"[oO]([0-7] | "_" [0-7])+;
            int_bin = "0"[bB]([01] | "_" [01])+;
            int_hex = "0"[xX]([0-9a-fA-F] | "_" [0-9a-fA-F])+;
            int = digits | int_oct | int_bin | int_hex;
            char =  [a-zA-Z_];
            name = char (char | digit)*;

            * {
                if (!branch_enabled) continue;
                output.append(token(tok, cur));
                continue;
            }
            end {
                if (ConditionalDirective_stack.size() > 0) {
                    ConditionalDirective directive = ConditionalDirective_stack[ConditionalDirective_stack.size() - 1];
                    std::string unterminated_directive = "#" + to_string(directive.type);
                    throw PreprocessorError("Unterminated " + unterminated_directive, directive.loc);
                }
                break;
            }

            unterminated_multi_line_comment {
                Location loc;
                loc.first = source_offset(tok - string_start);
                loc.last = loc.first;
                throw PreprocessorError("Unterminated comment", loc);
            }
            "!" [^\n\x00]* newline {
                if (!branch_enabled) continue;
                output.append(token(tok, cur));
                continue;
            }
            // Null preprocessing directive (C99 6.10.7 / C23 6.10.9):
            // A line containing only "#" (with optional whitespace and/or
            // C-style comments) has no effect.
            "#" whitespace? (comment whitespace?)* newline {
                if (!branch_enabled) continue;
                drop_input(lm, output, input, cur-string_start);
                continue;
            }
            line_control_space = blank | multi_line_comment;
            "#" line_control_space* @t1 ("line" line_control_space | digits) {
                if (!branch_enabled) {
                    directive_end(string_start, cur, cur);
                    continue;
                }
                bool marker = std::isdigit(*t1);
                cur = marker ? t1 : t1 + 4;
                unsigned char *control_start = cur;
                std::string control;
                while (*cur != '\n' && *cur != '\0') {
                    if (!consume_line_control_token(control, string_start, cur)) {
                        control += *cur++;
                    }
                }
                unsigned char *control_end = cur;
                if (*cur == '\n') cur++;
                std::string expanded = control;
                if (!marker) {
                    Result<std::string> res = expand_operands(control_start,
                        control_end);
                    if (!res.ok) return fail();
                    expanded = res.result;
                }
                uint32_t line;
                std::string next_filename = logical_filename;
                if (parse_line_control(expanded, marker, line, next_filename)) {
                    uint32_t next_line = physical_line_at(cur);
                    line_offset = static_cast<int64_t>(line) - next_line;
                    logical_filename = next_filename;
                    if (!macro_expansion) {
                        lm.files.back().line_directives.push_back(
                            {next_line, line, next_filename});
                    }
                }
                std::string directive = (marker ? "# " : "#line") + expanded + "\n";
                if (directive == token(tok, cur)) {
                    output.append(directive);
                } else {
                    interval_end_type_0(lm, output.size(), tok - string_start);
                    output.append(directive);
                    interval_end(lm, output.size(), cur - string_start,
                        cur - tok, 1);
                }
                continue;
            }
            // As in cpp, the body of an object-like macro starts after the
            // blanks that follow the name, or right after the name at a
            // character that cannot continue it and is not "(": `#define
            // X+1` defines X as `+1`, `#define X=1` as `=1`. A comment
            // there (`#define X/**/2`) stays in the body, and macro
            // expansion removes it.
            "#" directive_space* "define" directive_space+ @t1 name @t2 (whitespace? | whitespace @t3 [^\n\x00]* | @t5 ([^\n\x00] \ (blank | [a-zA-Z0-9_(])) [^\n\x00]* ) newline  {
                if (not_directive(tok, t2)) continue;
                if (t5 != nullptr) t3 = t5;
                if (t3 != nullptr) {
                    t4 = trim_trailing_blanks(t3,
                        directive_end(string_start, t3, cur));
                }
                if (!branch_enabled) continue;
                std::string macro_name = token(t1, t2), macro_subs;
                if (t3 != nullptr) {
                    macro_subs = token(t3, t4);
                }
                CPPMacro fn;
                fn.expansion = macro_subs;
                macro_definitions[macro_name] = fn;

                drop_input(lm, output, input, cur-string_start);
                continue;
            }
            // A function-like macro: its parameter list is parsed here, so
            // that an invalid one is reported instead of being left to the
            // Fortran tokenizer
            "#" directive_space* "define" directive_space+ @t1 name @t2 '(' {
                unsigned char *params = cur;
                if (not_directive(tok, params)) continue;
                if (!branch_enabled) {
                    directive_end(string_start, params, cur);
                    continue;
                }
                std::string macro_name = token(t1, t2);
                CPPMacro fn;
                fn.function_like = true;
                unsigned char *body = params;
                std::string error = parse_macro_parameters(body, fn.args);
                if (!error.empty() && body[0] == '.' && body[1] == '.'
                        && body[2] == '.') {
                    // Variadic macros are not supported yet: as before,
                    // the directive is left to the Fortran tokenizer, which
                    // warns that it is ignored
                    cur = tok + 1;
                    output += '#';
                    continue;
                }
                if (!error.empty()) {
                    Location loc;
                    loc.first = source_offset(body - string_start);
                    loc.last = loc.first;
                    throw PreprocessorError(error, loc);
                }
                skip_blanks(body);
                fn.expansion = token(body, trim_trailing_blanks(body,
                    directive_end(string_start, body, cur)));
                macro_definitions[macro_name] = fn;

                drop_input(lm, output, input, cur-string_start);
                continue;
            }
            "#" directive_space* "undef" directive_space+ @t1 name @t2 directive_rest newline  {
                if (not_directive(tok, t2)) continue;
                directive_end(string_start, t2, cur);
                if (!branch_enabled) continue;
                std::string macro_name = token(t1, t2);
                auto search = macro_definitions.find(macro_name);
                if (search != macro_definitions.end()) {
                    macro_definitions.erase(search);
                }

                drop_input(lm, output, input, cur-string_start);
                continue;
            }
            "#" directive_space* "ifdef" directive_space+ @t1 name @t2 [^\n\x00]* newline {
                if (not_directive(tok, t2)) continue;
                directive_end(string_start, t2, cur);
                ConditionalDirective ifdef;
                ifdef.active = branch_enabled;
                ifdef.type = DirectiveType::Ifdef;
                Location loc;
                loc.first = source_offset(tok - string_start);
                loc.last = loc.first;
                ifdef.loc = loc;
                if (ifdef.active) {
                    std::string macro_name = token(t1, t2);
                    if (macro_definitions.find(macro_name) != macro_definitions.end()) {
                        ifdef.branch_enabled = true;
                        ifdef.enabled_branch_executed = true;
                    } else {
                        ifdef.branch_enabled = false;
                    }
                    branch_enabled = ifdef.branch_enabled;
                } else {
                    ifdef.branch_enabled = false;
                }
                ConditionalDirective_stack.push_back(ifdef);
                if (!ifdef.active) continue;

                drop_input(lm, output, input, cur-string_start);
                continue;
            }
            "#" directive_space* "ifndef" directive_space+ @t1 name @t2 [^\n\x00]* newline {
                if (not_directive(tok, t2)) continue;
                directive_end(string_start, t2, cur);
                ConditionalDirective ifndef;
                ifndef.active = branch_enabled;
                ifndef.type = DirectiveType::Ifndef;
                Location loc;
                loc.first = source_offset(tok - string_start);
                loc.last = loc.first;
                ifndef.loc = loc;
                if (ifndef.active) {
                    std::string macro_name = token(t1, t2);
                    if (macro_definitions.find(macro_name) != macro_definitions.end()) {
                        ifndef.branch_enabled = false;
                    } else {
                        ifndef.branch_enabled = true;
                        ifndef.enabled_branch_executed = true;
                    }
                    branch_enabled = ifndef.branch_enabled;
                } else {
                    ifndef.branch_enabled = false;
                }
                ConditionalDirective_stack.push_back(ifndef);
                if (!ifndef.active) continue;

                drop_input(lm, output, input, cur-string_start);
                continue;
            }
            // An #ifdef or #ifndef not followed by a name is an error, but
            // in a skipped group it still opens a group (C11 6.10.1p6)
            "#" directive_space* @t2 ("ifdef" | "ifndef") @t1 directive_rest newline {
                if (not_directive(tok, t1)) continue;
                directive_end(string_start, t1, cur);
                std::string directive_name = token(t2, t1);
                if (branch_enabled) {
                    unsigned char *name = t1;
                    skip_directive_space(name);
                    macro_name_error(string_start, name, directive_name);
                }
                ConditionalDirective directive;
                directive.active = false;
                directive.branch_enabled = false;
                directive.type = directive_name == "ifdef"
                    ? DirectiveType::Ifdef : DirectiveType::Ifndef;
                Location loc;
                loc.first = source_offset(tok - string_start);
                loc.last = loc.first;
                directive.loc = loc;
                ConditionalDirective_stack.push_back(directive);
                continue;
            }
            "#" directive_space* "if" @t1 directive_rest newline {
                if (not_directive(tok, t1)) continue;
                ConditionalDirective if_directive;
                if_directive.active = branch_enabled;
                if_directive.type = DirectiveType::If;
                Location loc;
                loc.first = source_offset(tok - string_start);
                loc.last = loc.first;
                if_directive.loc = loc;
                if (if_directive.active) {
                    // A comment in the expression can continue on the
                    // following lines, which the directive then includes
                    unsigned char *expression_end = t1;
                    bool test_true = evaluate_expression(string_start,
                        expression_end, macro_definitions, "#if",
                        builtin_expansion);
                    if (expression_end > cur) cur = expression_end;
                    if (test_true) {
                        if_directive.branch_enabled = true;
                        if_directive.enabled_branch_executed = true;
                    } else {
                        if_directive.branch_enabled = false;
                    }
                    branch_enabled = if_directive.branch_enabled;
                } else {
                    directive_end(string_start, t1, cur);
                    if_directive.branch_enabled = false;
                }
                ConditionalDirective_stack.push_back(if_directive);
                if (!if_directive.active) continue;

                drop_input(lm, output, input, cur-string_start);
                continue;
            }
            "#" directive_space* "else" @t1 directive_rest newline  {
                if (not_directive(tok, t1)) continue;
                directive_end(string_start, t1, cur);
                if (ConditionalDirective_stack.size() == 0) {
                    Location loc;
                    loc.first = source_offset(tok - string_start);
                    loc.last = source_offset(t1 - string_start) - 1;
                    throw PreprocessorError("#else encountered outside of #ifdef or #ifndef", loc);
                }
                if (ConditionalDirective_stack.back().else_seen) {
                    after_else_error(ConditionalDirective_stack.back(), "else",
                        source_offset(tok - string_start),
                        source_offset(t1 - string_start) - 1);
                }
                ConditionalDirective_stack.back().else_seen = true;
                ConditionalDirective ifdef = ConditionalDirective_stack[ConditionalDirective_stack.size()-1];
                if (ifdef.active) {
                    if (!ifdef.branch_enabled && !ifdef.enabled_branch_executed) {
                        ifdef.branch_enabled = true;
                        ifdef.enabled_branch_executed = true;
                    } else {
                        ifdef.branch_enabled = false;
                    }
                    ConditionalDirective_stack[ConditionalDirective_stack.size()-1] = ifdef;
                    branch_enabled = ifdef.branch_enabled;
                } else {
                    continue;
                }

                drop_input(lm, output, input, cur-string_start);
                continue;
            }
            // #elifdef NAME and #elifndef NAME (C23) are #elif defined(NAME)
            // and #elif !defined(NAME)
            "#" directive_space* @t2 ("elif" | "elifdef" | "elifndef") @t1 directive_rest newline  {
                if (not_directive(tok, t1)) continue;
                std::string directive_name = token(t2, t1);
                if (ConditionalDirective_stack.size() == 0) {
                    Location loc;
                    loc.first = source_offset(tok - string_start);
                    loc.last = source_offset(t1 - string_start) - 1;
                    throw PreprocessorError("#" + directive_name + " encountered outside of #ifdef or #ifndef", loc);
                }
                ConditionalDirective ifdef = ConditionalDirective_stack[ConditionalDirective_stack.size()-1];
                if (ifdef.else_seen) {
                    after_else_error(ifdef, directive_name,
                        source_offset(tok - string_start),
                        source_offset(t1 - string_start) - 1);
                }
                if (ifdef.active) {
                    if (!ifdef.branch_enabled && !ifdef.enabled_branch_executed) {
                        bool test_true;
                        if (directive_name == "elif") {
                            unsigned char *expression_end = t1;
                            test_true = evaluate_expression(string_start,
                                expression_end, macro_definitions, "#elif",
                                builtin_expansion);
                            if (expression_end > cur) cur = expression_end;
                        } else {
                            unsigned char *name = t1;
                            skip_directive_space(name);
                            unsigned char *name_end = identifier_end(name);
                            if (name_end == name) {
                                directive_end(string_start, t1, cur);
                                macro_name_error(string_start, name, directive_name);
                            }
                            directive_end(string_start, name_end, cur);
                            bool defined = macro_definitions.find(token(name, name_end))
                                != macro_definitions.end();
                            test_true = defined == (directive_name == "elifdef");
                        }
                        if (test_true) {
                            ifdef.branch_enabled = true;
                            ifdef.enabled_branch_executed = true;
                        } else {
                            ifdef.branch_enabled = false;
                        }
                    } else {
                        directive_end(string_start, t1, cur);
                        ifdef.branch_enabled = false;
                    }
                    branch_enabled = ifdef.branch_enabled;
                    ConditionalDirective_stack[ConditionalDirective_stack.size()-1] = ifdef;
                } else {
                    directive_end(string_start, t1, cur);
                    continue;
                }

                drop_input(lm, output, input, cur-string_start);
                continue;
            }
            "#" directive_space* "endif" @t1 directive_rest newline  {
                if (not_directive(tok, t1)) continue;
                directive_end(string_start, t1, cur);
                if (ConditionalDirective_stack.size() == 0) {
                    Location loc;
                    loc.first = source_offset(tok - string_start);
                    loc.last = source_offset(t1 - string_start) - 1;
                    throw PreprocessorError("#endif encountered outside of #ifdef or #ifndef", loc);
                }
                ConditionalDirective ifdef = ConditionalDirective_stack[ConditionalDirective_stack.size()-1];
                ConditionalDirective_stack.pop_back();
                if (ifdef.active) {
                    branch_enabled = true;
                } else {
                    continue;
                }

                drop_input(lm, output, input, cur-string_start);
                continue;
            }
            "#" directive_space* "warning" @t1 directive_rest newline {
                if (not_directive(tok, t1)) continue;
                skip_blanks(t1);
                std::string msg;
                directive_end(string_start, t1, cur, &msg);
                if (!branch_enabled) continue;
                Location loc;
                loc.first = source_offset(tok - string_start);
                loc.last = source_offset((cur > string_start ? cur - 1 : cur) - string_start);
                diagnostics.add(diag::Diagnostic(
                    "#warning " + msg, diag::Level::Warning,
                    diag::Stage::CPreprocessor,
                    { diag::Label("", {loc}) }));
                drop_input(lm, output, input, cur-string_start);
                continue;
            }
            "#" directive_space* "error" @t1 directive_rest newline {
                if (not_directive(tok, t1)) continue;
                skip_blanks(t1);
                std::string msg;
                directive_end(string_start, t1, cur, &msg);
                if (!branch_enabled) continue;
                Location loc;
                loc.first = source_offset(tok - string_start);
                loc.last = source_offset((cur > string_start ? cur - 1 : cur) - string_start);
                throw PreprocessorError(diag::Diagnostic(
                    "#error " + msg, diag::Level::Error,
                    diag::Stage::CPreprocessor,
                    { diag::Label("", {loc}) }));
            }
            "#" directive_space* "include" directive_space* ["<] @t1 [^">\x00]* @t2 [">] [^\n\x00]* newline {
                if (not_directive(tok, t2 + 1)) continue;
                directive_end(string_start, t2 + 1, cur);
                if (!branch_enabled) continue;
                Location loc;
                loc.first = source_offset(t1 - string_start);
                loc.last = source_offset(t2-1 - string_start);
                if (!include_file(token(t1, t2), t1[-1] == '"', loc, tok)) {
                    return fail();
                }
                continue;
            }
            // Any other operand is macro-expanded as the operands of #line
            // are, and must then be a "file" or <file> (C11 6.10.2p4). As
            // with the form above, the text after the name is ignored.
            "#" directive_space* "include" @t1 directive_rest newline {
                if (not_directive(tok, t1)) continue;
                unsigned char *operand_end = directive_end(string_start, t1, cur);
                if (!branch_enabled) continue;
                unsigned char *operand = t1;
                skip_directive_space(operand);
                while (operand_end > operand && (operand_end[-1] == ' '
                        || operand_end[-1] == '\t' || operand_end[-1] == '\v'
                        || operand_end[-1] == '\r')) operand_end--;
                Location loc;
                if (operand == operand_end) {
                    loc.first = source_offset(tok - string_start);
                    loc.last = source_offset(t1 - 1 - string_start);
                } else {
                    loc.first = source_offset(operand - string_start);
                    loc.last = source_offset(operand_end - 1 - string_start);
                }
                std::string expanded;
                // The form above takes a "file" that is closed
                if (*operand != '"') {
                    Result<std::string> res = expand_operands(t1, operand_end);
                    if (!res.ok) return fail();
                    expanded = res.result;
                }
                size_t first = expanded.find_first_not_of(" \t\v\f\r");
                size_t close = std::string::npos;
                if (first != std::string::npos
                        && (expanded[first] == '"' || expanded[first] == '<')) {
                    close = expanded.find(expanded[first] == '"' ? '"' : '>',
                        first + 1);
                }
                if (close == std::string::npos) {
                    throw PreprocessorError(
                        "#include expects \"FILENAME\" or <FILENAME>", loc);
                }
                if (!include_file(expanded.substr(first + 1, close - first - 1),
                        expanded[first] == '"', loc, tok)) {
                    return fail();
                }
                continue;
            }
            name {
                if (!branch_enabled) continue;
                std::string t = token(tok, cur);
                if (hideset && hideset->count(t) > 0) {
                    // The name of a macro found while its own replacement
                    // is rescanned is not replaced, not even when the text
                    // is rescanned again (C11 6.10.3.4p2): keep it opaque
                    if (string_tokens) string_tokens->emplace(output.size(), t.size());
                    output.append(t);
                    continue;
                }
                if (macro_definitions.find(t) != macro_definitions.end()) {
                    // Skips the blanks (and comments in line controls)
                    // between a function-like macro name and its `(`. The
                    // `(` may start a following line, as a newline is white
                    // space there (C11 6.10.3p10), but not a directive line
                    // that intervenes, whose `#` ends the search.
                    auto skip_to_arguments = [&](unsigned char *p) {
                        for (;;) {
                            while (is_directive_blank(*p) || *p == '\n'
                                    || (token_mode == CPPTokenMode::LineControl
                                        && std::isspace(*p))) p++;
                            if (token_mode != CPPTokenMode::LineControl
                                    || *p != '/' || p[1] != '*') break;
                            std::string comment;
                            consume_line_control_token(comment, string_start, p);
                        }
                        return p;
                    };
                    // Per C standard §6.10.3: a function-like macro name
                    // not followed by ( is not treated as a macro invocation
                    if (macro_definitions[t].function_like) {
                        unsigned char *next = skip_to_arguments(cur);
                        if (*next != '(') {
                            // At the end of a replacement, the `(` may
                            // still follow the invocation being replaced
                            if (*next == '\0') trailing_open_name = output.size();
                            output.append(t);
                            continue;
                        }
                        // At the end of a replacement, the argument list
                        // may still be closed by the text that follows the
                        // invocation being replaced
                        size_t depth = 0;
                        Location loc;
                        loc.first = source_offset(next - string_start);
                        loc.last = loc.first;
                        if (open_name && !skip_argument_list(string_start, next,
                                depth, token_mode, &input_string_tokens, loc)) {
                            trailing_open_name = output.size();
                            output.append(t);
                            cur = append_unreplaced(cur);
                            continue;
                        }
                    }

                    // Prepare the start of the interval
                    interval_end_type_0(lm, output.size(), tok-string_start);
                    size_t replacement_start = output.size();

                    size_t name_size = t.size();
                    Location name_loc;
                    name_loc.first = source_offset(tok - string_start);
                    name_loc.last = source_offset(tok - string_start + t.size() - 1);
                    uint32_t macro_line = logical_line_at(tok);
                    // The invocation, from its name to the text read so far
                    // (`name_loc` moves to an argument list that follows a
                    // replacement, so the start is kept here)
                    uint32_t invocation_first = name_loc.first;
                    auto invocation_loc = [&]() {
                        Location loc;
                        loc.first = invocation_first;
                        loc.last = source_offset(cur - 1 - string_start);
                        return loc;
                    };
                    // The argument list, from `(` to `)`, of an invocation
                    // that a replacement left open, completed with the text
                    // before `cur`
                    std::string open_args;
                    CPPStringTokens open_args_tokens;
                    for (;;) {
                        // Expand the macro once
                        std::string expansion;
                        CPPStringTokens expansion_tokens;
                        if (macro_definitions[t].function_like) {
                            std::vector<std::string> args;
                            std::vector<CPPStringTokens> argument_tokens;
                            if (open_args.empty()) {
                                cur = skip_to_arguments(cur);
                                args = parse_arguments(string_start, cur, token_mode,
                                    &input_string_tokens, &argument_tokens);
                                if (*cur != ')') {
                                    Location loc;
                                    loc.first = source_offset(cur - string_start);
                                    loc.last = loc.first;
                                    throw PreprocessorError("expected ')'", loc);
                                }
                                macro_line = logical_line_at(cur);
                                cur++;
                            } else {
                                unsigned char *args_start = (unsigned char *)&open_args[0];
                                unsigned char *args_cur = args_start;
                                args = parse_arguments(args_start, args_cur, token_mode,
                                    &open_args_tokens, &argument_tokens);
                                LCOMPILERS_ASSERT(args_cur + 1 == args_start + open_args.size())
                                open_args.clear();
                                open_args_tokens.clear();
                            }
                            check_macro_arguments(t, macro_definitions[t].args, args,
                                &argument_tokens, name_loc);
                            // The arguments are replaced before substitution,
                            // keeping `args` and `argument_tokens` unexpanded
                            // for the operands of `#` and `##`
                            std::vector<std::string> expanded_args = args;
                            std::vector<CPPStringTokens> expanded_tokens = argument_tokens;
                            for (size_t i = 0; i < args.size(); i++) {
                                LocationManager lm_tmp = nested_location_manager(lm,
                                    macro_line);
                                size_t n_diagnostics = diagnostics.diagnostics.size();
                                Result<std::string> res = run_spliced(expanded_args[i], lm_tmp,
                                    macro_definitions, diagnostics, true, nullptr, logical_filename,
                                    token_mode, &expanded_tokens[i], hideset);
                                // Also a `#warning` in an argument that
                                // spans lines
                                locate_in_invocation(diagnostics, n_diagnostics,
                                    invocation_loc());
                                if (res.ok) {
                                    expanded_args[i] = res.result;
                                } else {
                                    return fail();
                                }
                                // Join the lines once the directives in the
                                // argument have been processed
                                if (!compiler_options.fixed_form) {
                                    join_argument_lines(expanded_args[i]);
                                    join_argument_lines(args[i]);
                                }
                            }
                            expansion = function_like_macro_expansion(
                                macro_definitions[t].args,
                                macro_definitions[t].expansion,
                                args,
                                expanded_args, token_mode, &argument_tokens,
                                &expanded_tokens, &expansion_tokens);
                        } else {
                            if (t == "__LINE__") {
                                expansion = std::to_string(macro_line);
                            } else if (t == "__FILE__") {
                                expansion = quote_line_filename(logical_filename);
                                expansion_tokens.emplace(0, expansion.size());
                            } else if (macro_definitions[t].expansion.find("##")
                                    != std::string::npos) {
                                // `##` also pastes in an object-like macro
                                std::vector<std::string> no_args;
                                expansion = function_like_macro_expansion(no_args,
                                    macro_definitions[t].expansion, no_args, no_args,
                                    token_mode, nullptr, nullptr, &expansion_tokens);
                            } else {
                                expansion = macro_definitions[t].expansion;
                            }
                        }

                        // Rescan the expansion, in which `t` is not replaced
                        // again
                        std::set<std::string> expansion_hideset;
                        if (hideset) expansion_hideset = *hideset;
                        expansion_hideset.insert(t);
                        size_t open = std::string::npos;
                        LocationManager lm_tmp = nested_location_manager(lm,
                            macro_line);
                        size_t n_diagnostics = diagnostics.diagnostics.size();
                        Result<std::string> res = run_spliced(expansion, lm_tmp,
                            macro_definitions, diagnostics, true, nullptr, logical_filename,
                            token_mode, &expansion_tokens, &expansion_hideset, &open);
                        locate_in_invocation(diagnostics, n_diagnostics,
                            invocation_loc());
                        if (res.ok) {
                            expansion = res.result;
                        } else {
                            return fail();
                        }

                        // Output the rescanned expansion. A function-like
                        // macro name that ends it is rescanned together with
                        // the rest of the text (C11 6.10.3.4p1), so it takes
                        // the arguments that follow the invocation, as in
                        // `h(5)` with `#define h g` and `#define g(a) a+1`.
                        // Likewise, an argument list that it leaves open is
                        // completed by that text, as in `neg_open 5)` with
                        // `#define neg_open neg(`.
                        if (open == std::string::npos) {
                            append_string_tokens(string_tokens, expansion_tokens,
                                output.size());
                            output.append(expansion);
                            break;
                        }
                        size_t name_end = open;
                        while (name_end < expansion.size()
                                && (std::isalnum(static_cast<unsigned char>(expansion[name_end]))
                                    || expansion[name_end] == '_')) name_end++;
                        size_t args_pos = expansion.find('(', name_end);
                        unsigned char *next = skip_to_arguments(cur);
                        if (args_pos == std::string::npos && *next != '(') {
                            if (*next == '\0') trailing_open_name = output.size() + open;
                            append_string_tokens(string_tokens, expansion_tokens,
                                output.size());
                            output.append(expansion);
                            break;
                        }
                        // An argument list still open at the end of this
                        // replacement is completed by the text that follows
                        // the invocation being replaced
                        auto leave_open = [&]() {
                            trailing_open_name = output.size() + open;
                            append_string_tokens(string_tokens, expansion_tokens,
                                output.size());
                            output.append(expansion);
                            cur = append_unreplaced(cur);
                        };
                        if (args_pos != std::string::npos) {
                            unsigned char *expansion_start = (unsigned char *)&expansion[0];
                            unsigned char *p = expansion_start + args_pos;
                            // The `(` still unmatched at the end of the
                            // expansion, then the text that closes them
                            size_t depth = 0;
                            skip_argument_list(expansion_start, p, depth,
                                token_mode, &expansion_tokens, name_loc);
                            LCOMPILERS_ASSERT(*p == '\0' && depth > 0)
                            p = cur;
                            if (!skip_argument_list(string_start, p, depth, token_mode,
                                    &input_string_tokens, name_loc)) {
                                if (!open_name) {
                                    throw PreprocessorError(
                                        "Argument list is not closed with ')'", name_loc);
                                }
                                leave_open();
                                break;
                            }
                            for (const auto &token : expansion_tokens) {
                                if (token.first >= args_pos) {
                                    open_args_tokens.emplace(token.first - args_pos,
                                        token.second);
                                }
                            }
                            open_args = expansion.substr(args_pos);
                            size_t source_pos = cur - string_start;
                            for (auto token = input_string_tokens.lower_bound(source_pos);
                                    token != input_string_tokens.end()
                                    && token->first < source_offset(p - string_start);
                                    ++token) {
                                open_args_tokens.emplace(
                                    open_args.size() + token->first - source_pos,
                                    token->second);
                            }
                            open_args.append((char *)cur, p + 1 - cur);
                            macro_line = logical_line_at(p);
                            cur = p + 1;
                        } else {
                            name_loc.first = source_offset(next - string_start);
                            name_loc.last = name_loc.first;
                            // The argument list starts in the text here, as
                            // in `g(~` with `#define g f` and `#define f(a)`
                            unsigned char *p = next;
                            size_t depth = 0;
                            if (open_name && !skip_argument_list(string_start, p,
                                    depth, token_mode, &input_string_tokens, name_loc)) {
                                leave_open();
                                break;
                            }
                        }
                        for (const auto &token : expansion_tokens) {
                            if (token.first >= open) break;
                            if (string_tokens) {
                                string_tokens->emplace(output.size() + token.first,
                                    token.second);
                            }
                        }
                        output.append(expansion, 0, open);
                        // Like the `)` that ends the invocation, the name is
                        // hidden only by the macros that hide the text here
                        // (Prosser's algorithm), so `t` may be replaced again
                        t = expansion.substr(open, name_end - open);
                        LCOMPILERS_ASSERT(macro_definitions[t].function_like);
                    }

                    add_pending_newlines(tok, replacement_start);
                    // Prepare the end of the interval
                    interval_end(lm, output.size(), cur-string_start,
                        name_size, 1);
                } else {
                    output.append(t);
                }
                continue;
            }
            '"' ('""'|[^"\x00])* '"' | "'" ("''"|[^'\x00])* "'" {
                cur = tok + 1;
                bool closed = scan_literal(cur, *tok);
                if (!branch_enabled) continue;
                if (!closed) open_quote = *tok;
                append_literal(tok);
                continue;
            }
            "/*" {
                // Skip the whole comment, also in a skipped group, so that a
                // directive on a line inside it is not processed
                cur++;
                while (!(*cur == '/' && *(cur - 1) == '*')) {
                    cur++;
                }
                cur++;
                if (!branch_enabled) continue;
                interval_end_type_0(lm, output.size(), cur-string_start);
                add_pending_newlines(tok, output.size());
                continue;
            }
        */
    }
    } catch (const LFortran::PreprocessorError &e) {
        diagnostics.add(e.d);
        return fail();
    }
    if (pending_newlines > 0) emit_pending_newlines(input.size());
    lm.files.back().out_start0.push_back(source_offset(output.size()));
    lm.files.back().in_start0.push_back(source_offset(input.size()));
    // The just created interval ID:
    size_t N = lm.files.back().out_start0.size()-2;
    lm.files.back().in_size0.push_back(
        lm.files.back().out_start0[N+1] - lm.files.back().out_start0[N]);
    lm.files.back().interval_type0.push_back(0);
    lm.files.back().cpp_include_starts = std::move(include_starts);
    lm.files.back().cpp_includes = std::move(includes);
    if (open_name) *open_name = trailing_open_name;

    // Uncomment for debugging
    /*
    std::cout << "in_start0: ";
    for (auto A : lm.files.back().in_start0) { std::cout << A << " "; }
    std::cout << std::endl;
    std::cout << "in_size0: ";
    for (auto A : lm.files.back().in_size0) { std::cout << A << " "; }
    std::cout << std::endl;
    std::cout << "interval_type0: ";
    for (auto A : lm.files.back().interval_type0) { std::cout << A << " "; }
    std::cout << std::endl;
    std::cout << "out_start0: ";
    for (auto A : lm.files.back().out_start0) { std::cout << A << " "; }
    std::cout << std::endl;
    */

    return output;
}

namespace {

std::string token(unsigned char *tok, unsigned char* cur)
{
    return std::string((char *)tok, cur - tok);
}

std::string stringize_macro_argument(const std::string &arg)
{
    size_t start = 0;
    while (start < arg.size() && std::isspace(static_cast<unsigned char>(arg[start]))) {
        start++;
    }
    size_t end = arg.size();
    while (end > start && std::isspace(static_cast<unsigned char>(arg[end - 1]))) {
        end--;
    }

    std::string body;
    bool in_space = false;
    for (size_t i = start; i < end; i++) {
        unsigned char ch = static_cast<unsigned char>(arg[i]);
        if (std::isspace(ch)) {
            if (!in_space) {
                body.push_back(' ');
                in_space = true;
            }
            continue;
        }
        in_space = false;
        if (ch == '\\' || ch == '"') {
            body.push_back('\\');
        }
        body.push_back(static_cast<char>(ch));
    }
    return "\"" + body + "\"";
}

}

/*
The replacement list `expansion` with its parameters `def_args` replaced by
the arguments `call_args` (C11 6.10.3.1-3). A parameter is replaced by its
macro-replaced argument from `expanded_args`, except that the operand of `#`
is stringized and the operands of `##` are pasted unreplaced, without the
blanks around the argument. An empty operand of `##` is a placemarker
(C11 6.10.3.3p2-3): the other operand is kept unchanged. `argument_tokens`
and `expanded_tokens` hold the opaque spans of `call_args` and
`expanded_args`; those of the output are written to `string_tokens`, except
that the two pasted tokens become one new token, which is not opaque.
*/
std::string function_like_macro_expansion(
            std::vector<std::string> &def_args,
            std::string &expansion,
            std::vector<std::string> &call_args,
            std::vector<std::string> &expanded_args, CPPTokenMode token_mode,
            const std::vector<CPPStringTokens> *argument_tokens,
            const std::vector<CPPStringTokens> *expanded_tokens,
            CPPStringTokens *string_tokens) {
    LCOMPILERS_ASSERT(expansion[expansion.size()] == '\0');
    unsigned char *string_start=(unsigned char*)(&expansion[0]);
    unsigned char *cur = string_start;
    std::string output;
    // Whether the next operand follows `##`, and whether the last operand
    // output is a placemarker
    bool paste = false;
    bool placemarker = false;
    // Outputs the operand `text[first:last]` with its opaque `spans`
    auto append_operand = [&](const std::string &text, size_t first,
            size_t last, const CPPStringTokens *spans) {
        bool empty = first == last;
        bool join = paste && !placemarker && !empty;
        if (join && string_tokens && !string_tokens->empty()) {
            auto left = std::prev(string_tokens->end());
            if (left->first + left->second == output.size()) {
                string_tokens->erase(left);
            }
        }
        if (spans && string_tokens) {
            for (const auto &span : *spans) {
                if (span.first < first || span.first >= last
                        || (join && span.first == first)) continue;
                string_tokens->emplace(output.size() + span.first - first,
                    span.second);
            }
        }
        output.append(text, first, last - first);
        placemarker = paste ? placemarker && empty : empty;
        paste = false;
    };
    auto is_blank = [](unsigned char c) { return std::isspace(c) != 0; };
    for (;;) {
        unsigned char *tok = cur;
        unsigned char *mar;
        std::string control_token;
        if (token_mode == CPPTokenMode::LineControl
                && consume_line_control_token(control_token, string_start, cur)) {
            if (control_token == " ") {
                output.append(control_token);
            } else {
                append_operand(control_token, 0, control_token.size(), nullptr);
            }
            continue;
        }
        /*!re2c
            re2c:define:YYCURSOR = cur;
            re2c:define:YYMARKER = mar;
            re2c:yyfill:enable = 0;
            re2c:define:YYCTYPE = "unsigned char";

            "##" {
                if (!placemarker) {
                    while (!output.empty() && is_directive_blank(output.back())) {
                        output.pop_back();
                    }
                }
                paste = true;
                skip_blanks(cur);
                continue;
            }
            "#" blank* name {
                unsigned char *param = tok + 1;
                skip_blanks(param);
                std::string t = token(param, cur);
                auto search = std::find(def_args.begin(), def_args.end(), t);
                if (search != def_args.end()) {
                    size_t i = std::distance(def_args.begin(), search);
                    t = stringize_macro_argument(call_args[i]);
                } else {
                    t = token(tok, cur);
                }
                append_operand(t, 0, t.size(), nullptr);
                continue;
            }
            blank {
                output.append(token(tok, cur));
                continue;
            }
            * {
                std::string t = token(tok, cur);
                append_operand(t, 0, t.size(), nullptr);
                continue;
            }
            end {
                break;
            }
            name {
                std::string t = token(tok, cur);
                auto search = std::find(def_args.begin(), def_args.end(), t);
                if (search == def_args.end()) {
                    append_operand(t, 0, t.size(), nullptr);
                    continue;
                }
                size_t i = std::distance(def_args.begin(), search);
                unsigned char *next = cur;
                skip_blanks(next);
                if (paste || (next[0] == '#' && next[1] == '#')) {
                    const std::string &arg = call_args[i];
                    size_t first = 0, last = arg.size();
                    while (first < last && is_blank(arg[first])) first++;
                    while (last > first && is_blank(arg[last - 1])) last--;
                    append_operand(arg, first, last,
                        argument_tokens ? &(*argument_tokens)[i] : nullptr);
                } else {
                    append_operand(expanded_args[i], 0, expanded_args[i].size(),
                        expanded_tokens ? &(*expanded_tokens)[i] : nullptr);
                }
                continue;
            }
            '"' ('""'|[^"\x00])* '"' {
                std::string t = token(tok, cur);
                append_operand(t, 0, t.size(), nullptr);
                continue;
            }
            "'" ("''"|[^'\x00])* "'" {
                std::string t = token(tok, cur);
                append_operand(t, 0, t.size(), nullptr);
                continue;
            }
        */
    }
    return output;
}

enum CPPTokenType {
    TK_EOF, TK_NAME, TK_INTEGER, TK_STRING, TK_AND, TK_OR, TK_NEG,
    TK_LPAREN, TK_RPAREN, TK_LT, TK_GT, TK_LTE, TK_GTE, TK_NE, TK_EQ,
    TK_PLUS, TK_MINUS, TK_MUL, TK_DIV, TK_PERCENT, TK_LSHIFT, TK_RSHIFT,
    TK_BITAND, TK_BITOR, TK_BITXOR, TK_BITNOT, TK_QUESTION, TK_COLON,
    TK_COMMA, TK_HASH, TK_HASHHASH, TK_OTHER
};

std::string token_type_to_string(CPPTokenType type) {
    switch (type) {
        case (TK_EOF)     : return "end of line";
        case (TK_NAME)    : return "name";
        case (TK_INTEGER) : return "integer";
        case (TK_STRING)  : return "string";
        case (TK_AND)     : return "&&";
        case (TK_OR)      : return "||";
        case (TK_NEG)     : return "!";
        case (TK_LPAREN)  : return "(";
        case (TK_RPAREN)  : return ")";
        case (TK_LT)      : return "<";
        case (TK_GT)      : return ">";
        case (TK_LTE)     : return "<=";
        case (TK_GTE)     : return ">=";
        case (TK_NE)      : return "/=";
        case (TK_EQ)      : return "==";
        case (TK_PLUS)    : return "+";
        case (TK_MINUS)   : return "-";
        case (TK_MUL)     : return "*";
        case (TK_DIV)     : return "/";
        case (TK_PERCENT) : return "%";
        case (TK_LSHIFT)  : return "<<";
        case (TK_RSHIFT)  : return ">>";
        case (TK_BITAND)  : return "&";
        case (TK_BITOR)   : return "|";
        case (TK_BITXOR)  : return "^";
        case (TK_BITNOT)  : return "~";
        case (TK_QUESTION): return "?";
        case (TK_COLON)   : return ":";
        case (TK_COMMA)   : return ",";
        case (TK_HASH)    : return "#";
        case (TK_HASHHASH): return "##";
        case (TK_OTHER)   : return "other";
    }
    return "";
}

/*
Scans the next token of an #if expression starting at `cur`; `tok` is set to
its first character. A character that does not start a token is returned as
TK_OTHER, so that it is reported only if the expression parser reaches it.
*/
void get_next_token(unsigned char *&cur, unsigned char *&tok, CPPTokenType &type) {
    for (;;) {
        tok = cur;
        unsigned char *mar;
        /*!re2c
            re2c:define:YYCURSOR = cur;
            re2c:define:YYMARKER = mar;
            re2c:yyfill:enable = 0;
            re2c:define:YYCTYPE = "unsigned char";

            long_suffix = [lL] | "ll" | "LL";
            int_suffix = [uU] long_suffix? | long_suffix [uU]?;

            * { type = CPPTokenType::TK_OTHER; return; }
            end { type = CPPTokenType::TK_EOF; return; }
            newline { type = CPPTokenType::TK_EOF; return; }
            whitespace { continue; }
            "//" [^\n\x00]* { continue; }
            multi_line_comment { continue; }
            "+" { type = CPPTokenType::TK_PLUS; return; }
            "-" { type = CPPTokenType::TK_MINUS; return; }
            "*" { type = CPPTokenType::TK_MUL; return; }
            "/" { type = CPPTokenType::TK_DIV; return; }
            "%" { type = CPPTokenType::TK_PERCENT; return; }
            "<<" { type = CPPTokenType::TK_LSHIFT; return; }
            ">>" { type = CPPTokenType::TK_RSHIFT; return; }
            "&" { type = CPPTokenType::TK_BITAND; return; }
            "|" { type = CPPTokenType::TK_BITOR; return; }
            "^" { type = CPPTokenType::TK_BITXOR; return; }
            "~" { type = CPPTokenType::TK_BITNOT; return; }
            "?" { type = CPPTokenType::TK_QUESTION; return; }
            ":" { type = CPPTokenType::TK_COLON; return; }
            "," { type = CPPTokenType::TK_COMMA; return; }
            "#" { type = CPPTokenType::TK_HASH; return; }
            "##" { type = CPPTokenType::TK_HASHHASH; return; }
            ["] [^"\n\x00]* ["] { type = CPPTokenType::TK_STRING; return; }
            ['] [^'\n\x00]* ['] { type = CPPTokenType::TK_STRING; return; }
            "&&" { type = CPPTokenType::TK_AND; return; }
            "||" { type = CPPTokenType::TK_OR; return; }
            "!" { type = CPPTokenType::TK_NEG; return; }
            "(" { type = CPPTokenType::TK_LPAREN; return; }
            ")" { type = CPPTokenType::TK_RPAREN; return; }
            "<" { type = CPPTokenType::TK_LT; return; }
            ">" { type = CPPTokenType::TK_GT; return; }
            "<=" { type = CPPTokenType::TK_LTE; return; }
            ">=" { type = CPPTokenType::TK_GTE; return; }
            "/=" { type = CPPTokenType::TK_NE; return; }
            "!=" { type = CPPTokenType::TK_NE; return; }
            "==" { type = CPPTokenType::TK_EQ; return; }
            int int_suffix? {
                type = CPPTokenType::TK_INTEGER;
                return;
            }
            name {
                type = CPPTokenType::TK_NAME;
                return;
            }
        */
    }
}

namespace {

/*
A token of an #if expression. Tokens produced by a macro replacement are
located at the macro invocation in the directive.
*/
struct CPPExprToken {
    CPPTokenType type;
    std::string spelling;
    Location loc;
    // Start of the whitespace that precedes the token in the directive
    uint32_t ws_first;
    // The innermost macro whose replacement produced the token ("" if the
    // token is from the directive itself)
    std::string macro;
    // The macros that must not replace the token: the macros whose
    // replacement produced it (C11 6.10.3.4p2, a name in its own
    // replacement is "painted blue")
    std::set<std::string> hideset;
};

// Location to report for an unexpected token: from the whitespace that
// precedes it to its end, or the macro invocation that produced it
Location unexpected_loc(const CPPExprToken &t) {
    if (!t.macro.empty()) return t.loc;
    Location loc;
    loc.first = t.ws_first;
    loc.last = t.loc.last + 1;
    return loc;
}

/*
Splits the rest of the line starting at `cur` into tokens, terminated by a
TK_EOF token. A comment can continue on the following lines. `cur` is left
past the newline that ends the tokens, or at the end of the input.
*/
std::vector<CPPExprToken> lex_expression(unsigned char *string_start, unsigned char *&cur) {
    std::vector<CPPExprToken> tokens;
    for (;;) {
        CPPExprToken t;
        unsigned char *ws = cur;
        unsigned char *tok;
        get_next_token(cur, tok, t.type);
        t.spelling = token(tok, cur);
        t.ws_first = source_offset(ws - string_start);
        t.loc.first = source_offset(tok - string_start);
        t.loc.last = t.type == CPPTokenType::TK_EOF ? t.loc.first
            : source_offset(cur - 1 - string_start);
        tokens.push_back(t);
        if (t.type == CPPTokenType::TK_EOF) {
            if (*tok == '\0') cur = tok;
            return tokens;
        }
    }
}

/*
Finds the end of a directive whose rest starts at `rest`: a C comment can
continue on the following lines, which the directive then includes. As in
gfortran's traditional cpp, a quote starts a literal that ends at the
matching quote or at the end of the line (so a comment opener in it does
not start a comment); a backslash escapes the next character, so an escaped
quote does not end the literal. "//" (Fortran concatenation) is not a
comment. `cur` is left past the newline that ends the directive, or at the
end of the input, and the end of the rest (that newline) is returned. A
comment that does not end is reported, also in a skipped group (as gfortran
does). If `text` is given, the rest is appended to it, with each comment and
the blanks around it replaced by one blank and without trailing blanks.
*/
unsigned char *directive_end(unsigned char *string_start, unsigned char *rest,
        unsigned char *&cur, std::string *text) {
    auto finish = [&](unsigned char *rest_end) {
        if (text) text->erase(text->find_last_not_of(directive_blanks) + 1);
        return rest_end;
    };
    cur = rest;
    for (;;) {
        unsigned char *tok = cur;
        unsigned char *mar;
        (void)mar;
        /*!re2c
            re2c:define:YYCURSOR = cur;
            re2c:define:YYMARKER = mar;
            re2c:yyfill:enable = 0;
            re2c:define:YYCTYPE = "unsigned char";

            * { if (text) text->append(token(tok, cur)); continue; }
            end { cur = tok; return finish(cur); }
            newline { return finish(tok); }
            ["] ([^"\\\n\x00] | "\\" [^\n\x00])* ["]? {
                if (text) text->append(token(tok, cur));
                continue;
            }
            ['] ([^'\\\n\x00] | "\\" [^\n\x00])* [']? {
                if (text) text->append(token(tok, cur));
                continue;
            }
            (whitespace? multi_line_comment)+ whitespace? {
                if (text) *text += ' ';
                continue;
            }
            unterminated_multi_line_comment {
                Location loc;
                loc.first = source_offset(tok - string_start);
                loc.last = loc.first;
                throw PreprocessorError("Unterminated comment", loc);
            }
        */
    }
}

std::vector<CPPExprToken> lex_macro_body(const std::string &body) {
    std::string text = body;
    unsigned char *start = (unsigned char*)(&text[0]);
    unsigned char *cur = start;
    return lex_expression(start, cur);
}

std::vector<CPPExprToken> expand_expression(std::vector<CPPExprToken> tokens,
        const cpp_symtab &macro_definitions,
        const CPPBuiltinExpansion &builtin_expansion);

/*
Collects the arguments of the invocation of the function-like macro `m`
whose "(" is `tokens[lparen]`. Returns the index one past its ")".
*/
size_t collect_macro_arguments(const std::vector<CPPExprToken> &tokens,
        size_t lparen, const std::string &name, const CPPMacro &m,
        std::vector<std::vector<CPPExprToken>> &args) {
    size_t k = lparen + 1;
    int depth = 0;
    args.emplace_back();
    for (;; k++) {
        const CPPExprToken &t = tokens[k];
        if (t.type == CPPTokenType::TK_EOF) {
            throw PreprocessorError("Argument list is not closed with ')'",
                tokens[lparen].loc);
        } else if (t.type == CPPTokenType::TK_LPAREN) {
            depth++;
        } else if (t.type == CPPTokenType::TK_RPAREN) {
            if (depth == 0) break;
            depth--;
        } else if (t.type == CPPTokenType::TK_COMMA && depth == 0) {
            args.emplace_back();
            continue;
        }
        args.back().push_back(t);
    }
    if (m.args.empty() && args.size() == 1 && args[0].empty()) {
        args.clear();
    }
    check_macro_argument_count(name, m.args.size(), args.size(),
        tokens[lparen - 1].loc);
    return k + 1;
}

/*
The replacement list of the function-like macro `m` with its parameters
replaced by the arguments `args` (C11 6.10.3.1, 6.10.3.3): an argument is
fully macro-replaced first, unless it is an operand of "##".

An operand of "##" that has no tokens (an empty argument) is a placemarker
(C11 6.10.3.3p2-3): the other operand is kept unchanged, and two
placemarkers give a placemarker.
*/
std::vector<CPPExprToken> substitute_macro_arguments(const CPPMacro &m,
        const std::vector<std::vector<CPPExprToken>> &args,
        const cpp_symtab &macro_definitions,
        const CPPBuiltinExpansion &builtin_expansion) {
    std::vector<CPPExprToken> body = lex_macro_body(m.expansion);
    std::vector<CPPExprToken> output;
    // Whether the previous token is "##", and whether the operand before
    // it has no tokens (a placemarker)
    bool paste = false;
    bool left_empty = false;
    for (size_t k = 0; body[k].type != CPPTokenType::TK_EOF; k++) {
        const CPPExprToken &t = body[k];
        if (t.type == CPPTokenType::TK_HASHHASH && k > 0) {
            paste = true;
            continue;
        }
        std::vector<CPPExprToken> part;
        auto param = std::find(m.args.begin(), m.args.end(), t.spelling);
        if (t.type == CPPTokenType::TK_NAME && param != m.args.end()) {
            const std::vector<CPPExprToken> &arg
                = args[std::distance(m.args.begin(), param)];
            part = arg;
            if (!paste && body[k + 1].type != CPPTokenType::TK_HASHHASH) {
                part.push_back(body.back());
                part = expand_expression(part, macro_definitions,
                    builtin_expansion);
                part.pop_back();
            }
        } else {
            part.push_back(t);
        }
        bool right_empty = part.empty();
        if (paste && !left_empty && !right_empty) {
            std::vector<CPPExprToken> pasted = lex_macro_body(
                output.back().spelling + part.front().spelling);
            pasted.pop_back();
            output.pop_back();
            output.insert(output.end(), pasted.begin(), pasted.end());
            part.erase(part.begin());
        }
        left_empty = paste ? left_empty && right_empty : right_empty;
        paste = false;
        output.insert(output.end(), part.begin(), part.end());
    }
    return output;
}

/*
Replaces the macros in `tokens` (terminated by TK_EOF) as in the text of the
program (C11 6.10.1p4): the replacement of a macro is rescanned together with
the tokens that follow it (C11 6.10.3.4). The operand of `defined` is not
replaced. The remaining identifiers are left for the parser.

The name of a macro found during the rescan of its own replacement is not
replaced (C11 6.10.3.4p2). Each token carries the set of such macros (its
"hide set", as in Prosser's algorithm), so that a self-referential macro
ends up as an identifier instead of being replaced forever.
*/
std::vector<CPPExprToken> expand_expression(std::vector<CPPExprToken> tokens,
        const cpp_symtab &macro_definitions,
        const CPPBuiltinExpansion &builtin_expansion) {
    std::vector<CPPExprToken> output;
    size_t i = 0;
    while (i < tokens.size()) {
        const CPPExprToken t = tokens[i];
        if (t.type != CPPTokenType::TK_NAME) {
            output.push_back(t);
            i++;
            continue;
        }
        if (t.spelling == "defined") {
            size_t n = 1;
            if (tokens[i + 1].type == CPPTokenType::TK_NAME) {
                n = 2;
            } else if (tokens[i + 1].type == CPPTokenType::TK_LPAREN
                    && tokens[i + 2].type == CPPTokenType::TK_NAME) {
                n = 3;
            }
            output.insert(output.end(), tokens.begin() + i, tokens.begin() + i + n);
            i += n;
            continue;
        }
        auto search = macro_definitions.find(t.spelling);
        if (search == macro_definitions.end() || t.hideset.count(t.spelling) > 0
                || (search->second.function_like
                    && tokens[i + 1].type != CPPTokenType::TK_LPAREN)) {
            output.push_back(t);
            i++;
            continue;
        }
        const CPPMacro &m = search->second;
        size_t end = i + 1;
        std::vector<CPPExprToken> replacement;
        std::set<std::string> hideset = t.hideset;
        if (m.function_like) {
            std::vector<std::vector<CPPExprToken>> args;
            end = collect_macro_arguments(tokens, i + 1, t.spelling, m, args);
            replacement = substitute_macro_arguments(m, args, macro_definitions,
                builtin_expansion);
            // The macros hiding both the name and the closing ")"
            const std::set<std::string> &rparen_hideset = tokens[end - 1].hideset;
            for (auto it = hideset.begin(); it != hideset.end();) {
                if (rparen_hideset.count(*it) == 0) {
                    it = hideset.erase(it);
                } else {
                    ++it;
                }
            }
        } else if (t.spelling == "__LINE__" || t.spelling == "__FILE__") {
            replacement = lex_macro_body(builtin_expansion(t.spelling,
                t.loc.first));
            replacement.pop_back();
        } else {
            replacement = lex_macro_body(m.expansion);
            replacement.pop_back();
        }
        hideset.insert(t.spelling);
        for (auto &r : replacement) {
            r.loc = t.loc;
            r.ws_first = t.loc.first;
            if (r.macro.empty()) r.macro = t.spelling;
            r.hideset.insert(hideset.begin(), hideset.end());
        }
        tokens.erase(tokens.begin() + i, tokens.begin() + end);
        tokens.insert(tokens.begin() + i, replacement.begin(), replacement.end());
    }
    return output;
}

/*
Returns the token at `pos` and moves past it, but never past TK_EOF.
*/
const CPPExprToken &next_token(const std::vector<CPPExprToken> &tokens, size_t &pos) {
    const CPPExprToken &t = tokens[pos];
    if (t.type == CPPTokenType::TK_OTHER) {
        throw PreprocessorError("Unknown token '" + t.spelling + "'", t.loc);
    }
    if (t.type != CPPTokenType::TK_EOF) pos++;
    return t;
}

void accept(const std::vector<CPPExprToken> &tokens, size_t &pos, CPPTokenType type_expected) {
    const CPPExprToken &t = next_token(tokens, pos);
    if (t.type != type_expected) {
        throw PreprocessorError("Unexpected token '" + token_type_to_string(t.type) + "', expected '" + token_type_to_string(type_expected) + "'", unexpected_loc(t));
    }
}

std::string accept_name(const std::vector<CPPExprToken> &tokens, size_t &pos) {
    const CPPExprToken &t = next_token(tokens, pos);
    if (t.type != CPPTokenType::TK_NAME) {
        throw PreprocessorError("Unexpected token '" + token_type_to_string(t.type) + "', expected '" + token_type_to_string(TK_NAME) + "'", unexpected_loc(t));
    }
    return t.spelling;
}

/*
The value of an #if expression or operand: an intmax_t, or a uintmax_t if
`is_unsigned` (C11 6.10.1p4). `bits` holds the two's complement bits of
either, so the arithmetic is done in uintmax_t, where an overflow wraps
around as in cpp instead of being undefined behavior.
*/
struct CPPValue {
    uintmax_t bits;
    bool is_unsigned;

    intmax_t as_signed() const { return static_cast<intmax_t>(bits); }
    bool is_negative() const { return !is_unsigned && as_signed() < 0; }
};

CPPValue signed_value(intmax_t value) {
    return {static_cast<uintmax_t>(value), false};
}

CPPValue parse_bexpr(const std::vector<CPPExprToken> &tokens, size_t &pos, const cpp_symtab &macro_definitions, bool evaluate);
CPPValue parse_factor(const std::vector<CPPExprToken> &tokens, size_t &pos, const cpp_symtab &macro_definitions, bool evaluate);

/*
The binary operators of an #if expression, from the loosest to the tightest
binding (C11 6.5). All of them are left-associative. Returns 0 for a token
that is not a binary operator.
*/
int binary_op_precedence(CPPTokenType type) {
    switch (type) {
        case (TK_OR)      : return 1;
        case (TK_AND)     : return 2;
        case (TK_BITOR)   : return 3;
        case (TK_BITXOR)  : return 4;
        case (TK_BITAND)  : return 5;
        case (TK_EQ)      :
        case (TK_NE)      : return 6;
        case (TK_LT)      :
        case (TK_GT)      :
        case (TK_LTE)     :
        case (TK_GTE)     : return 7;
        case (TK_LSHIFT)  :
        case (TK_RSHIFT)  : return 8;
        case (TK_PLUS)    :
        case (TK_MINUS)   : return 9;
        case (TK_MUL)     :
        case (TK_DIV)     :
        case (TK_PERCENT) : return 10;
        default           : return 0;
    }
}

constexpr uintmax_t intmax_bits = std::numeric_limits<uintmax_t>::digits;

/*
Shifts `value` left (`left`) or right by `count` bits as cpp does: a negative
count shifts the other way, a shift by the width of intmax_t or more gives 0
(or -1 for a negative value shifted right), and a right shift of a negative
value fills it with ones. A left shift wraps around.
*/
uintmax_t shift(const CPPValue &value, const CPPValue &count, bool left) {
    uintmax_t n = count.bits;
    if (count.is_negative()) {
        left = !left;
        n = 0 - n;
    }
    if (n >= intmax_bits) {
        return !left && value.is_negative() ? ~uintmax_t(0) : 0;
    }
    if (left) return value.bits << n;
    return value.is_negative() ? ~(~value.bits >> n) : value.bits >> n;
}

/*
Whether the result of a binary operator is unsigned: by the usual arithmetic
conversions (C11 6.3.1.8) if either operand is, except that a shift has the
type of its left operand and the logical, equality and relational operators
give a signed int.
*/
bool binary_op_is_unsigned(CPPTokenType type, const CPPValue &lhs, const CPPValue &rhs) {
    switch (type) {
        case (TK_OR)      :
        case (TK_AND)     :
        case (TK_EQ)      :
        case (TK_NE)      :
        case (TK_LT)      :
        case (TK_GT)      :
        case (TK_LTE)     :
        case (TK_GTE)     : return false;
        case (TK_LSHIFT)  :
        case (TK_RSHIFT)  : return lhs.is_unsigned;
        default           : return lhs.is_unsigned || rhs.is_unsigned;
    }
}

/*
Applies the binary operator `op` in intmax_t, or in uintmax_t if an operand
is unsigned (C11 6.10.1p4). A division by zero is an error; dividing the
most negative intmax_t by -1 wraps around, as in cpp.
*/
CPPValue apply_binary_op(const CPPExprToken &op, const CPPValue &lhs, const CPPValue &rhs) {
    CPPTokenType type = op.type;
    if ((type == CPPTokenType::TK_DIV || type == CPPTokenType::TK_PERCENT)
            && rhs.bits == 0) {
        throw PreprocessorError("division by zero in #if", op.loc);
    }
    bool is_unsigned = binary_op_is_unsigned(type, lhs, rhs);
    bool compare_unsigned = lhs.is_unsigned || rhs.is_unsigned;
    uintmax_t a = lhs.bits, b = rhs.bits;
    intmax_t sa = lhs.as_signed(), sb = rhs.as_signed();
    uintmax_t bits;
    switch (type) {
        case (TK_OR)      : bits = a || b; break;
        case (TK_AND)     : bits = a && b; break;
        case (TK_BITOR)   : bits = a | b; break;
        case (TK_BITXOR)  : bits = a ^ b; break;
        case (TK_BITAND)  : bits = a & b; break;
        case (TK_EQ)      : bits = a == b; break;
        case (TK_NE)      : bits = a != b; break;
        case (TK_LT)      : bits = compare_unsigned ? a < b : sa < sb; break;
        case (TK_GT)      : bits = compare_unsigned ? a > b : sa > sb; break;
        case (TK_LTE)     : bits = compare_unsigned ? a <= b : sa <= sb; break;
        case (TK_GTE)     : bits = compare_unsigned ? a >= b : sa >= sb; break;
        case (TK_LSHIFT)  : bits = shift(lhs, rhs, true); break;
        case (TK_RSHIFT)  : bits = shift(lhs, rhs, false); break;
        case (TK_PLUS)    : bits = a + b; break;
        case (TK_MINUS)   : bits = a - b; break;
        case (TK_MUL)     : bits = a * b; break;
        case (TK_DIV)     : {
            bits = is_unsigned ? a / b : sb == -1 ? 0 - a : sa / sb;
            break;
        }
        case (TK_PERCENT) : {
            bits = is_unsigned ? a % b : sb == -1 ? 0 : sa % sb;
            break;
        }
        default           : {
            LCOMPILERS_ASSERT(false);
            bits = 0;
        }
    }
    return {bits, is_unsigned};
}

/*
binary(p)
    = factor (op binary(precedence(op) + 1))*
      where each op has precedence(op) >= p

Precedence climbing: parses the longest expression whose binary operators
all bind at least as tightly as `min_precedence`, leaving `cur` at the first
token that is not part of it.

An operand that is not evaluated (`evaluate` is false) is only parsed: its
operators are not applied and its value is not used, but its signedness is
still determined. The right operand of `&&` and
`||` is not evaluated when the left one decides the result (C11 6.5.13,
6.5.14).
*/
CPPValue parse_binary(const std::vector<CPPExprToken> &tokens, size_t &pos, const cpp_symtab &macro_definitions, int min_precedence, bool evaluate) {
    CPPValue lhs = parse_factor(tokens, pos, macro_definitions, evaluate);
    for (;;) {
        size_t old_pos = pos;
        const CPPExprToken &op = next_token(tokens, pos);
        CPPTokenType type = op.type;
        int precedence = binary_op_precedence(type);
        if (precedence == 0 || precedence < min_precedence) {
            pos = old_pos; // Revert the last token, as we will not consume it
            return lhs;
        }
        bool evaluate_rhs = evaluate;
        if (type == CPPTokenType::TK_AND) {
            evaluate_rhs = evaluate && lhs.bits != 0;
        } else if (type == CPPTokenType::TK_OR) {
            evaluate_rhs = evaluate && lhs.bits == 0;
        }
        CPPValue rhs = parse_binary(tokens, pos, macro_definitions, precedence + 1, evaluate_rhs);
        lhs = evaluate ? apply_binary_op(op, lhs, rhs)
            : CPPValue{0, binary_op_is_unsigned(type, lhs, rhs)};
    }
}

/*
conditional
    = binary(1) ("?" b-expr ":" conditional)?

Right-associative; only the selected operand is evaluated (C11 6.5.15). The
result is unsigned if either the second or the third operand is.
*/
CPPValue parse_conditional(const std::vector<CPPExprToken> &tokens, size_t &pos, const cpp_symtab &macro_definitions, bool evaluate) {
    CPPValue condition = parse_binary(tokens, pos, macro_definitions, 1, evaluate);
    size_t old_pos = pos;
    if (next_token(tokens, pos).type != CPPTokenType::TK_QUESTION) {
        pos = old_pos; // Revert the last token, as we will not consume it
        return condition;
    }
    CPPValue if_true = parse_bexpr(tokens, pos, macro_definitions, evaluate && condition.bits != 0);
    accept(tokens, pos, CPPTokenType::TK_COLON);
    CPPValue if_false = parse_conditional(tokens, pos, macro_definitions, evaluate && condition.bits == 0);
    return {condition.bits != 0 ? if_true.bits : if_false.bits,
        if_true.is_unsigned || if_false.is_unsigned};
}

/*
b-expr
    = conditional ("," conditional)*

The value of the comma operator is its right operand (C11 6.5.17).
*/
CPPValue parse_bexpr(const std::vector<CPPExprToken> &tokens, size_t &pos, const cpp_symtab &macro_definitions, bool evaluate) {
    CPPValue value = parse_conditional(tokens, pos, macro_definitions, evaluate);
    for (;;) {
        size_t old_pos = pos;
        if (next_token(tokens, pos).type != CPPTokenType::TK_COMMA) {
            pos = old_pos; // Revert the last token, as we will not consume it
            return value;
        }
        value = parse_conditional(tokens, pos, macro_definitions, evaluate);
    }
}

/*
Returns the value of the integer constant `t` (C11 6.4.4.1): decimal, octal
(a leading `0`), or hexadecimal (`0x`), binary (`0b`) or octal (`0o`) with
optional `_` digit separators, followed by an optional suffix (`u`, `l`,
`ll`, ...). It is unsigned if it has a `u` suffix or does not fit in
intmax_t (as in cpp).
*/
CPPValue integer_constant_value(const CPPExprToken &t) {
    const std::string &s = t.spelling;
    size_t i = 0;
    unsigned base = 10;
    char prefix = s.size() > 2 && s[0] == '0' ? tolower(s[1]) : 0;
    if (prefix == 'x' || prefix == 'o' || prefix == 'b') {
        base = prefix == 'x' ? 16 : prefix == 'o' ? 8 : 2;
        i = 2;
    } else if (s[0] == '0') {
        base = 8;
    }
    uintmax_t value = 0;
    for (; i < s.size() && (isxdigit(s[i]) || s[i] == '_'); i++) {
        if (s[i] == '_') continue;
        unsigned digit = isdigit(s[i]) ? s[i] - '0' : tolower(s[i]) - 'a' + 10;
        if (digit >= base) {
            throw PreprocessorError(std::string("invalid digit '") + s[i]
                + "' in octal constant", t.loc);
        }
        if (value > (std::numeric_limits<uintmax_t>::max() - digit) / base) {
            throw PreprocessorError(
                "integer constant is too large for its type", t.loc);
        }
        value = value * base + digit;
    }
    bool is_unsigned = value > static_cast<uintmax_t>(std::numeric_limits<intmax_t>::max())
        || s.find_first_of("uU", i) != std::string::npos;
    return {value, is_unsigned};
}

/*
Reports the token `t`, found at `tokens[start]` where an operand was
expected, with GCC's messages.
*/
[[noreturn]] void missing_operand_error(const std::vector<CPPExprToken> &tokens,
        size_t start, const CPPExprToken &t, const Location &loc) {
    bool is_operator = binary_op_precedence(t.type) > 0
        || t.type == CPPTokenType::TK_QUESTION
        || t.type == CPPTokenType::TK_COLON
        || t.type == CPPTokenType::TK_COMMA;
    if (t.type != CPPTokenType::TK_EOF && t.type != CPPTokenType::TK_RPAREN
            && !is_operator) {
        throw PreprocessorError("token '" + t.spelling
            + "' is not valid in preprocessor expressions", loc);
    }
    if (start == 0 || tokens[start - 1].type == CPPTokenType::TK_LPAREN) {
        if (t.type == CPPTokenType::TK_RPAREN) {
            throw PreprocessorError(start == 0 ? "missing '(' in expression"
                : "missing expression between '(' and ')'", loc);
        } else if (t.type == CPPTokenType::TK_EOF) {
            throw PreprocessorError("missing ')' in expression", loc);
        }
        throw PreprocessorError("operator '" + t.spelling
            + "' has no left operand", loc);
    }
    throw PreprocessorError("operator '" + tokens[start - 1].spelling
        + "' has no right operand", loc);
}

/*
factor
    = TK_INTEGER
    | "defined(" TK_NAME ")"
    | "defined" TK_NAME
    | TK_NAME
    | (-,+,!,~) factor
    | "(" b-expr ")"

Macros have already been replaced, so a name is an identifier that is not a
macro and evaluates to 0.
*/
CPPValue parse_factor(const std::vector<CPPExprToken> &tokens, size_t &pos, const cpp_symtab &macro_definitions, bool evaluate) {
    size_t start = pos;
    const CPPExprToken &t = next_token(tokens, pos);
    if (t.type == CPPTokenType::TK_NAME && t.spelling == "defined") {
        std::string macro_name;
        const CPPExprToken &operand = next_token(tokens, pos);
        if (operand.type == CPPTokenType::TK_LPAREN) {
            macro_name = accept_name(tokens, pos);
            accept(tokens, pos, CPPTokenType::TK_RPAREN);
        } else if (operand.type == CPPTokenType::TK_NAME) {
            macro_name = operand.spelling;
        } else {
            Location loc;
            loc.first = t.macro.empty() ? t.ws_first : t.loc.first;
            loc.last = loc.first;
            throw PreprocessorError("Unexpected token "
                + token_type_to_string(operand.type)
                + ", expected '(' or 'name'", loc);
        }
        return signed_value(macro_definitions.find(macro_name) != macro_definitions.end());
    } else if (t.type == CPPTokenType::TK_NAME) {
        return signed_value(0);
    } else if (t.type == CPPTokenType::TK_INTEGER) {
        return integer_constant_value(t);
    } else if (t.type == CPPTokenType::TK_MINUS) {
        CPPValue result = parse_factor(tokens, pos, macro_definitions, evaluate);
        return {0 - result.bits, result.is_unsigned};
    } else if (t.type == CPPTokenType::TK_PLUS) {
        return parse_factor(tokens, pos, macro_definitions, evaluate);
    } else if (t.type == CPPTokenType::TK_NEG) {
        CPPValue result = parse_factor(tokens, pos, macro_definitions, evaluate);
        return signed_value(result.bits == 0);
    } else if (t.type == CPPTokenType::TK_BITNOT) {
        CPPValue result = parse_factor(tokens, pos, macro_definitions, evaluate);
        return {~result.bits, result.is_unsigned};
    } else if (t.type == CPPTokenType::TK_LPAREN) {
        CPPValue result = parse_bexpr(tokens, pos, macro_definitions, evaluate);
        accept(tokens, pos, CPPTokenType::TK_RPAREN);
        return result;

    // This is the only place where we can get unexpected tokens. Let us
    // handle them here:
    } else if (t.type == CPPTokenType::TK_EOF) {
        // EOF means the expression is not complete. If it ends with a macro
        // replacement, report the macro.
        Location loc;
        loc.first = t.ws_first;
        loc.last = loc.first;
        if (pos > 0 && !tokens[pos - 1].macro.empty()) {
            loc = tokens[pos - 1].loc;
        }
        missing_operand_error(tokens, start, t, loc);
    } else {
        missing_operand_error(tokens, start, t, unexpected_loc(t));
    }
}

/*
Evaluates the controlling expression of #if or #elif that starts at `cur`
and extends to the end of the line, which must contain nothing else. Returns
whether it is true (nonzero). `cur` is left past the end of the line, which
is a following line if a comment continues there. `directive` ("#if" or
"#elif") is used in the error for an empty expression.
*/
bool evaluate_expression(unsigned char *string_start, unsigned char *&cur,
        const cpp_symtab &macro_definitions, const std::string &directive,
        const CPPBuiltinExpansion &builtin_expansion) {
    // Report a comment that does not end, as in a skipped group, before the
    // expression lexer splits its "/*" into operators
    unsigned char *directive_cur;
    directive_end(string_start, cur, directive_cur);
    std::vector<CPPExprToken> tokens = expand_expression(
        lex_expression(string_start, cur), macro_definitions,
        builtin_expansion);
    if (tokens[0].type == CPPTokenType::TK_EOF) {
        Location loc;
        loc.first = tokens[0].ws_first;
        loc.last = loc.first;
        throw PreprocessorError(directive + " with no expression", loc);
    }
    size_t pos = 0;
    CPPValue value = parse_bexpr(tokens, pos, macro_definitions, true);
    const CPPExprToken &t = next_token(tokens, pos);
    if (t.type == CPPTokenType::TK_RPAREN) {
        throw PreprocessorError("missing '(' in expression", t.loc);
    } else if (t.type == CPPTokenType::TK_COLON) {
        throw PreprocessorError("':' without preceding '?'", t.loc);
    } else if (t.type != CPPTokenType::TK_EOF) {
        throw PreprocessorError("missing binary operator before token '"
            + t.spelling + "'", t.loc);
    }
    return value.bits != 0;
}

}

} // namespace LCompilers::LFortran
