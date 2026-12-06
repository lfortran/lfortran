#ifndef LFORTRAN_SRC_PARSER_PREPROCESSOR_INTERNAL_H
#define LFORTRAN_SRC_PARSER_PREPROCESSOR_INTERNAL_H

#include <cstdint>
#include <cstring>
#include <functional>
#include <set>
#include <string>
#include <vector>

#include <lfortran/parser/preprocessor.h>

namespace LCompilers::LFortran::cpp_detail {

// Internal exception used only inside the preprocessor.
class PreprocessorError {
public:
    diag::Diagnostic d;
    bool in_replacement = false;

    PreprocessorError(const std::string &msg, const Location &loc,
            bool in_replacement = false)
        : d{diag::Diagnostic(msg, diag::Level::Error, diag::Stage::CPreprocessor, {
            diag::Label("", {loc})
        })}, in_replacement(in_replacement)
    { }

    explicit PreprocessorError(const diag::Diagnostic &d,
            bool in_replacement = false)
        : d{d}, in_replacement(in_replacement) { }
};

inline std::string slice(const unsigned char *tok, const unsigned char *cur) {
    return std::string(reinterpret_cast<const char *>(tok), cur - tok);
}

// Single source of truth for horizontal whitespace in directives and macros.
constexpr const char *directive_blanks = " \t\v\f\r";

inline bool is_directive_blank(unsigned char c) {
    return c != '\0' && std::strchr(directive_blanks, c) != nullptr;
}

inline void skip_blanks(const unsigned char *&cur) {
    while (is_directive_blank(*cur)) cur++;
}

inline const unsigned char *trim_trailing_blanks(const unsigned char *start,
        const unsigned char *end) {
    while (end > start && is_directive_blank(end[-1])) end--;
    return end;
}

// Skips horizontal blanks and /* */ comments at `cur`. Returns the start of an
// unterminated comment (`cur` is then at `\0`), or nullptr.
const unsigned char *skip_directive_space(const unsigned char *&cur);

// Returns the end of the identifier starting at `name`, or `name` if none.
const unsigned char *identifier_end(const unsigned char *name);

// Scans to the end of a directive whose rest starts at `rest` (handling
// multiline /* */ comments and single-line quoted literals). Leaves `cur` past
// the terminating `\n` (or at `\0`) and returns the pointer to that `\n` or `\0`.
// Reports unterminated /* */ comments even in skipped groups.
// If `text` is non-null, appends the rest with comments collapsed to a single
// space and trailing blanks trimmed.
const unsigned char *directive_end(const unsigned char *string_start,
        const unsigned char *rest, const unsigned char *&cur,
        std::string *text = nullptr);

[[noreturn]] void macro_name_error(const unsigned char *string_start,
        const unsigned char *name, const std::string &directive);

// ---------------------------------------------------------------------------
// Phase 2: Backslash-newline line splicing (preprocessor_splice.cpp)
// ---------------------------------------------------------------------------

// Piecewise linear map from offsets in spliced text to offsets in original text.
struct SpliceMap {
    std::vector<uint32_t> spliced{0};
    std::vector<uint32_t> orig{0};
    // Positions in spliced text ending the original physical lines.
    std::vector<uint32_t> newlines;

    void add(size_t spliced_pos, size_t orig_pos);
    size_t piece(uint32_t pos) const;
    uint32_t map(uint32_t pos) const;
};

bool splice_lines(const std::string &input, std::string &out, SpliceMap &splices);
void unsplice_location(Location &loc, const SpliceMap &splices);
void unsplice_file_locations(LocationManager &lm, const std::string &input,
        const SpliceMap &splices, size_t n_newlines0, size_t n_starts,
        size_t n_intervals);

// ---------------------------------------------------------------------------
// Line control parsing & formatting (preprocessor_line.cpp)
// ---------------------------------------------------------------------------

std::string quote_line_filename(const std::string &filename);
bool consume_line_control_token(std::string &text,
        const unsigned char *string_start, const unsigned char *&cur);

// ---------------------------------------------------------------------------
// Unified preprocessing tokens & lexer (preprocessor_tokens.cpp)
// ---------------------------------------------------------------------------

enum class PPTokenMode {
    Fortran,      // Fortran quotes ('' / ""), preserves whitespace & newlines, strips /* */
    LineControl,  // C quotes (\ escapes), preserves whitespace, /* */ -> single space
    Expr          // C #if expression: skips whitespace & // & /* */, lexes operators & ints
};

enum class PPTokenKind {
    Eof,
    Name,
    Integer,
    String,
    Space,
    Newline,
    LParen,
    RParen,
    Comma,
    Hash,
    HashHash,
    // #if expression operators:
    And, Or, Neg,
    Lt, Gt, Lte, Gte, Ne, Eq,
    Plus, Minus, Mul, Div, Percent,
    LShift, RShift,
    BitAnd, BitOr, BitXor, BitNot,
    Question, Colon,
    Other
};

std::string token_kind_to_string(PPTokenKind kind);

struct PPToken {
    PPTokenKind kind = PPTokenKind::Eof;
    std::string text;
    Location loc;
    // Start of whitespace preceding this token (used for #if diagnostics)
    uint32_t ws_first = 0;
    // Innermost macro whose replacement produced this token ("" if from source)
    std::string macro;
    // Macros that must not replace this token (Prosser's hideset, C11 6.10.3.4p2)
    std::set<std::string> hideset;
    // True for macro-generated C strings (__FILE__, #arg) so they never merge
    // with adjacent Fortran quotes.
    bool opaque = false;
};

// Lex the next token starting at `cur` in `mode`.
PPToken lex_next_pp_token(const unsigned char *string_start,
        const unsigned char *&cur, PPTokenMode mode);

// Lex the entire NUL-terminated buffer `[start, ...)` (stopping at `\0`, or at
// `\n` in Expr mode) into tokens terminated by `PPTokenKind::Eof`.
std::vector<PPToken> lex_pp_tokens(const unsigned char *string_start,
        const unsigned char *&cur, PPTokenMode mode);

// Convenience overload for a std::string buffer (does not include trailing Eof
// when `include_eof` is false).
std::vector<PPToken> lex_pp_string(const std::string &text, PPTokenMode mode,
        bool include_eof = false);

// Serialize tokens back to text.
std::string tokens_to_string(const std::vector<PPToken> &tokens);

// ---------------------------------------------------------------------------
// Unified token-based macro expander (preprocessor_macro.cpp)
// ---------------------------------------------------------------------------

// Returns the replacement of `__LINE__` or `__FILE__` at a source offset.
using CPPBuiltinExpansion = std::function<std::string(const std::string &,
        uint32_t)>;

// Optional callback for pull-based expansion from source text:
// - `for_arg` is false when peeking for `(` after a function-like macro name
//   (a `#` directive line stops the search and returns Eof without consuming).
// - `for_arg` is true when collecting tokens inside `(...)` (processes active
//   directives, tracks line numbers for `__LINE__`, and consumes from source).
// - `peek_only`: when `for_arg` is false, the puller may advance speculatively
//   or buffer; returning Eof means no more tokens are available from source.
struct SourceTokenPuller {
    // Pull the next token from the source stream.
    // `inside_args` is true when collecting arguments inside `(...)`.
    std::function<PPToken(bool inside_args)> pull;
    // Push back a token that was pulled while peeking for `(` and wasn't `(`.
    std::function<void(PPToken)> push_back;
    // Returns the logical line number at the closing `)` (or current position).
    std::function<uint32_t()> current_logical_line;
    // Returns the logical filename.
    std::function<std::string()> current_logical_filename;
};

void check_macro_argument_count(const std::string &macro_name,
        size_t n_params, size_t n_args, const Location &loc);

// Expand macros in `tokens` using Prosser's algorithm.
// - In `Expr` mode: preserves `defined` operands untouched, attaches macro/loc
//   metadata for `#if` diagnostics, and expects `tokens` to end with `Eof`.
// - In `LineControl` mode: expands `#line` / computed `#include` operands.
// - In `Fortran` mode: expands a top-level macro invocation (optionally pulling
//   additional tokens from `puller` if a replacement ends with a function-like
//   macro name or unclosed argument list). `join_free_form_args` joins bare
//   newlines in free-form macro arguments into spaces (C11 6.10.3p10).
std::vector<PPToken> expand_pp_tokens(
        std::vector<PPToken> tokens,
        const cpp_symtab &macro_definitions,
        PPTokenMode mode,
        const CPPBuiltinExpansion &builtin_expansion,
        bool join_free_form_args = false,
        const SourceTokenPuller *puller = nullptr,
        const std::set<std::string> *extra_hideset = nullptr);

// ---------------------------------------------------------------------------
// #if / #elif expression evaluator (preprocessor_expr.cpp)
// ---------------------------------------------------------------------------

bool evaluate_expression(const unsigned char *string_start,
        const unsigned char *&cur,
        const cpp_symtab &macro_definitions,
        const std::string &directive,
        const CPPBuiltinExpansion &builtin_expansion);

} // namespace LCompilers::LFortran::cpp_detail

#endif // LFORTRAN_SRC_PARSER_PREPROCESSOR_INTERNAL_H
