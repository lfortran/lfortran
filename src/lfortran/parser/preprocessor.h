#ifndef LFORTRAN_SRC_PARSER_PREPROCESSOR_H
#define LFORTRAN_SRC_PARSER_PREPROCESSOR_H

#include <set>

#include <libasr/exception.h>
#include <lfortran/utils.h>
#include <lfortran/parser/parser.h>
#include <lfortran/parser/source_offset.h>

namespace LCompilers::LFortran {

struct CPPMacro {
    /*
        Is the macro function-like.

        true:  #define f(a,b,c) a+b+c
        false: #define f something
    */
    bool function_like=false;
    std::vector<std::string> args; // Only used if function_like == true
    std::string expansion;
};

typedef std::map<std::string, CPPMacro> cpp_symtab;

enum class CPPTokenMode {
    Fortran,
    LineControl
};

// Offsets and lengths of the tokens in expanded macro text that rescanning
// copies unchanged: generated C string tokens and the names of macros that
// must not be replaced again (C11 6.10.3.4p2).
using CPPStringTokens = std::map<size_t, size_t>;

// Parses `text`, the operands of a `#line` directive (`marker` false) or of
// a line marker `#` (`marker` true), into the line number `line` and the
// file name `filename`, which is left unchanged if `text` has none. Returns
// false if `text` is not a valid line control.
bool parse_line_control(const std::string &text, bool marker,
        uint32_t &line, std::string &filename);

// The size of the UTF-8 byte order mark (EF BB BF) that starts `text`, or 0
// when `text` does not start with one
inline size_t utf8_bom_size(const std::string &text) {
    return text.compare(0, 3, "\xEF\xBB\xBF") == 0 ? 3 : 0;
}

class CPreprocessor
{
public:
    CompilerOptions &compiler_options;
    cpp_symtab macro_definitions;
    CPreprocessor(CompilerOptions &compiler_options);
    std::string token(unsigned char *tok, unsigned char* cur) const;
    // `macro_expansion` is true when `input` is a macro expansion or a macro
    // argument rather than source lines (no fixed-form comment lines there)
    Result<std::string> run(const std::string &input, LocationManager &lm,
        cpp_symtab &macro_definitions, diag::Diagnostics &diagnostics,
        bool macro_expansion=false,
        const std::string *logical_filename=nullptr,
        CPPTokenMode token_mode=CPPTokenMode::Fortran) const;

    // Return the current token's location
    void token_loc(Location &loc, unsigned char *tok, unsigned char* cur,
            unsigned char *string_start) const
    {
        loc.first = source_offset(tok-string_start);
        loc.last = source_offset(cur-string_start-1);
    }

private:
    // The errors in the `-D` and `-U` options, which `run` reports
    std::vector<std::string> define_errors;

    // Preprocess `input` in which backslash-newline sequences have already
    // been spliced (called by `run`). `newlines` are the positions in `input`
    // that end the original lines (if nullptr, the newlines of `input`).
    // In a macro-expansion context, explicit `newlines` describe a source
    // fragment starting at `current_line`, rather than a replacement body.
    // `string_tokens`, when supplied, maps input spans and is replaced with
    // output spans, keeping generated C strings and macro names that are not
    // replaced again opaque to Fortran rescanning.
    // `hideset`, when supplied, holds the macros whose replacement `input` is
    // being rescanned for: their names are not replaced (C11 6.10.3.4p2).
    // `open_name`, when supplied, is set to the output offset of a
    // function-like macro name that ends `input` (followed only by blanks)
    // and so may still take its arguments from the text after `input`, or
    // to `std::string::npos` if there is none. The name may also be followed
    // by an argument list that is not closed before the end of `input`: it
    // is then output unreplaced, to be completed by the text after `input`.
    // Without `open_name`, such an argument list is an error.
    Result<std::string> run_spliced(const std::string &input,
        LocationManager &lm, cpp_symtab &macro_definitions,
        diag::Diagnostics &diagnostics, bool macro_expansion,
        const std::vector<uint32_t> *newlines,
        const std::string &filename, CPPTokenMode token_mode,
        CPPStringTokens *string_tokens=nullptr,
        const std::set<std::string> *hideset=nullptr,
        size_t *open_name=nullptr) const;
};

std::string function_like_macro_expansion(
            std::vector<std::string> &def_args,
            std::string &expansion,
            std::vector<std::string> &call_args,
            std::vector<std::string> &expanded_args,
            CPPTokenMode token_mode=CPPTokenMode::Fortran,
            const std::vector<CPPStringTokens> *argument_tokens=nullptr,
            const std::vector<CPPStringTokens> *expanded_tokens=nullptr,
            CPPStringTokens *string_tokens=nullptr);

} // namespace LCompilers::LFortran

#endif // LFORTRAN_SRC_PARSER_PREPROCESSOR_H
