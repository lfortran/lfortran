#ifndef LFORTRAN_SRC_PARSER_PREPROCESSOR_H
#define LFORTRAN_SRC_PARSER_PREPROCESSOR_H

#include <map>
#include <string>
#include <vector>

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
    bool function_like = false;
    std::vector<std::string> args; // Only used if function_like == true
    std::string expansion;
};

typedef std::map<std::string, CPPMacro> cpp_symtab;

// Parses `text`, the operands of a `#line` directive (`marker` false) or of
// a line marker `#` (`marker` true), into the line number `line` and the
// file name `filename`, which is left unchanged if `text` has none. Returns
// false if `text` is not a valid line control.
bool parse_line_control(const std::string &text, bool marker,
        uint32_t &line, std::string &filename);

// Records the line directives of the original code `s` of the file `fl` (see
// `FileLocations::line_directives`), which the C preprocessor did not read:
// the line markers and `#line` lines that start in column 1. The first line
// starts after a UTF-8 byte order mark (EF BB BF), like in the tokenizer.
void record_line_directives(const std::string &s,
        LocationManager::FileLocations &fl);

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

    Result<std::string> run(const std::string &input, LocationManager &lm,
        cpp_symtab &macro_definitions, diag::Diagnostics &diagnostics,
        const std::string *logical_filename=nullptr) const;

    Result<std::string> run(const std::string &input, LocationManager &lm,
        diag::Diagnostics &diagnostics,
        const std::string *logical_filename=nullptr) {
        return run(input, lm, macro_definitions, diagnostics, logical_filename);
    }

private:
    // The errors in the `-D` and `-U` options, which `run` reports
    std::vector<std::string> define_errors;

    // Preprocess `input` in which backslash-newline sequences have already
    // been spliced (called by `run`). `newlines` are the positions in `input`
    // that end the original lines (if nullptr, the newlines of `input`).
    Result<std::string> run_spliced(const std::string &input,
        LocationManager &lm, cpp_symtab &macro_definitions,
        diag::Diagnostics &diagnostics,
        const std::vector<uint32_t> *newlines,
        const std::string &filename) const;
};

} // namespace LCompilers::LFortran

#endif // LFORTRAN_SRC_PARSER_PREPROCESSOR_H
