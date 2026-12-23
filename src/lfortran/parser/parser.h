#ifndef LFORTRAN_PARSER_PARSER_H
#define LFORTRAN_PARSER_PARSER_H

#include <filesystem>

#include <libasr/utils.h>
#include <libasr/containers.h>
#include <libasr/diagnostics.h>
#include <lfortran/parser/tokenizer.h>
#include <lfortran/parser/fixedform_tokenizer.h>


namespace LCompilers::LFortran {

class Parser
{
public:
    std::string inp;

public:
    diag::Diagnostics &diag;
    Allocator &m_a;
    Tokenizer m_tokenizer;
    FixedFormTokenizer f_tokenizer;
    Vec<AST::ast_t*> result;
    bool fixed_form;
    bool continue_compilation;

    Parser(Allocator &al, diag::Diagnostics &diagnostics, const bool &fixed_form=false,
        const bool &continue_compilation=false, const bool &openmp=false,
        const bool &c_preprocessor=false)
            : diag{diagnostics}, m_a{al}, fixed_form{fixed_form},
            continue_compilation(continue_compilation) {
        m_tokenizer.openmp_enabled = openmp;
        m_tokenizer.c_preprocessor = c_preprocessor;
        f_tokenizer.openmp_enabled = openmp;
        result.reserve(al, 32);
    }

    bool parse(const std::string &input);
    void handle_yyerror(const Location &loc, const std::string &msg);
};

// Parses Fortran code to AST
// `loc_offset` is added to every location the parse produces. Interactive
// mode gives each cell a range of its own that way; everything else parses a
// whole file and leaves it at 0.
Result<AST::TranslationUnit_t*> parse(Allocator &al,
    const std::string &s,
    diag::Diagnostics &diagnostics,
    const CompilerOptions &co,
    uint32_t loc_offset=0);

// The parser represents an implicit main program's terminator as a Name.
bool is_program_end(const AST::Name_t *name);

// Tokenizes the `input` and return a list of tokens
Result<std::vector<int>> tokens(Allocator &al, const std::string &input,
        diag::Diagnostics &diagnostics,
        std::vector<YYSTYPE> *stypes,
        std::vector<Location> *locations,
        bool fixed_form,
        bool continue_compilation = false,
        bool c_preprocessor = false,
        bool openmp = false);

// Converts token number to text
std::string token2text(const int token);

// Moves the locations of the diagnostics from `first` on by `offset`
void shift_diagnostics(diag::Diagnostics &diagnostics, size_t first,
        uint32_t offset);

// Returns the length of a fixed-form OpenMP sentinel at column 1 (`pos`):
// 6 for a directive sentinel (`!$omp`, `c$omp`, `*$omp`, case-insensitive)
// plus its column-6 character, 2 for a conditional compilation sentinel
// (`!$`, `c$`, `*$`) followed by valid fixed-form columns 3-6, or 0 otherwise.
size_t fixed_form_omp_sentinel_len(const unsigned char *pos);

// With `openmp`, OpenMP conditional compilation lines (`!$` in free form;
// `!$`, `c$`, `*$` in fixed form) are compiled, and fixed-form OpenMP
// directives (`!$omp`, `c$omp`, `*$omp`) are preserved and joined across
// continuations.
// `c_preprocessor` (`--cpp` was given) selects the warning for an ignored
// directive line, also in a file read by Fortran INCLUDE, which the C
// preprocessor does not read. In fixed form, text after column
// `fixed_form_line_length` is ignored; 0 means the whole line is used.
Result<std::string> prescan(const std::string &s, LocationManager &lm,
        bool fixed_form, int fixed_form_line_length, bool openmp,
        bool c_preprocessor, std::vector<std::filesystem::path> &include_dirs,
        diag::Diagnostics &diagnostics);

} // namespace LCompilers::LFortran

#endif
