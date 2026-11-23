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
        bool c_preprocessor = false);

// Converts token number to text
std::string token2text(const int token);

// Moves the locations of the diagnostics from `first` on by `offset`
void shift_diagnostics(diag::Diagnostics &diagnostics, size_t first,
        uint32_t offset);

// With `openmp`, free-form `!$` conditional compilation lines are compiled.
// `c_preprocessor` (`--cpp` was given) selects the warning for an ignored
// directive line, also in a file read by Fortran INCLUDE, which the C
// preprocessor does not read.
// In fixed-form, `fixed_form_line_length` is the last column that holds code
// (-ffixed-line-length-N); 0 means there is no limit.
Result<std::string> prescan(const std::string &s, LocationManager &lm,
        bool fixed_form, bool openmp, bool c_preprocessor,
        std::vector<std::filesystem::path> &include_dirs,
        diag::Diagnostics &diagnostics, int fixed_form_line_length = 72);

} // namespace LCompilers::LFortran

#endif
