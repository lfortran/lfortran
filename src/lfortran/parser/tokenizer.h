#ifndef LFORTRAN_SRC_PARSER_TOKENIZER_H
#define LFORTRAN_SRC_PARSER_TOKENIZER_H

#include <libasr/exception.h>
#include <lfortran/parser/parser_stype.h>
#include <lfortran/parser/source_offset.h>

namespace LCompilers::LFortran {

class Tokenizer
{
public:
    unsigned char *cur;
    unsigned char *tok;
    unsigned char *cur_line;
    unsigned int line_num;
    unsigned char *string_start;
    // Added to every location this tokenizer produces. Interactive mode
    // compiles one cell at a time and gives each cell a range of its own, so
    // that a location still says which cell it is from once the cell has been
    // compiled and a later one refers to its symbols.
    uint32_t loc_offset=0;
    bool fixed_form=false;
    bool openmp_enabled=false;
    // The C preprocessor ran on the input (with --cpp), so a directive line
    // that reaches the tokenizer was not processed by it, for example one
    // produced by macro expansion or read by a Fortran INCLUDE.
    bool c_preprocessor=false;

    int last_token=-1;

    std::vector<uint64_t> enddo_label_stack = {0};
    bool enddo_newline_process = false;
    int enddo_state = 0;
    int enddo_insert_count = 0;

    void finish_enddo_statement()
    {
        if (enddo_newline_process) {
            enddo_newline_process = false;
            enddo_state = 1;
        } else {
            enddo_insert_count = 0;
        }
    }

public:
    // Set the string to tokenize. The caller must ensure `str` will stay valid
    // as long as `lex` is being called.
    void set_string(const std::string &str);

    // Get next token. Token ID is returned as function result, the semantic
    // value is put into `yylval`.
    int lex(Allocator &al, YYSTYPE &yylval, Location &loc, diag::Diagnostics &diagnostics, bool continue_compilation);

    // Return the current token as std::string
    std::string token() const
    {
        return std::string((char *)tok, cur - tok);
    }

    // Return the current token as YYSTYPE::Str
    void token(Str &s) const
    {
        s.p = (char*) tok;
        s.n = cur-tok;
    }

    // Extract kind suffix from a logical literal (.true._kind or .false._kind)
    // base_len is the length of the base part (7 for .true., 8 for .false.)
    void token_logical_kind(Str &s, size_t base_len) const
    {
        size_t total = cur - tok;
        if (total > base_len + 1 && tok[base_len] == '_') {
            s.p = (char*)(tok + base_len + 1);
            s.n = total - base_len - 1;
        } else {
            s.p = nullptr;
            s.n = 0;
        }
    }

    // Return the current token as YYSTYPE::Str, strips first and last character
    void token_str(Allocator &al, Str &s, char ch) const
    {
        s.p = (char*) tok + 1;
        s.n = cur-tok-2;
        s.p = str_unescape_fortran(al, s, ch);
        s.n = strlen(s.p);
    }

    // Parse string literal with optional kind prefix (e.g., tfc_"#" or "#")
    // Extracts both the string content and the kind prefix (if present)
    // The kind prefix is allocated in Arena as a Str* to keep StrPrefix at 24 bytes
    void lex_string(Allocator &al, StrPrefix &str_prefix, char ch) const
    {
        // The tokenizer has already identified this as a string with or without prefix
        // tok points to the start, cur points past the closing quote
        // Format: [kind_]"content" or [kind_]'content'
        
        unsigned char *p = tok;
        str_prefix.str_kind = nullptr;
        
        // Find the opening quote (first occurrence of ch)
        while (p < cur && *p != ch) {
            p++;
        }
        
        // Check if there's a kind prefix (underscore immediately before opening quote)
        if (p > tok && *(p - 1) == '_' && p - 1 > tok) {
            // Found kind prefix: everything from tok to (p-1) excluding the '_'
            str_prefix.str_kind = al.make_new<Str>();
            str_prefix.str_kind->p = (char*)tok;
            str_prefix.str_kind->n = (p - 1) - tok;
            
            // String content starts after opening quote, ends before closing quote
            str_prefix.str_s.p = (char*)(p + 1);
            str_prefix.str_s.n = cur - p - 2; // cur is past closing quote
            str_prefix.str_s.p = str_unescape_fortran(al, str_prefix.str_s, ch);
            str_prefix.str_s.n = strlen(str_prefix.str_s.p);
        } else {
            // No kind prefix - just extract string between quotes
            str_prefix.str_s.p = (char*) tok + 1;
            str_prefix.str_s.n = cur - tok - 2;
            str_prefix.str_s.p = str_unescape_fortran(al, str_prefix.str_s, ch);
            str_prefix.str_s.n = strlen(str_prefix.str_s.p);
        }
    }

    // Return the current token's location
    void token_loc(Location &loc) const
    {
        loc.first = source_offset(tok-string_start+loc_offset);
        loc.last = source_offset(cur-string_start-1+loc_offset);
    }
    void add_rel_warning(diag::Diagnostics &diagnostics, bool fixed_form, int rel_token) const;

    // The label of the warning for an ignored directive line
    std::string ignored_directive_label() const
    {
        if (c_preprocessor) {
            return "illegal preprocessor directive: the C preprocessor did "
                "not process it";
        }
        return "help: use the '--cpp' command line option to preprocess it";
    }

    // Lex an OpenMP directive whose first line spans `tok` to `cur` (which
    // points to the newline). Free-form continuation lines (`&` at the end
    // of a line followed by a line starting with `!$omp`) are consumed and
    // joined into a single directive string.
    int lex_omp_directive(Allocator &al, YYSTYPE &yylval, Location &loc,
        int directive_token);

    // Lex a recognized specification compiler directive (`!GCC$ attributes
    // no_arg_check`, `!DIR$ ignore_tkr`, `!DEC$ ignore_tkr`, `!DEC$ attributes
    // no_arg_check`), joining free-form `&` continuation lines with the same
    // sentinel. Unrecognized `!GCC$`/`!DIR$`/`!DEC$` directives remain
    // ordinary comments so executable or unsupported hints do not fail parsing.
    int lex_decl_directive(Allocator &al, YYSTYPE &yylval, Location &loc);
};

bool lex_int(const unsigned char *s, const unsigned char *e, uint64_t &u,
    Str &suffix);
void lex_int_large(Allocator &al, const unsigned char *s,
    const unsigned char *e, BigInt::BigInt &u, Str &suffix);
void lex_format(unsigned char *&cur, Location &loc,
        unsigned char *&start, diag::Diagnostics &diagnostics, bool continue_compilation,
        unsigned char *&string_start, uint32_t loc_offset=0);

// Returns true if the NUL-terminated text at `p` starts with a preprocessor
// line marker (`# 3 "file"` or `#line 3 "file"`), as written by cpp. Used to
// skip markers between continuation lines.
bool is_line_marker(const unsigned char *p);


} // namespace LCompilers::LFortran

#endif
