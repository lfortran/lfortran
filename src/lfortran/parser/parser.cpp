#include <iostream>
#include <string>
#include <cctype>
#include <cstring>

#include <lfortran/ast_kind.h>
#include <lfortran/parser/parser.h>
#include <lfortran/parser/parser.tab.hh>
#include <lfortran/parser/preprocessor.h>
#include <libasr/diagnostics.h>
#include <libasr/string_utils.h>
#include <lfortran/parser/parser_exception.h>
#include <lfortran/parser/fixedform_tokenizer.h>
#include <lfortran/utils.h>

#include <lfortran/pickle.h>

namespace LCompilers::LFortran {

bool is_program_needed(AST::TranslationUnit_t &ast) {
    for (size_t i = 0; i < ast.n_items; i++) {
        if (!AST::is_a<AST::mod_t>(*ast.m_items[i])
            && !AST::is_a<AST::program_unit_t>(*ast.m_items[i])) {
            return true;
        }
    }
    return false;
}

bool is_program_end(const AST::Name_t *name) {
    // "end program" should not be a name. Ideally, it should be a special entity.
    // It is used as a Name_t here, so that `end`, `endprogram` and `end program`
    // can all be handled together and this simplifies the code logic.
    return (to_lower(name->m_id) == "end" || to_lower(name->m_id) == "endprogram"
            || to_lower(name->m_id) == "end program");
}

void fix_program_without_program_line(Allocator &al, AST::TranslationUnit_t &ast, diag::Diagnostics &diagnostics) {
    Vec<AST::ast_t*> global_items; global_items.reserve(al, 0);
    Vec<AST::decl_stmt_t*> items; items.reserve(al, 0);
    Vec<AST::program_unit_t*> contains_body; contains_body.reserve(al, 0);
    bool contains = false, program_added = false;
    for (size_t i = 0; i < ast.n_items; i++) {
        if (program_added) {
            if (ast.m_items[i]->type == AST::astType::program_unit
                || ast.m_items[i]->type == AST::astType::mod) {
                global_items.push_back(al, ast.m_items[i]);
            } else {
                diagnostics.add(diag::Diagnostic(
                    "Only function, subroutine, procedure, module, submodule or"
                    " block data allowed in global scope in non-interactive mode",
                    diag::Level::Error, diag::Stage::Parser, {diag::Label("", {ast.m_items[i]->loc})}));
                throw parser_local::ParserAbort();
            }
        } else if (contains) {
            if (ast.m_items[i]->type == AST::astType::program_unit) {
                contains_body.push_back(al, AST::down_cast<AST::program_unit_t>(ast.m_items[i]));
            } else if (ast.m_items[i]->type == AST::astType::expr) {
                AST::expr_t* expr = AST::down_cast<AST::expr_t>(ast.m_items[i]);
                if (AST::is_a<AST::Name_t>(*expr)) {
                    AST::Name_t* name = AST::down_cast<AST::Name_t>(expr);
                    if (is_program_end(name)) {
                        AST::ast_t* program_ast = AST::make_Program_t(al, ast.base.base.loc, s2c(al, "__xx_main"), nullptr,
                            items.p, items.size(), contains_body.p, contains_body.size());

                        global_items.push_back(al, program_ast);
                        program_added = true;
                    } else {
                        diagnostics.add(diag::Diagnostic(
                            "Expected function, subroutine, procedure in program contains",
                            diag::Level::Error, diag::Stage::Parser, {diag::Label("", {name->base.base.loc})}));
                        throw parser_local::ParserAbort();
                    }
                } else {
                    diagnostics.add(diag::Diagnostic(
                        "Expected function, subroutine, procedure in program contains",
                        diag::Level::Error, diag::Stage::Parser, {diag::Label("", {expr->base.loc})}));
                    throw parser_local::ParserAbort();
                }
            } else {
                diagnostics.add(diag::Diagnostic(
                    "Expected function, subroutine, procedure in program contains",
                    diag::Level::Error, diag::Stage::Parser, {diag::Label("", {ast.m_items[i]->loc})}));
                throw parser_local::ParserAbort();
            }
        } else if (ast.m_items[i]->type == AST::astType::decl_stmt) {
            items.push_back(al, AST::down_cast<AST::decl_stmt_t>(ast.m_items[i]));
        } else if (ast.m_items[i]->type == AST::astType::expr) {
            AST::expr_t* expr = AST::down_cast<AST::expr_t>(ast.m_items[i]);
            if (AST::is_a<AST::Name_t>(*expr)) {
                AST::Name_t* name = AST::down_cast<AST::Name_t>(expr);
                if (to_lower(name->m_id) == "stop") {
                    AST::ast_t* stop_ast = AST::make_Stop_t(al, name->base.base.loc, 0, nullptr, nullptr, nullptr);
                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(stop_ast));
                } else if (to_lower(name->m_id) == "return") {
                    AST::ast_t* return_ast = AST::make_Return_t(al, name->base.base.loc, 0, nullptr, nullptr);
                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(return_ast));
                } else if (to_lower(name->m_id) == "exit") {
                    AST::ast_t* exit_ast = AST::make_Exit_t(al, name->base.base.loc, 0, name->m_id, nullptr);
                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(exit_ast));
                } else if (to_lower(name->m_id) == "cycle") {
                    AST::ast_t* cycle_ast = AST::make_Cycle_t(al, name->base.base.loc, 0, name->m_id, nullptr);
                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(cycle_ast));
                } else if (to_lower(name->m_id) == "continue") {
                    AST::ast_t* continue_ast = AST::make_Continue_t(al, name->base.base.loc, 0, nullptr);
                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(continue_ast));
                } else if (is_program_end(name)) {
                    AST::ast_t* program_ast = AST::make_Program_t(al, ast.base.base.loc, s2c(al, "__xx_main"), nullptr,
                    items.p, items.size(), contains_body.p, contains_body.size());

                    global_items.push_back(al, program_ast);
                    program_added = true;
                } else if (to_lower(name->m_id) == "contains") {
                    contains = true;
                } else {
                    diagnostics.add(diag::Diagnostic(
                        "Statement or Declaration expected inside program, found Variable name",
                        diag::Level::Error, diag::Stage::Parser, {diag::Label("", {ast.m_items[i]->loc})}));
                    throw parser_local::ParserAbort();
                }
            } else if (AST::is_a<AST::FuncCallOrArray_t>(*expr)) {
                AST::FuncCallOrArray_t* func_call_or_array = AST::down_cast<AST::FuncCallOrArray_t>(expr);
                if (to_lower(func_call_or_array->m_func) == "allocate") {
                    AST::ast_t* allocate_ast = AST::make_Allocate_t(al,
                                                    func_call_or_array->base.base.loc,
                                                    0,
                                                    func_call_or_array->m_args,
                                                    func_call_or_array->n_args,
                                                    func_call_or_array->m_keywords,
                                                    func_call_or_array->n_keywords,
                                                    nullptr);

                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(allocate_ast));
                } else if (to_lower(func_call_or_array->m_func) == "deallocate") {
                    AST::ast_t* deallocate_ast = AST::make_Deallocate_t(al,
                                                    func_call_or_array->base.base.loc,
                                                    0,
                                                    func_call_or_array->m_args,
                                                    func_call_or_array->n_args,
                                                    func_call_or_array->m_keywords,
                                                    func_call_or_array->n_keywords,
                                                    nullptr);

                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(deallocate_ast));
                } else if (to_lower(func_call_or_array->m_func) == "open") {
                    Vec<AST::expr_t*> args; args.reserve(al, func_call_or_array->n_args);
                    for (size_t j = 0; j < func_call_or_array->n_args; j++) {
                        args.push_back(al, func_call_or_array->m_args[j].m_end);
                    }
                    AST::ast_t* open_ast = AST::make_Open_t(al,
                                                    func_call_or_array->base.base.loc,
                                                    0,
                                                    args.p,
                                                    args.n,
                                                    func_call_or_array->m_keywords,
                                                    func_call_or_array->n_keywords,
                                                    nullptr);

                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(open_ast));
                } else if (to_lower(func_call_or_array->m_func) == "close") {
                    Vec<AST::expr_t*> args; args.reserve(al, func_call_or_array->n_args);
                    for (size_t j = 0; j < func_call_or_array->n_args; j++) {
                        args.push_back(al, func_call_or_array->m_args[j].m_end);
                    }
                    AST::ast_t* close_ast = AST::make_Close_t(al,
                                                    func_call_or_array->base.base.loc,
                                                    0,
                                                    args.p,
                                                    args.n,
                                                    func_call_or_array->m_keywords,
                                                    func_call_or_array->n_keywords,
                                                    nullptr);

                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(close_ast));
                } else if (to_lower(func_call_or_array->m_func) == "nullify") {
                    Vec<AST::expr_t*> args; args.reserve(al, func_call_or_array->n_args);
                    for (size_t j = 0; j < func_call_or_array->n_args; j++) {
                        args.push_back(al, func_call_or_array->m_args[j].m_end);
                    }
                    AST::ast_t* nullify_ast = AST::make_Nullify_t(al,
                                                    func_call_or_array->base.base.loc,
                                                    0,
                                                    args.p,
                                                    args.n,
                                                    func_call_or_array->m_keywords,
                                                    func_call_or_array->n_keywords,
                                                    nullptr);

                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(nullify_ast));
                } else if (to_lower(func_call_or_array->m_func) == "flush") {
                    Vec<AST::expr_t*> args; args.reserve(al, func_call_or_array->n_args);
                    for (size_t j = 0; j < func_call_or_array->n_args; j++) {
                        args.push_back(al, func_call_or_array->m_args[j].m_end);
                    }
                    AST::ast_t* flush_ast = AST::make_Flush_t(al,
                                                    func_call_or_array->base.base.loc,
                                                    0,
                                                    args.p,
                                                    args.n,
                                                    func_call_or_array->m_keywords,
                                                    func_call_or_array->n_keywords,
                                                    nullptr);

                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(flush_ast));
                } else if (to_lower(func_call_or_array->m_func) == "rewind") {
                    Vec<AST::expr_t*> args; args.reserve(al, func_call_or_array->n_args);
                    for (size_t j = 0; j < func_call_or_array->n_args; j++) {
                        args.push_back(al, func_call_or_array->m_args[j].m_end);
                    }
                    AST::ast_t* rewind_ast = AST::make_Rewind_t(al,
                                                    func_call_or_array->base.base.loc,
                                                    0,
                                                    args.p,
                                                    args.n,
                                                    func_call_or_array->m_keywords,
                                                    func_call_or_array->n_keywords,
                                                    nullptr);

                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(rewind_ast));
                } else if (to_lower(func_call_or_array->m_func) == "backspace") {
                    Vec<AST::expr_t*> args; args.reserve(al, func_call_or_array->n_args);
                    for (size_t j = 0; j < func_call_or_array->n_args; j++) {
                        args.push_back(al, func_call_or_array->m_args[j].m_end);
                    }
                    AST::ast_t* backspace_ast = AST::make_Backspace_t(al,
                                                    func_call_or_array->base.base.loc,
                                                    0,
                                                    args.p,
                                                    args.n,
                                                    func_call_or_array->m_keywords,
                                                    func_call_or_array->n_keywords,
                                                    nullptr);

                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(backspace_ast));
                } else if (to_lower(func_call_or_array->m_func) == "endfile" || to_lower(func_call_or_array->m_func) == "end_file") {
                    Vec<AST::expr_t*> args; args.reserve(al, func_call_or_array->n_args);
                    for (size_t j = 0; j < func_call_or_array->n_args; j++) {
                        args.push_back(al, func_call_or_array->m_args[j].m_end);
                    }
                    AST::ast_t* endfile_ast = AST::make_Endfile_t(al,
                                                    func_call_or_array->base.base.loc,
                                                    0,
                                                    args.p,
                                                    args.n,
                                                    func_call_or_array->m_keywords,
                                                    func_call_or_array->n_keywords,
                                                    nullptr);

                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(endfile_ast));
                } else if (to_lower(func_call_or_array->m_func) == "inquire") {
                    Vec<AST::expr_t*> args; args.reserve(al, func_call_or_array->n_args);
                    for (size_t j = 0; j < func_call_or_array->n_args; j++) {
                        args.push_back(al, func_call_or_array->m_args[j].m_end);
                    }
                    AST::ast_t* inquire_ast = AST::make_Inquire_t(al,
                                                    func_call_or_array->base.base.loc,
                                                    0,
                                                    args.p,
                                                    args.n,
                                                    func_call_or_array->m_keywords,
                                                    func_call_or_array->n_keywords,
                                                    nullptr, 0,
                                                    nullptr);

                    items.push_back(al, AST::down_cast<AST::decl_stmt_t>(inquire_ast));
                }
            } else {
                diagnostics.add(diag::Diagnostic(
                    "Statement or Declaration expected inside program, found Expression",
                    diag::Level::Error, diag::Stage::Parser, {diag::Label("", {ast.m_items[i]->loc})}));
                throw parser_local::ParserAbort();
            }
        } else {
            global_items.push_back(al, ast.m_items[i]);
        }
    }
    if (!program_added) {
        diagnostics.add(diag::Diagnostic(
            "Expected program end",
            diag::Level::Error, diag::Stage::Parser, {diag::Label("", {ast.base.base.loc})}));
        throw parser_local::ParserAbort();
    }
    ast.m_items = global_items.p;
    ast.n_items = global_items.size();
}

Result<AST::TranslationUnit_t*> parse(Allocator &al, const std::string &s,
        diag::Diagnostics &diagnostics, const CompilerOptions &co,
        uint32_t loc_offset)
{
    Parser p(al, diagnostics, co.fixed_form, co.continue_compilation, co.openmp,
        co.c_preprocessor);
    p.m_tokenizer.loc_offset = loc_offset;
    p.f_tokenizer.loc_offset = loc_offset;
    try {
        if (!p.parse(s)) {
            if (!co.continue_compilation) {
                return Error();
            }
        };
    } catch (const parser_local::ParserAbort &) {
        Error error;
        return error;
    }
    Location l;
    if (p.result.size() == 0) {
        l.first=0;
        l.last=0;
    } else {
        l.first=p.result[0]->loc.first;
        l.last=p.result[p.result.size()-1]->loc.last;
    }
    AST::TranslationUnit_t* ast = (AST::TranslationUnit_t*)AST::make_TranslationUnit_t(al, l,
        p.result.p, p.result.size());
    if (!co.interactive && !co.infer_mode && !co.fixed_form && is_program_needed(*ast)) {
        try {
            fix_program_without_program_line(al, *ast, diagnostics);
        }  catch (const parser_local::ParserAbort &) {
            Error error;
            if (!co.continue_compilation) {
                return error;
            }
        }
    }
    return ast;
}

bool Parser::parse(const std::string &input)
{
    inp = input;
    if (inp.size() > 0) {
        if (inp[inp.size()-1] != '\n') inp.append("\n");
    } else {
        inp.append("\n");
    }
    if (!fixed_form) {
        m_tokenizer.set_string(inp);
        try {
            if (yyparse(*this) == 0) {
                if (diag.has_error())
                    return false;
                return true;
            }
        } catch (const parser_local::TokenizerAbort &) {
            return false;
        }
    } else {
        f_tokenizer.set_string(inp);
        if (!f_tokenizer.tokenize_input(diag, m_a, this->continue_compilation)) return false;
        if (yyparse(*this) == 0) {
            if (diag.has_error())
                return false;
            return true;
        }
    }

    if (!diag.has_error()) {
        if (this->continue_compilation) {
            diag.add(diag::Diagnostic(
                "Parsing unsuccessful (internal compiler error)",
                diag::Level::Error, diag::Stage::Parser, {diag::Label("", {})}));
        } else {
            diag.add(diag::Diagnostic(
                "Parsing unsuccessful (internal compiler error)",
                diag::Level::Error, diag::Stage::Parser, {diag::Label("", {})}));
            throw parser_local::ParserAbort();
        }
    }
    return false;
}

Result<std::vector<int>> tokens(Allocator &al, const std::string &input,
        diag::Diagnostics &diagnostics,
        std::vector<YYSTYPE> *stypes,
        std::vector<Location> *locations,
        bool fixed_form,
        bool continue_compilation,
        bool c_preprocessor,
        bool openmp)
{
    if (fixed_form) {
        FixedFormTokenizer t;
        t.openmp_enabled = openmp;
        t.set_string(input);
        if (t.tokenize_input(diagnostics, al, false)) {
            LCOMPILERS_ASSERT(t.tokens.size() == t.stypes.size())
            if (stypes) {
                for(const auto & el : t.stypes) {
                    stypes->push_back(el);
                }
            }
            if (locations) {
                for(const auto & el : t.locations) {
                    locations->push_back(el);
                }
            }
        } else {
            return Error();
        };
        return t.tokens;
    } else {
        Tokenizer t;
        t.c_preprocessor = c_preprocessor;
        t.openmp_enabled = openmp;
        t.set_string(input);
        std::vector<int> tst;
        int token = yytokentype::END_OF_FILE + 1; // Something different from EOF
        while (token != yytokentype::END_OF_FILE) {
            YYSTYPE y;
            Location l;
            try {
                token = t.lex(al, y, l, diagnostics, continue_compilation);
            } catch (const parser_local::TokenizerAbort &) {
                return Error();
            }
            tst.push_back(token);
            if (stypes) stypes->push_back(y);
            if (locations) locations->push_back(l);
        }
        return tst;
    }
}

char previous_nonspace_character(const std::string &s, size_t pos) {
    while (pos > 0) {
        --pos;
        if (s[pos] != ' ' && s[pos] != '\t' && s[pos] != '\r') {
            return s[pos];
        }
    }
    return '\0';
}

char next_nonspace_character(const std::string &s, size_t pos) {
    pos++;
    while (pos < s.size()) {
        if (s[pos] != ' ' && s[pos] != '\t' && s[pos] != '\r') {
            return s[pos];
        }
        ++pos;
    }
    return '\0';
}


void is_within_string(
    const std::string &s,
    size_t pos,
    char &quote,
    const bool in_comment,
    bool &in_string
) {
    // when in a comment, as everything is ignored, wearen't in string
    if (in_comment) {
        return;
    }
    if ((s[pos] == '\'' || s[pos] == '"')) {
        if (quote == '\0') {
            in_string = true;
            quote = s[pos];
        } else if (quote == s[pos]) {
            in_string = false;
            quote = '\0';
        }
    }
}

// Returns true if the line starting at `pos` is a preprocessor line marker
// (`# 3 "file"` or `#line 3 "file"`), as written by cpp. The line is
// terminated by `\n` or `\0`.
bool is_line_marker(const unsigned char *pos) {
    if (*pos != '#') return false;
    pos++;
    while (*pos == ' ' || *pos == '\t') pos++;
    if (*pos >= '0' && *pos <= '9') return true;
    return std::strncmp((const char*)pos, "line", 4) == 0
        && (pos[4] == ' ' || pos[4] == '\t');
}

bool is_line_marker(const std::string &s, size_t pos) {
    return is_line_marker((const unsigned char*)&s[pos]);
}

void report_ignored_directive(const std::string &s, size_t pos,
    const LocationManager::FileLocations &file, bool c_preprocessor,
    diag::Diagnostics &diagnostics);

void cont1(
    const std::string &s,
    size_t &pos,
    bool in_string,
    bool &ws_or_comment,
    const LocationManager::FileLocations &file,
    bool c_preprocessor,
    diag::Diagnostics &diagnostics
) {
    ws_or_comment = true;
    if (pos < s.size() && pos > 0 && s[pos-1] == '\n' && s[pos] == '#') {
        // A line marker between continuation lines is skipped like a
        // comment line, even inside a character literal. So is any other
        // directive line left in the code, with a warning: one that was not
        // preprocessed (without `--cpp`), or one such as `#pragma` that the
        // C preprocessor keeps.
        size_t end = s.find('\n', pos);
        if (end != std::string::npos) {
            if (!is_line_marker(s, pos)) {
                report_ignored_directive(s, pos, file, c_preprocessor,
                    diagnostics);
            }
            pos = end + 1;
            return;
        }
    }
    bool in_comment = false;
    while (pos < s.size() && s[pos] != '\n') {
        // in a string if '&!' appear together then it isn't a comment
        if (s[pos] == '!' && (!in_string || previous_nonspace_character(s, pos) != '&')) {
            in_comment = true;
        }
        if (!in_comment) {
            // `\r` is whitespace so `&` + CRLF still continues the line.
            if (s[pos] != ' ' && s[pos] != '\t' && s[pos] != '\r') {
                ws_or_comment = false;
                return;
            }
        }
        pos++;
    }
    if (pos < s.size()) pos++;
}

bool is_digit(unsigned char ch) {
    return (ch >= '0' && ch <= '9');
}

bool str_compare_ci(const unsigned char *pos, const char *s) {
    for (size_t i = 0; s[i] != '\0'; i++) {
        if (pos[i] == '\0') return false;
        if (tolower(pos[i]) != s[i]) return false;
    }
    return true;
}

enum LineType {
    Comment, Statement, LabeledStatement, Continuation, EndOfFile,
    ContinuationTab, StatementTab, Include, Directive, CompilerDirective,
    OmpDirective, OmpDirectiveContinuation,
};

size_t fixed_form_omp_sentinel_len(const unsigned char *pos)
{
    if (!(*pos == '!' || *pos == 'c' || *pos == 'C' || *pos == '*')) {
        return 0;
    }
    if (pos[1] != '$') return 0;
    if ((pos[2] == 'o' || pos[2] == 'O')
            && (pos[3] == 'm' || pos[3] == 'M')
            && (pos[4] == 'p' || pos[4] == 'P')) {
        unsigned char c6 = pos[5];
        if (c6 != '\0' && c6 != '\n' && c6 != '\r') {
            return 6;
        }
        return 0;
    }
    const unsigned char *q = pos + 2;
    bool has_digit = false;
    for (int col = 3; col <= 5; col++) {
        if (*q == '\0' || *q == '\n' || *q == '\r' || *q == '\t') {
            return 2;
        }
        if (*q == ' ') {
            q++;
        } else if (is_digit(*q)) {
            has_digit = true;
            q++;
        } else {
            return 0;
        }
    }
    if (has_digit) {
        return (*q == ' ' || *q == '0' || *q == '\t'
            || *q == '\0' || *q == '\n' || *q == '\r') ? 2 : 0;
    }
    return 2;
}

bool is_fixed_form_include(const unsigned char *pos)
{
    if (!str_compare_ci(pos, "include")) return false;
    const unsigned char *p = pos + 7;
    while (*p == ' ' || *p == '\t') p++;
    return *p == '"' || *p == '\'';
}

// Only used in fixed-form. Returns true if column `col` is past the end of
// the line: text after column `line_length` is ignored, and a `line_length`
// of 0 means that the whole line is used (`-ffixed-line-length-none`).
bool past_line_length(int col, int line_length)
{
    return line_length > 0 && col > line_length;
}

// Determines the type of line in the fixed-form prescanner
// `pos` points to the first character (column) of the line
// The line ends with either `\n` or `\0`.  Only used for fixed-form
// `line_length` is the fixed-form line length, see `past_line_length`
LineType determine_line_type(const unsigned char *pos, int line_length,
        bool openmp = false)
{
    int col = 1;
    if (*pos == '\n') {
        // Empty line => classified as comment
        return LineType::Comment;
    } else if (*pos == '*' || *pos == 'c' || *pos == 'C' || *pos == '!') {
        // Check for fixed-form compiler directive sentinel in columns 1-5
        // (`[cC*!]gcc$`, `[cC*!]dir$`, `[cC*!]dec$`) with column 6 blank or '0'.
        if (classify_directive_sentinel(pos, true) != CompilerDirectiveKind::None &&
                (pos[5] == ' ' || pos[5] == '0')) {
            return LineType::CompilerDirective;
        }
        if (openmp && fixed_form_omp_sentinel_len(pos) == 6) {
            unsigned char c6 = pos[5];
            if (c6 == ' ' || c6 == '0' || c6 == '\t') {
                // Initial OpenMP directive line; if columns 7..line_length
                // contain only blanks or a `!` comment, treat as a comment.
                const unsigned char *p = pos + 6;
                int pcol = 7;
                while (*p == ' ' || *p == '\t' || *p == '\r') {
                    if (*p != '\r') pcol += 1;
                    p++;
                }
                if (*p == '\0' || *p == '\n' || *p == '!'
                        || past_line_length(pcol, line_length)) {
                    return LineType::Comment;
                }
                return LineType::OmpDirective;
            }
            return LineType::OmpDirectiveContinuation;
        }
        // Comment
        return LineType::Comment;
    } else if (*pos == '\0') {
        return LineType::EndOfFile;
    } else if (is_line_marker(pos)) {
        // A preprocessor line marker is skipped like a comment line, so it
        // does not end a continued statement or character literal
        return LineType::Comment;
    } else {
        while (*pos == ' ') {
            pos++;
            col += 1;
        }
        if (col <= 6 && *pos == '\t') {
            pos++;
            // A tab in columns 1-6 advances to column 7 (fixed-form tab
            // extension). Skip any additional whitespace after it so a line
            // containing only whitespace (or a comment) is treated as a
            // blank/comment line rather than a statement or continuation.
            const unsigned char *p = pos;
            int pcol = 7;
            while (*p == ' ' || *p == '\t') {
                p++;
                pcol += 1;
            }
            if (*p == '\0') {
                return LineType::EndOfFile;
            } else if (*p == '\n' || (*p == '\r' && *(p+1) == '\n')
                    || past_line_length(pcol, line_length)) {
                return LineType::Comment;
            } else if (*p == '!') {
                // A tab in columns 1-6 skips to column 7, so this '!' is not
                // in column 6. Check for indented compiler directive sentinel.
                if (classify_directive_sentinel(p, false) != CompilerDirectiveKind::None) {
                    return LineType::CompilerDirective;
                }
                return LineType::Comment;
            } else if (is_digit(*pos) && *pos != '0') {
                // A continuation line after a tab (non-zero digit immediately
                // following a tab in columns 1-6)
                return LineType::ContinuationTab;
            } else if (is_fixed_form_include(p)) {
                return LineType::Include;
            } else {
                // A statement line after a tab
                return LineType::StatementTab;
            }
        }
        if (col >= 7) {
            while (*pos == ' ' || *pos == '\t') {
                pos++;
                col += 1;
            }
        }
        if (*pos == '\0') {
            return LineType::EndOfFile;
        }
        if (*pos == '\n' || (*pos == '\r' && *(pos+1) == '\n')
                || past_line_length(col, line_length)) {
            return LineType::Comment;
        }
        if (*pos == '!' && col != 6) {
            if (classify_directive_sentinel(pos, false) != CompilerDirectiveKind::None) {
                return LineType::CompilerDirective;
            }
            return LineType::Comment;
        }
        if (col == 6) {
            if (*pos == ' ' || *pos == '0') {
                // Column 6 is '0' (initial line, not continuation). If
                // the rest of the line is blank or starts with '!', treat as
                // comment (or indented compiler directive).
                pos++;
                col += 1;
                while (*pos == ' ' || *pos == '\t') {
                    pos++;
                    col += 1;
                }
                if (*pos == '\0') return LineType::EndOfFile;
                if (*pos == '\n' || (*pos == '\r' && *(pos+1) == '\n')
                        || past_line_length(col, line_length)) {
                    return LineType::Comment;
                }
                if (*pos == '!') {
                    if (classify_directive_sentinel(pos, false) != CompilerDirectiveKind::None) {
                        return LineType::CompilerDirective;
                    }
                    return LineType::Comment;
                }
                return LineType::Statement;
            } else {
                return LineType::Continuation;
            }
        }
        if (col <= 6) {
            return LineType::LabeledStatement;
        } else if (is_fixed_form_include(pos)) {
            return LineType::Include;
        } else {
            return LineType::Statement;
        }
    }
}

// Converts the position `pos` in the code being
// prescanned, which `file` describes, to a line and column in the original
// code of `filename`, which is a file read by the C preprocessor's
// `#include` if `pos` is in its code, see `output_to_input_pos` for
// `show_last`
void prescan_input_pos_to_linecol(const LocationManager::FileLocations &file,
    uint32_t pos, bool show_last, uint32_t &line, uint32_t &col,
    std::string &filename)
{
    uint32_t in_pos;
    filename = file.in_filename;
    if (!file.preprocessor) {
        LocationManager::file_pos_to_linecol(file.in_newlines, pos,
            line, col);
        return;
    }
    const LocationManager::FileLocations *include =
        LocationManager::cpp_include_at_preprocessed_pos(file, pos,
            show_last, in_pos);
    if (include != nullptr) {
        filename = include->in_filename;
        LocationManager::file_pos_to_linecol(include->in_newlines0, in_pos,
            line, col);
    } else if (LocationManager::preprocessed_to_input_pos(file,
            pos, show_last, in_pos)) {
        LocationManager::file_pos_to_linecol(file.in_newlines0, in_pos,
            line, col);
    } else {
        LocationManager::file_pos_to_linecol(file.in_newlines, pos,
            line, col);
    }
}

// The line starting at `pos` is a C preprocessor directive (`#` in column
// 1, not a line marker) that was not preprocessed: without `--cpp`, or one
// such as `#pragma` that the C preprocessor keeps. The prescanner skips it
// like a comment line (in free form only between continuation lines, the
// tokenizer ignores it elsewhere). It is reported as ignored by the
// free-form tokenizer, told by `c_preprocessor` whether `--cpp` was given.
// The line has no prescanned code, so the warnings are located in the
// original code.
void report_ignored_directive(const std::string &s, size_t pos,
    const LocationManager::FileLocations &file, bool c_preprocessor,
    diag::Diagnostics &diagnostics)
{
    size_t end = s.find('\n', pos);
    std::string line = s.substr(pos,
        end == std::string::npos ? std::string::npos : end - pos) + "\n";
    Allocator al(1024);
    Tokenizer t;
    t.c_preprocessor = c_preprocessor;
    t.set_string(line);
    diag::Diagnostics line_diagnostics;
    YYSTYPE yylval;
    Location loc;
    t.lex(al, yylval, loc, line_diagnostics, false);
    for (auto &d : line_diagnostics.diagnostics) {
        for (auto &label : d.labels) {
            for (auto &span : label.spans) {
                prescan_input_pos_to_linecol(file, pos + span.loc.first,
                    false, span.first_line, span.first_column,
                    span.filename);
                prescan_input_pos_to_linecol(file, pos + span.loc.last,
                    true, span.last_line, span.last_column, span.filename);
                span.located = true;
            }
        }
        diagnostics.diagnostics.push_back(d);
    }
}

void skip_rest_of_line(const std::string &s, size_t &pos)
{
    while (pos < s.size() && s[pos] != '\n') {
        pos++;
    }
    if (pos < s.size()) pos++; // Skip the last '\n' if present
}

// Prescans a fixed-form compiler directive (`[cC*!]gcc$`/`dir$`/`dec$` in
// cols 1-5 with col 6 blank/'0' and optional col-6 continuations, or indented
// `!gcc$`/`!dir$`/`!dec$` with optional `&` continuations). Emits canonical
// `"!gcc$ " + body + "\n"` (or `!dir$`/`!dec$`) and returns true when
// supported; otherwise skips only the initial line like a comment and returns
// false.
static bool prescan_fixed_form_compiler_directive(
        std::string &out, const std::string &s, size_t &pos,
        int line_length, bool openmp, LocationManager &lm)
{
    auto strip_line_segment = [&](size_t line_begin, size_t body_begin,
            int start_col, char &in_quote) -> std::string {
        std::string seg;
        int col = start_col;
        size_t i = body_begin;
        while (i < s.size() && s[i] != '\n') {
            if (s[i] == '\r') {
                i++;
                continue;
            }
            if (past_line_length(col, line_length)) {
                break;
            }
            char c = s[i];
            if (in_quote != '\0') {
                if (c == in_quote) {
                    if (i + 1 < s.size() && s[i + 1] == in_quote &&
                            !past_line_length(col + 1, line_length)) {
                        seg += c;
                        seg += c;
                        i += 2;
                        col += 2;
                        continue;
                    }
                    in_quote = '\0';
                }
                seg += c;
            } else {
                if (c == '\'' || c == '"') {
                    in_quote = c;
                    seg += c;
                } else if (c == '!') {
                    break;
                } else {
                    seg += c;
                }
            }
            i++;
            col++;
        }
        (void)line_begin;
        return seg;
    };

    auto trim_right_spaces = [](std::string &str) {
        while (!str.empty() && (str.back() == ' ' || str.back() == '\t' || str.back() == '\r')) {
            str.pop_back();
        }
    };

    size_t start_pos = pos;
    bool col1_sentinel = false;
    CompilerDirectiveKind kind = classify_directive_sentinel(
        (const unsigned char*)&s[pos], true);
    size_t body_begin = pos;
    int start_col = 1;
    if (kind != CompilerDirectiveKind::None && pos + 5 < s.size() &&
            (s[pos + 5] == ' ' || s[pos + 5] == '0')) {
        col1_sentinel = true;
        body_begin = pos + 6;
        start_col = 7;
    } else {
        // Indented `!gcc$` / `!dir$` / `!dec$`
        size_t p = pos;
        int col = 1;
        while (p < s.size() && s[p] != '\n' && s[p] != '!') {
            if (s[p] == '\t' && col <= 6) {
                col = 7;
            } else {
                col++;
            }
            p++;
        }
        kind = classify_directive_sentinel((const unsigned char*)&s[p], false);
        LCOMPILERS_ASSERT(kind != CompilerDirectiveKind::None);
        body_begin = p + 5;
        start_col = col + 5;
    }

    char in_quote = '\0';
    std::string body = strip_line_segment(pos, body_begin, start_col, in_quote);
    size_t scan_pos = pos;
    skip_rest_of_line(s, scan_pos);

    if (col1_sentinel) {
        // Collect fixed-form col-6 continuations with the same sentinel.
        while (scan_pos < s.size()) {
            size_t look = scan_pos;
            // Skip intervening blank, plain comment, and line-marker lines
            while (look < s.size()) {
                const unsigned char *lp = (const unsigned char*)&s[look];
                if (classify_directive_sentinel(lp, true) == kind) {
                    break;
                }
                if (is_line_marker(lp)) {
                    skip_rest_of_line(s, look);
                    continue;
                }
                LineType lt_next = determine_line_type(lp, line_length, openmp);
                if (lt_next == LineType::Comment &&
                        classify_directive_sentinel(lp, true) == CompilerDirectiveKind::None) {
                    skip_rest_of_line(s, look);
                    continue;
                }
                break;
            }
            if (look >= s.size()) break;
            const unsigned char *lp = (const unsigned char*)&s[look];
            bool is_sentinel_cont = false;
            if (classify_directive_sentinel(lp, true) == kind && look + 5 < s.size()) {
                char col6 = s[look + 5];
                if (col6 != ' ' && col6 != '0' && col6 != '\n' && col6 != '\r' && col6 != '\0') {
                    is_sentinel_cont = true;
                }
            }
            bool is_plain_fixed_cont = !is_sentinel_cont &&
                determine_line_type(lp, line_length) == LineType::Continuation;
            if (!is_sentinel_cont && !is_plain_fixed_cont) {
                break;
            }
            trim_right_spaces(body);
            if (!body.empty() && body.back() == '&') {
                body.pop_back();
            } else if (!body.empty()) {
                body += ' ';
            }
            std::string cont = strip_line_segment(look, look + 6, 7, in_quote);
            body += cont;
            scan_pos = look;
            skip_rest_of_line(s, scan_pos);
        }
    } else {
        // Indented `!gcc$` / `!dir$` / `!dec$` with `&` continuation
        while (true) {
            trim_right_spaces(body);
            if (body.empty() || body.back() != '&') break;
            size_t look = scan_pos;
            while (look < s.size()) {
                const unsigned char *lp = (const unsigned char*)&s[look];
                if (is_line_marker(lp)) {
                    skip_rest_of_line(s, look);
                    continue;
                }
                size_t p = look;
                int c = 1;
                while (p < s.size() && (s[p] == ' ' || s[p] == '\t')) {
                    if (s[p] == '\t' && c <= 6) c = 7;
                    else c++;
                    p++;
                }
                if (p < s.size() && s[p] == '!' &&
                        classify_directive_sentinel((const unsigned char*)&s[p], false) == kind) {
                    body.pop_back(); // remove trailing '&'
                    size_t next_body = p + 5;
                    int next_col = c + 5;
                    while (next_body < s.size() && (s[next_body] == ' ' || s[next_body] == '\t')) {
                        next_body++;
                        next_col++;
                    }
                    bool leading_amp = (next_body < s.size() && s[next_body] == '&');
                    if (leading_amp) {
                        next_body++;
                        next_col++;
                    } else {
                        body += ' ';
                    }
                    body += strip_line_segment(look, next_body, next_col, in_quote);
                    scan_pos = look;
                    skip_rest_of_line(s, scan_pos);
                    goto next_indented_cont;
                }
                if (determine_line_type(lp, line_length, openmp) == LineType::Comment &&
                        classify_directive_sentinel(lp, true) == CompilerDirectiveKind::None) {
                    skip_rest_of_line(s, look);
                    continue;
                }
                break;
            }
            break;
        next_indented_cont:;
        }
    }

    trim_right_spaces(body);
    if (!is_supported_compiler_directive(kind, body)) {
        // Unsupported hint: skip only the initial line like a comment.
        pos = start_pos;
        skip_rest_of_line(s, pos);
        lm.files.back().out_start.push_back(source_offset(out.size()));
        lm.files.back().in_start.push_back(source_offset(pos));
        return false;
    }

    lm.files.back().out_start.push_back(source_offset(out.size()));
    lm.files.back().in_start.push_back(source_offset(start_pos));
    if (kind == CompilerDirectiveKind::GCC) {
        out += "!gcc$ ";
    } else if (kind == CompilerDirectiveKind::Dir) {
        out += "!dir$ ";
    } else {
        out += "!dec$ ";
    }
    out += body;
    out += '\n';
    pos = scan_pos;
    lm.files.back().out_start.push_back(source_offset(out.size()));
    lm.files.back().in_start.push_back(source_offset(pos));
    return true;
}

// Only used in fixed-form, at the end of a line (or past the line length
// `line_length`, see `past_line_length`) inside a character literal or
// Hollerith text. Moves `pos` to the first character of the text on the next
// continuation line, skipping the comment, blank and C preprocessor directive
// lines before it. The directive lines, in the original code `s` that `file`
// describes, are reported as ignored. Returns false, leaving `pos` unchanged
// and reporting nothing, if no continuation line follows.
bool skip_to_continuation_text(const std::string &s, size_t &pos,
    int line_length, const LocationManager::FileLocations &file,
    bool c_preprocessor, diag::Diagnostics &diagnostics)
{
    size_t next = pos;
    LineType lt;
    std::vector<size_t> directives;
    while (true) {
        skip_rest_of_line(s, next);
        if (s[next] == '#' && !is_line_marker(s, next)) {
            directives.push_back(next);
            continue;
        }
        lt = determine_line_type((const unsigned char*)&s[next], line_length);
        if (lt != LineType::Comment) break;
    }
    if (lt == LineType::Continuation) {
        pos = next + 6;
    } else if (lt == LineType::ContinuationTab) {
        while (s[next] == ' ') next++;
        pos = next + 2;
    } else {
        return false;
    }
    for (size_t directive : directives) {
        report_ignored_directive(s, directive, file, c_preprocessor,
            diagnostics);
    }
    return true;
}

// Parses a fixed-form string, including possible continuation lines.
// Returns false if the string is not terminated. A string can only continue
// on a continuation line; otherwise it is unterminated and `pos` is left at
// the end of the current line.
// If `lm` is given, a new location interval is started whenever the string
// continues on the next continuation line, so that positions in `out` after
// the jump map back to the right place in `s`. Directive lines skipped before
// a continuation line are reported in `diagnostics`, located using `file`.
// `line_length` is the fixed-form line length, see `past_line_length`.
bool parse_string_fixed_form(std::string &out, const std::string &s,
    size_t &pos, int &col, int line_length, LocationManager *lm,
    const LocationManager::FileLocations &file, bool c_preprocessor,
    diag::Diagnostics &diagnostics)
{
    char quote = s[pos];
    LCOMPILERS_ASSERT(quote == '"' || quote == '\'');
    out += s[pos];
    pos++;
    col++;

    while (pos < s.size()) {
        bool line_end = s[pos] == '\n'
            || (s[pos] == '\r' && s[pos+1] == '\n');
        if (past_line_length(col, line_length) || line_end) {
            // The literal continues on the next continuation line
            if (!skip_to_continuation_text(s, pos, line_length, file,
                    c_preprocessor, diagnostics)) {
                return false;
            }
            // A line that ends before the line length is padded with blanks
            // (there is no padding without a line length)
            if (line_length > 0 && col <= line_length) {
                out.append(line_length + 1 - col, ' ');
            }
            col = 7;
            if (lm) {
                lm->files.back().out_start.push_back(source_offset(out.size()));
                lm->files.back().in_start.push_back(source_offset(pos));
            }
            continue;
        }
        // A quote in the last column is not doubled by the next column,
        // which is ignored
        bool last_col = col == line_length;
        if (s[pos] == quote && (last_col || s[pos+1] != quote)) break;
        if (s[pos] == quote && s[pos+1] == quote && !last_col) {
            // Emit a doubled quote
            out += s[pos];
            pos++;
            col++;
        }
        out += s[pos];
        pos++;
        col++;
    }
    if (pos < s.size()) {
        out += s[pos]; // Copy the last quote
        pos++;
        col++;
        return true;
    }
    return false;
}

// Parses a free-form string. Only used for INCLUDE file names.
// Returns false if the string is not terminated.
bool parse_string_free_form(std::string &out, const std::string &s,
    size_t &pos, int &col)
{
    char quote = s[pos];
    LCOMPILERS_ASSERT(quote == '"' || quote == '\'');
    out += s[pos];
    pos++;
    col++;

    while (pos < s.size()) {
        if (s[pos] == quote && s[pos+1] != quote) break;
        if (s[pos] == '\n') {
            pos++;
            col = 1;
            continue;
        }
        if (s[pos] == quote && s[pos+1] == quote) {
            // Emit a doubled quote
            out += s[pos];
            pos++;
            col++;
        }
        out += s[pos];
        pos++;
        col++;
    }
    if (pos < s.size()) {
        out += s[pos]; // Copy the last quote
        pos++;
        col++;
        return true;
    }
    return false;
}

// Calls the fixed-form or free-form version
bool parse_string(std::string &out, const std::string &s, size_t &pos,
    bool fixed_form, int line_length, int &col, LocationManager *lm,
    const LocationManager::FileLocations &file, bool c_preprocessor,
    diag::Diagnostics &diagnostics)
{
    if (fixed_form) {
        return parse_string_fixed_form(out, s, pos, col, line_length, lm,
            file, c_preprocessor, diagnostics);
    }
    return parse_string_free_form(out, s, pos, col);
}

bool is_num(char c)
{
    return '0' <= c && c <= '9';
}

void copy_label(std::string &out, const std::string &s, size_t &pos)
{
    size_t col = 1;
    while (pos < s.size() && s[pos] != '\n' && col <= 5) {
        if (s[pos] == '\t') {
            // A tab while still inside the label field (columns 1-5) acts,
            // per the fixed-form tab extension, as a fast-forward straight
            // to column 7: keep the label digits already collected, but
            // don't copy the tab itself. Pad back out to the fixed 5-char
            // width so eat_label() (fixedform_tokenizer.cpp), which reads
            // a raw 5-byte window, still parses this as digits-and-spaces.
            out.append(6 - col, ' ');
            pos++;
            return;
        }
        out += s[pos];
        pos++;
        col++;
    }
    // Skip column 6 (continuation indicator field)
    if (pos < s.size() && s[pos] != '\n') {
        pos++;
    }
}

// Reports an unterminated character literal whose opening quote is at `loc`.
// `col` is the column where parse_string stopped, `line_length` is the
// fixed-form line length (see `past_line_length`), 0 in free form.
void report_unterminated_literal(diag::Diagnostics &diagnostics,
                                 const Location &loc, int col,
                                 int line_length)
{
    std::string n = std::to_string(line_length);
    diagnostics.add(diag::Diagnostic(
        "unterminated character literal",
        diag::Level::Error, diag::Stage::Tokenizer, {
        diag::Label(past_line_length(col, line_length)
            ? "not closed by column " + n + " (text after column " + n
              + " is ignored in fixed-form)"
            : "not closed before the end of the line",
            {loc})}));
}

// Only used in fixed-form. Returns true if the statement at the end of `out`
// (after an optional label) is a FORMAT statement.
bool in_format_statement(const std::string &out)
{
    size_t p = out.rfind('\n');
    p = (p == std::string::npos) ? 0 : p + 1;
    while (p < out.size() && (out[p] == ' ' || is_num(out[p]))) p++;
    return out.compare(p, 7, "format(") == 0;
}

// Only used in fixed-form, with a FORMAT statement at the end of `out`. Returns
// true if an nH edit descriptor can start after it: after `(`, a separator, or
// an item that needs no comma before the next one (a group, a character string
// or another nH edit descriptor). Digits after any other item, as in `f5.2`,
// belong to that item.
bool can_start_hollerith_descriptor(const std::string &out)
{
    size_t p = out.find('(', out.rfind('\n') == std::string::npos
        ? 0 : out.rfind('\n'));
    bool can_start = false;
    while (p < out.size()) {
        char c = out[p];
        if (c == '\'' || c == '"') {
            // A doubled quote is scanned as two adjacent strings
            p = out.find(c, p + 1);
            if (p == std::string::npos) return false;
            p++;
            can_start = true;
        } else if (is_num(c)) {
            uint64_t n = 0;
            while (p < out.size() && is_num(out[p])) {
                n = n * 10 + (out[p] - '0');
                p++;
            }
            can_start = p < out.size() && out[p] == 'h';
            if (can_start) {
                p++;
                if (n > out.size() - p) return false;
                p += n;
            }
        } else {
            if (c != ' ') {
                can_start = c == '(' || c == ',' || c == '/' || c == ':'
                    || c == ')';
            }
            p++;
        }
    }
    return can_start;
}

// Only used in fixed-form. Returns true if a Hollerith constant can start
// after the statement text at the end of `out`: where an operand or a DATA
// value starts. Other digits before an `h`, as in `do 10 h = 1, 2` or
// `real*4 h`, belong to a label or a length.
bool can_start_hollerith_constant(const std::string &out)
{
    if (out.empty()) return false;
    char c = out.back();
    if (c == '*') {
        size_t p = out.rfind('\n');
        p = (p == std::string::npos) ? 0 : p + 1;
        while (p < out.size() && (out[p] == ' ' || is_num(out[p]))) p++;
        return out.compare(p, 4, "data") == 0;
    }
    if (c == '.') {
        return out.size() > 1 && std::isalpha((unsigned char) out[out.size()-2]);
    }
    return c == '(' || c == ',' || c == '/' || c == '=' || c == '<' || c == '>';
}

// Only used in fixed-form, with `pos` at a digit. Returns true if the digits,
// which can have blanks between them, are followed by `h`. Then `n` is their
// value and `h_pos` the position of the `h`.
bool scan_hollerith_count(const std::string &s, size_t pos, int col,
    int line_length, uint64_t &n, size_t &h_pos)
{
    n = 0;
    while (pos < s.size() && !past_line_length(col, line_length)
            && (is_num(s[pos]) || s[pos] == ' ')) {
        if (is_num(s[pos])) n = n * 10 + (s[pos] - '0');
        pos++;
        col++;
    }
    h_pos = pos;
    return pos < s.size() && !past_line_length(col, line_length)
        && (s[pos] == 'h' || s[pos] == 'H');
}

// Only used in fixed-form, with an nH edit descriptor or a Hollerith constant
// at `pos`. Copies its count `n` (without blanks) and the `h` at `h_pos`, then
// the next n characters verbatim: they are character data, so their blanks,
// case and quotes are kept. Like a character literal, the text
// continues on a continuation line, and a line that ends before the line
// length `line_length` (see `past_line_length`) is padded with blanks. The
// text of a constant is written as a character literal, `4h'a''b '`, so that
// the tokenizer finds its end.
void copy_hollerith_fixed_form(std::string &out, const std::string &s,
    size_t &pos, int &col, int line_length, uint64_t n, size_t h_pos,
    LocationManager &lm, bool c_preprocessor, diag::Diagnostics &diagnostics,
    bool is_constant)
{
    auto map_location = [&]() {
        lm.files.back().out_start.push_back(source_offset(out.size()));
        lm.files.back().in_start.push_back(source_offset(pos));
    };
    auto finish_constant = [&]() {
        if (!is_constant) return;
        out += '\'';
        map_location();
    };
    while (pos < h_pos) {
        if (s[pos] != ' ') out += s[pos];
        pos++;
        col++;
        lm.files.back().out_start.push_back(source_offset(out.size()));
        lm.files.back().in_start.push_back(source_offset(pos));
    }
    out += 'h';
    pos++;
    col++;
    if (is_constant) {
        out += '\'';
        map_location();
    }
    uint64_t i = 0;
    while (i < n) {
        bool line_end = pos >= s.size() || s[pos] == '\n'
            || (s[pos] == '\r' && s[pos+1] == '\n');
        if (past_line_length(col, line_length) || line_end) {
            uint64_t pad = line_length > 0 && col <= line_length
                ? line_length + 1 - col : 0;
            if (pad >= n - i) {
                // The text ends in the blanks that pad the line
                out.append(n - i, ' ');
                map_location();
                finish_constant();
                return;
            }
            // The text continues on the next continuation line
            if (!skip_to_continuation_text(s, pos, line_length,
                    lm.files.back(), c_preprocessor, diagnostics)) {
                finish_constant();
                return;
            }
            out.append(pad, ' ');
            i += pad;
            col = 7;
            map_location();
            continue;
        }
        bool quote = is_constant && s[pos] == '\'';
        out += s[pos];
        if (quote) out += '\'';
        pos++;
        col++;
        i++;
        if (quote) map_location();
    }
    finish_constant();
}

// Only used in fixed-form, `line_length` is the line length, see
// `past_line_length`
// Returns false (and reports an error) on an unterminated character literal
bool copy_rest_of_line(std::string &out, const std::string &s, size_t &pos,
		       LocationManager &lm, int &col, int line_length,
		       bool c_preprocessor, diag::Diagnostics &diagnostics)
{
    uint64_t n = 0;
    size_t h_pos = 0;
    while (pos < s.size() && s[pos] != '\n') {
        if (past_line_length(col, line_length)) {
            skip_rest_of_line(s, pos);
            out += '\n';
            return true;
        }
        if (s[pos] == '"' || s[pos] == '\'') {
            if (!out.empty() && out.back() == s[pos]
                    && in_format_statement(out)) {
                // Keep two adjacent string edit descriptors separate:
                // stripping whitespace or joining a continuation line between
                // `'a'` and `'b'` would otherwise turn them into `'a''b'`,
                // which looks like an escaped quote inside one string.
                out += ' ';
                lm.files.back().out_start.push_back(source_offset(out.size()));
                lm.files.back().in_start.push_back(source_offset(pos));
            }
            Location loc;
            loc.first = source_offset(out.size());
            loc.last = source_offset(out.size());
            if (!parse_string(out, s, pos, true, line_length, col, &lm,
                    lm.files.back(), c_preprocessor, diagnostics)) {
                report_unterminated_literal(diagnostics, loc, col,
                    line_length);
                return false;
            }
        } else if (s[pos] == '!') {
            skip_rest_of_line(s, pos);
            out += '\n';
            return true;
        } else if (s[pos] == ' ' || s[pos] == '\t') {
            // Skip white space in a fixed-form parser
            pos++;
            col++;
            lm.files.back().out_start.push_back(source_offset(out.size()));
            lm.files.back().in_start.push_back(source_offset(pos));
        } else if (s[pos] == '\r') {
            // Skip CR in a fixed-form parser
            pos++;
            // Don't advance the column count here
            lm.files.back().out_start.push_back(source_offset(out.size()));
            lm.files.back().in_start.push_back(source_offset(pos));
        } else if (is_num(s[pos])
                // Checked first: the other checks can read all of a long
                // statement
                && scan_hollerith_count(s, pos, col, line_length, n, h_pos)
                && (in_format_statement(out)
                    ? can_start_hollerith_descriptor(out)
                    : can_start_hollerith_constant(out))) {
            copy_hollerith_fixed_form(out, s, pos, col, line_length, n, h_pos,
                lm, c_preprocessor, diagnostics, !in_format_statement(out));
        } else {
            // Copy the character, but covert to lowercase
            out += tolower(s[pos]);
            pos++;
            col++;
        }
    }
    // not always a program end's with '\n', but when it does, copy it
    if (pos < s.size() && s[pos] == '\n') {
        out += s[pos];
        pos++;
    }
    return true;
}

// Copies columns 7..line_length of a fixed-form OpenMP directive line,
// preserving spaces and case (as expected by OMP_PRAGMA2), stripping trailing
// `!` comments outside string literals, ignoring text past `line_length`, and
// skipping CR characters. Sets `hit_line_length` to true if the line reached
// `line_length` before ending (so a following continuation joins directly
// without inserting a separating blank).
void copy_rest_of_omp_directive_line(std::string &out, const std::string &s,
        size_t &pos, LocationManager &lm, int &col, int line_length,
        bool &hit_line_length)
{
    hit_line_length = false;
    char quote = '\0';
    while (pos < s.size() && s[pos] != '\n') {
        if (past_line_length(col, line_length)) {
            hit_line_length = true;
            skip_rest_of_line(s, pos);
            out += '\n';
            return;
        }
        if (s[pos] == '\r') {
            pos++;
            lm.files.back().out_start.push_back(source_offset(out.size()));
            lm.files.back().in_start.push_back(source_offset(pos));
            continue;
        }
        if (quote != '\0') {
            bool last_col = col == line_length;
            out += s[pos];
            if (s[pos] == quote) {
                if (!last_col && pos + 1 < s.size() && s[pos + 1] == quote) {
                    pos++;
                    col++;
                    out += s[pos];
                } else {
                    quote = '\0';
                }
            }
            pos++;
            col++;
            continue;
        }
        if (s[pos] == '\'' || s[pos] == '"') {
            quote = s[pos];
            out += s[pos];
            pos++;
            col++;
            continue;
        }
        if (s[pos] == '!') {
            skip_rest_of_line(s, pos);
            out += '\n';
            return;
        }
        out += s[pos];
        pos++;
        col++;
    }
    hit_line_length = past_line_length(col, line_length);
    if (pos < s.size() && s[pos] == '\n') {
        out += '\n';
        pos++;
    }
}

// Checks that newlines are computed correctly
bool check_newlines(const std::string &s, const std::vector<uint32_t> &newlines) {
    std::vector<uint32_t> newlines2;
    for (uint32_t pos=0; pos < s.size(); pos++) {
        if (s[pos] == '\n') newlines2.push_back(pos);
    }
    if (newlines2.size() != newlines.size()) return false;
    for (size_t i=0; i < newlines2.size(); i++) {
        if (newlines2[i] != newlines[i]) return false;
    }
    return true;
}

bool prescan_into(std::string &out, const std::string &s, LocationManager &lm,
        bool fixed_form, int fixed_form_line_length, bool openmp,
        bool c_preprocessor, std::vector<std::filesystem::path> &include_dirs,
        diag::Diagnostics &diagnostics);

// Moves the locations of the diagnostics from `first` on by `offset`
void shift_diagnostics(diag::Diagnostics &diagnostics, size_t first,
        uint32_t offset)
{
    for (size_t i = first; i < diagnostics.diagnostics.size(); i++) {
        for (auto &label : diagnostics.diagnostics[i].labels) {
            for (auto &span : label.spans) {
                span.loc.first += offset;
                span.loc.last += offset;
            }
        }
    }
}

bool process_include(std::string& out, const std::string& s,
                     LocationManager& lm, size_t& pos, bool fixed_form,
                     int fixed_form_line_length, bool openmp,
                     bool c_preprocessor,
                     std::vector<std::filesystem::path> &include_dirs,
                     int &col, diag::Diagnostics &diagnostics)
{
    std::string include_filename;
    size_t quote_pos = pos;
    if (!parse_string(include_filename, s, pos, fixed_form,
            fixed_form_line_length, col, nullptr, lm.files.back(),
            c_preprocessor, diagnostics)) {
        // Map the current output position to the opening quote
        lm.files.back().out_start.push_back(source_offset(out.size()));
        lm.files.back().in_start.push_back(source_offset(quote_pos));
        Location loc;
        loc.first = source_offset(out.size());
        loc.last = source_offset(out.size());
        report_unterminated_literal(diagnostics, loc, col,
            fixed_form ? fixed_form_line_length : 0);
        return false;
    }
    include_filename = include_filename.substr(1, include_filename.size() - 2);

    bool file_found = false;
    std::string include = "";
    if (is_relative_path(include_filename)) {
        for (auto &path:include_dirs) {
            std::string filepath = join_paths({path.generic_string(), include_filename});
            file_found = read_file(filepath, include);
            if (file_found) {
                include_filename = filepath;
                break;
            }
        }
    } else {
        file_found = read_file(include_filename, include);
    }

    if (!file_found) {
        // Map the current output position to the opening quote. `pos` is a
        // position in the original code `s`, not in the output, so it
        // cannot be used as the location.
        lm.files.back().out_start.push_back(source_offset(out.size()));
        lm.files.back().in_start.push_back(source_offset(quote_pos));
        Location loc;
        loc.first = source_offset(out.size());
        loc.last = source_offset(out.size());
        diagnostics.add(diag::Diagnostic(
            "Include file '" + include_filename
            + "' not found. If an include path "
            "is available, please use the `-I` option to specify it.",
            diag::Level::Error, diag::Stage::Parser, {diag::Label("", {loc})}));
        return false;
    }

    LocationManager lm_tmp;
    {
        LocationManager::FileLocations fl;
        fl.in_filename = include_filename;
        lm_tmp.files.push_back(fl);
    }
    size_t n_diagnostics = diagnostics.diagnostics.size();
    std::string include_out;
    bool ok = prescan_into(include_out, include, lm_tmp, fixed_form,
        fixed_form_line_length, openmp, c_preprocessor, include_dirs,
        diagnostics);
    // The end of the INCLUDE file ends its last line, with or without a
    // final newline
    if (!include_out.empty() && include_out.back() != '\n') include_out += '\n';

    // The included code is an interval of its own, which maps into the
    // INCLUDE file with the locations collected in `lm_tmp`. This is also
    // done when the prescan of the INCLUDE file fails, with the code
    // prescanned so far, so that its errors are reported in that file: they
    // are located in its prescanned code, which starts at `out.size()`.
    lm.files.back().out_start.push_back(source_offset(out.size()));
    lm.files.back().in_start.push_back(source_offset(quote_pos));
    lm.files.back().include_intervals.push_back(
        source_offset(lm.files.back().out_start.size()-1));
    lm.files.back().includes.push_back(lm_tmp.files.back());
    shift_diagnostics(diagnostics, n_diagnostics, source_offset(out.size()));
    out += include_out;
    if (!ok) return false;
    while (pos < s.size() && s[pos] != '\n') pos++;
    lm.files.back().out_start.push_back(source_offset(out.size()));
    lm.files.back().in_start.push_back(source_offset(pos));
    return true;
}

bool is_include(const std::string &s, size_t pos) {
    while (pos < s.size() && (s[pos] == ' ' || s[pos] == '\t')) pos++;
    if (pos + 6 < s.size() && str_compare_ci(
            (const unsigned char*)&s[pos], "include")) {
        pos += 7;
        while (pos < s.size() && (s[pos] == ' ' || s[pos] == '\t')) pos++;
        if (pos < s.size() && ((s[pos] == '"') || (s[pos] == '\''))) {
            return true;
        } else {
            return false;
        }
    } else {
        return false;
    }
}

// Makes the range of the current file in `lm` hold every position in `out`
void cover_output(LocationManager &lm, const std::string &out)
{
    if (!lm.file_ends.empty() && lm.file_ends.back() < out.size()) {
        lm.file_ends.back() = source_offset(out.size());
    }
}

/*
The prescan phase includes:
- Removal of whitespace (fixed-form only)
- Joining of continuation lines
- Removal of comments and empty lines
- Handling of include statements
- Conversion to lowercase (fixed-form only)
- Handling of fixed-form column rules (columns 1–6 for labels/comments,
  text after column `fixed_form_line_length` ignored, see `past_line_length`)
*/
bool prescan_impl(std::string &out, const std::string &s, LocationManager &lm,
        bool fixed_form, int fixed_form_line_length, bool openmp,
        bool c_preprocessor, std::vector<std::filesystem::path> &include_dirs,
        diag::Diagnostics &diagnostics)
{
    if (fixed_form) {
        // `pos` is the position in the original code `s`
        // `out` is the final code (outcome)
        lm.get_newlines(s, lm.files.back().in_newlines);
        lm.files.back().out_start.push_back(0);
        lm.files.back().in_start.push_back(0);
        size_t pos = 0;
        /* Note:
         * This is a fixed-form prescanner, which:
         *
         *   * Removes all whitespace
         *   * Joins continuation lines
         *   * Removes comments and empty lines
         *   * Handles the first 6 columns
         *   * Converts to lowercase
         *   * Removes all CR characters
         *
         * features which are currently not yet implemented:
         *
         *   * Continuation lines after comment(s) or empty lines (they will be
         *     appended to the previous comment, and thus skipped)
         *
         * After the prescanner, the tokenizer is itself a recursive descent
         * parser that correctly identifies tokens so that the Bison
         * parser can parse it correctly.
         */
        bool in_omp_directive = false;
        bool omp_prev_hit_line_length = false;
        while (true) {
            const char *p = &s[pos];
            int col = 7;  // Valid after p is advanced to code begin
            bool ok = true;
            LineType lt = determine_line_type((const unsigned char*)p,
                fixed_form_line_length, openmp);
            if (*p == '#' && !is_line_marker(s, pos)) {
                lt = LineType::Directive;
            }
            switch (lt) {
                case LineType::Directive :
                    report_ignored_directive(s, pos, lm.files.back(),
                        c_preprocessor, diagnostics);
                    [[fallthrough]];
                case LineType::Comment : {
                    // Skip
                    skip_rest_of_line(s, pos);
                    lm.files.back().out_start.push_back(source_offset(out.size()));
                    lm.files.back().in_start.push_back(source_offset(pos));
                    break;
                }
                case LineType::CompilerDirective : {
                    if (prescan_fixed_form_compiler_directive(out, s, pos,
                            fixed_form_line_length, openmp, lm)) {
                        in_omp_directive = false;
                    }
                    break;
                }
                case LineType::OmpDirective : {
                    lm.files.back().out_start.push_back(source_offset(out.size()));
                    lm.files.back().in_start.push_back(source_offset(pos));
                    out += "!$omp ";
                    pos += 6;
                    copy_rest_of_omp_directive_line(out, s, pos, lm, col,
                        fixed_form_line_length, omp_prev_hit_line_length);
                    in_omp_directive = true;
                    break;
                }
                case LineType::OmpDirectiveContinuation : {
                    if (!in_omp_directive) {
                        skip_rest_of_line(s, pos);
                        lm.files.back().out_start.push_back(source_offset(out.size()));
                        lm.files.back().in_start.push_back(source_offset(pos));
                        break;
                    }
                    if (!out.empty() && out.back() == '\n') {
                        out.pop_back();
                    }
                    pos += 6;
                    if (!omp_prev_hit_line_length && !out.empty()
                            && out.back() != ' ' && out.back() != '\t'
                            && pos < s.size() && s[pos] != ' ' && s[pos] != '\t'
                            && s[pos] != '\n' && s[pos] != '\r') {
                        out += ' ';
                    }
                    auto &fl = lm.files.back();
                    while (!fl.out_start.empty() && fl.out_start.back() > out.size()) {
                        fl.out_start.pop_back();
                        fl.in_start.pop_back();
                    }
                    fl.out_start.push_back(source_offset(out.size()));
                    fl.in_start.push_back(source_offset(pos));
                    copy_rest_of_omp_directive_line(out, s, pos, lm, col,
                        fixed_form_line_length, omp_prev_hit_line_length);
                    break;
                }
                case LineType::Statement : {
                    in_omp_directive = false;
                    // Copy from column 7
                    pos += 6;
                    lm.files.back().out_start.push_back(source_offset(out.size()));
                    lm.files.back().in_start.push_back(source_offset(pos));
                    ok = copy_rest_of_line(out, s, pos, lm, col,
                        fixed_form_line_length, c_preprocessor, diagnostics);
                    break;
                }
                case LineType::StatementTab : {
                    in_omp_directive = false;
                    // Skip leading spaces and the tab in columns 1-6
                    while (s[pos] == ' ') pos++;
                    pos += 1;
                    lm.files.back().out_start.push_back(source_offset(out.size()));
                    lm.files.back().in_start.push_back(source_offset(pos));
                    ok = copy_rest_of_line(out, s, pos, lm, col,
                        fixed_form_line_length, c_preprocessor, diagnostics);
                    break;
                }
                case LineType::LabeledStatement : {
                    in_omp_directive = false;
                    // Copy the label
                    copy_label(out, s, pos);
                    // Copy from column 7
                    lm.files.back().out_start.push_back(source_offset(out.size()));
                    lm.files.back().in_start.push_back(source_offset(pos));
                    ok = copy_rest_of_line(out, s, pos, lm, col,
                        fixed_form_line_length, c_preprocessor, diagnostics);
                    break;
                }
                case LineType::Continuation : {
                    in_omp_directive = false;
                    // Append from column 7 to previous line
                    out = out.substr(0, out.size()-1); // Remove the last '\n'
                    pos += 6;
                    lm.files.back().out_start.push_back(source_offset(out.size()));
                    lm.files.back().in_start.push_back(source_offset(pos));
                    ok = copy_rest_of_line(out, s, pos, lm, col,
                        fixed_form_line_length, c_preprocessor, diagnostics);
                    break;
                }
                case LineType::ContinuationTab : {
                    in_omp_directive = false;
                    // Append from after `<spaces><tab><digit>` to previous line
                    if (!out.empty() && out.back() == '\n') {
                        out.pop_back(); // Remove the last '\n'
                    }
                    while (s[pos] == ' ') pos++;
                    pos += 2;
                    lm.files.back().out_start.push_back(source_offset(out.size()));
                    lm.files.back().in_start.push_back(source_offset(pos));
                    ok = copy_rest_of_line(out, s, pos, lm, col,
                        fixed_form_line_length, c_preprocessor, diagnostics);
                    break;
                }
                case LineType::Include: {
                    in_omp_directive = false;
                    while (pos < s.size() && (s[pos] == ' ' || s[pos] == '\t')) pos++;
                    LCOMPILERS_ASSERT(str_compare_ci(
                        (const unsigned char*)&s[pos], "include"));
                    pos += 7;
                    while (pos < s.size() && (s[pos] == ' ' || s[pos] == '\t')) pos++;
                    LCOMPILERS_ASSERT(pos < s.size() && ((s[pos] == '"') || (s[pos] == '\'')));
                    if (!process_include(out, s, lm, pos, fixed_form,
                            fixed_form_line_length, openmp, c_preprocessor,
                            include_dirs, col, diagnostics)) {
                        return false;
                    }
                    break;
                }
                case LineType::EndOfFile : {
                    break;
                }
            };
            if (!ok) {
                return false;
            }
            if (lt == LineType::EndOfFile) break;
        }
        lm.files.back().in_start.push_back(source_offset(pos));
        lm.files.back().out_start.push_back(source_offset(out.size()));
        return true;
    } else {
         // `pos` is the position in the original code `s`
        // `out` is the final code (outcome)
        lm.files.back().out_start.push_back(0);
        lm.files.back().in_start.push_back(0);
        size_t pos = 0;
        bool in_comment = false, newline = true;
        // keeps track of whether we're in a string or not
        bool in_string = false;
        // if `in_string` is true, keeps track of the quote
        // used for that string
        char quote = '\0';
        out.reserve(s.size());
        while (pos < s.size()) {
            if (!newline) {
                // Fast path: characters that cannot change the prescanner
                // state are copied in one go
                size_t run = pos;
                if (in_comment) {
                    while (run < s.size() && s[run] != '\n' && s[run] != '&') run++;
                } else {
                    while (run < s.size() && s[run] != '\n' && s[run] != '&'
                            && s[run] != '!' && s[run] != '\'' && s[run] != '"') run++;
                }
                if (run > pos) {
                    out.append(s, pos, run-pos);
                    pos = run;
                    continue;
                }
            }
            is_within_string(s, pos, quote, in_comment, in_string);
            if (newline && is_include(s, pos)) {
                int col = 0; // doesn't matter
                while (pos < s.size() && (s[pos] == ' ' || s[pos] == '\t')) pos++;
                LCOMPILERS_ASSERT(pos + 6 < s.size() && str_compare_ci(
                    (const unsigned char*)&s[pos], "include"))
                pos += 7;
                while (pos < s.size() && (s[pos] == ' ' || s[pos] == '\t')) pos++;
                LCOMPILERS_ASSERT(pos < s.size() && ((s[pos] == '"') || (s[pos] == '\'')));
                if (!process_include(out, s, lm, pos, fixed_form,
                        fixed_form_line_length, openmp, c_preprocessor,
                        include_dirs, col, diagnostics)) {
                    return false;
                }
                // The INCLUDE line can be the last line, without a newline
                if (pos >= s.size()) break;
            }
            newline = false;
            if (s[pos] == '!' && !in_string) in_comment = true;
            if (in_comment && s[pos] == '\n') in_comment = false;
            // `&` starts a continuation if it is the last non-blank character
            // on the line, or (outside a string) if it is followed by a
            // trailing comment. Inside a string `!` never starts a comment,
            // so `&!` must be kept verbatim there.
            if (!in_comment && s[pos] == '&' && (next_nonspace_character(s,pos) == '\n'
                    || (!in_string && next_nonspace_character(s,pos) == '!'))) {
                size_t pos2=pos+1;
                bool ws_or_comment = false;
                cont1(s, pos2, in_string, ws_or_comment,
                    lm.files.back(), c_preprocessor, diagnostics);
                if (ws_or_comment && pos2 > 0 && s[pos2-1] == '\n') {
                    lm.files.back().in_newlines.push_back(source_offset(pos2-1));
                }
                size_t line_start = pos2;
                while (ws_or_comment && pos2 < s.size()) {
                    line_start = pos2;
                    cont1(s, pos2, in_string, ws_or_comment,
                        lm.files.back(), c_preprocessor, diagnostics);
                    if (ws_or_comment && pos2 > 0 && s[pos2-1] == '\n') {
                        lm.files.back().in_newlines.push_back(source_offset(pos2-1));
                    }
                }
                if (pos2 < s.size() && s[pos2] == '&') {
                    // Leading `&` on the continuation line: resume immediately
                    // after it (allows splitting lexical tokens across lines).
                    pos = pos2 + 1;
                } else if (!in_string && pos2 < s.size()) {
                    // F2018 6.3.2.4: without a leading `&`, continuation in a
                    // non-character context resumes at character position 1 of
                    // the continuation line, keeping leading blanks.
                    pos = line_start;
                } else {
                    pos = pos2;
                }
                // Start a new interval (just the starts, the size will be
                // filled in later)
                lm.files.back().out_start.push_back(source_offset(out.size()));
                lm.files.back().in_start.push_back(source_offset(pos));
                continue;
            } else {
                if (s[pos] == '\n') {
                    lm.files.back().in_newlines.push_back(source_offset(pos));
                    newline = true;
                }
            }
            out += s[pos];
            pos++;
        }
        // set the size of the last interval
    //    lm.in_size.push_back(pos-lm.in_start[lm.in_start.size()-1]);

        LCOMPILERS_ASSERT(check_newlines(s, lm.files.back().in_newlines))

        // Add the position of EOF as the last \n, whether or not the original
        // file has it
        lm.files.back().in_start.push_back(source_offset(pos));
        lm.files.back().out_start.push_back(source_offset(out.size()));
        return true;
    }
}

// OpenMP conditional compilation: replaces the conditional compilation
// sentinel by two blanks so that the line is compiled (and continued) like
// any other line. Directives (`!$omp`, `c$omp`, `*$omp`) are kept. The length
// is unchanged, so locations stay valid.
// - Free form: first nonblank characters are `!$` followed by a blank, `&`, or
//   end of line.
// - Fixed form: columns 1-2 are `!$`, `c$`, `C$`, or `*$` followed by valid
//   fixed-form columns 3-6 (spaces/label/tab; not `!$omp`, `c$Id:`, etc.).
std::string enable_omp_conditional_lines(const std::string &s, bool fixed_form)
{
    std::string r = s;
    size_t pos = utf8_bom_size(r);
    while (pos < r.size()) {
        if (fixed_form) {
            if (fixed_form_omp_sentinel_len(
                    reinterpret_cast<const unsigned char *>(&r[pos])) == 2) {
                r[pos] = ' ';
                r[pos + 1] = ' ';
            }
        } else {
            while (pos < r.size() && (r[pos] == ' ' || r[pos] == '\t')) pos++;
            if (pos + 1 < r.size() && r[pos] == '!' && r[pos+1] == '$') {
                char c = pos + 2 < r.size() ? r[pos+2] : '\n';
                if (c == ' ' || c == '\t' || c == '&' || c == '\n' || c == '\r') {
                    r[pos] = ' ';
                    r[pos+1] = ' ';
                }
            }
        }
        while (pos < r.size() && r[pos] != '\n') pos++;
        pos++;
    }
    return r;
}

// Prescans `s` into `out`. Returns false on an error, with the code
// prescanned before it in `out`.
bool prescan_into(std::string &out, const std::string &s, LocationManager &lm,
        bool fixed_form, int fixed_form_line_length, bool openmp,
        bool c_preprocessor, std::vector<std::filesystem::path> &include_dirs,
        diag::Diagnostics &diagnostics)
{
    if (!lm.files.back().preprocessor) {
        record_line_directives(s, lm.files.back());
    }
    if (openmp) {
        return prescan_impl(out, enable_omp_conditional_lines(s, fixed_form), lm,
            fixed_form, fixed_form_line_length, openmp, c_preprocessor,
            include_dirs, diagnostics);
    }
    return prescan_impl(out, s, lm, fixed_form, fixed_form_line_length,
        openmp, c_preprocessor, include_dirs, diagnostics);
}

Result<std::string> prescan(const std::string &s, LocationManager &lm,
        bool fixed_form, int fixed_form_line_length, bool openmp,
        bool c_preprocessor, std::vector<std::filesystem::path> &include_dirs,
        diag::Diagnostics &diagnostics)
{
    std::string out;
    bool ok = prescan_into(out, s, lm, fixed_form, fixed_form_line_length,
        openmp, c_preprocessor, include_dirs, diagnostics);
    cover_output(lm, out);
    if (!ok) return Error();
    return out;
}



#define T(tk, name) case (yytokentype::tk) : return name;

std::string token2text(const int token)
{
    if (0 < token && token < 256) {
        char t = token;
        return std::string(&t, 1);
    }
    switch (token) {
        T(END_OF_FILE, "end of file")
        T(TK_NEWLINE, "newline")
        T(TK_NAME, "identifier")
        T(TK_DEF_OP, "defined operator")
        T(TK_INTEGER, "integer")
        T(TK_REAL, "real")
        T(TK_BOZ_CONSTANT, "BOZ constant")
        T(TK_HOLLERITH, "Hollerith constant")

        T(TK_PLUS, "+")
        T(TK_MINUS, "-")
        T(TK_STAR, "*")
        T(TK_SLASH, "/")
        T(TK_COLON, ":")
        T(TK_SEMICOLON, ";")
        T(TK_COMMA, ",")
        T(TK_EQUAL, "=")
        T(TK_LPAREN, "(")
        T(TK_RPAREN, ")")
        T(TK_LBRACKET, "[")
        T(TK_RBRACKET, "]")
        T(TK_LBRACE, "{")
        T(TK_RBRACE, "}")
        T(TK_RBRACKET_OLD, "/)")
        T(TK_PERCENT, "%")
        T(TK_VBAR, "|")
        T(TK_QUESTION, "?")
        T(TK_NIL, ".nil.")

        T(TK_STRING, "string")
        T(TK_COMMENT, "comment")
        T(TK_EOLCOMMENT, "end of line comment")
        T(TK_LABEL, "label")
        T(TK_PRAGMA_DECL, "pragma declare")
        T(TK_OMP, "pragma")
        T(TK_OMP_END, "pragma end")

        T(TK_DBL_DOT, "..")
        T(TK_DBL_COLON, "::")
        T(TK_COLON_EQUAL, ":=")
        T(TK_POW, "**")
        T(TK_CONCAT, "//")
        T(TK_ARROW, "=>")

        T(TK_EQ, "==")
        T(TK_NE, "!=")
        T(TK_LT, "<")
        T(TK_LE, "<=")
        T(TK_GT, ">")
        T(TK_GE, ">=")

        T(TK_NOT, ".not.")
        T(TK_AND, ".and.")
        T(TK_OR, ".or.")
        T(TK_EQV, ".eqv.")
        T(TK_NEQV, ".neqv.")
        T(TK_XOR, ".xor.")

        T(TK_TRUE, ".true.")
        T(TK_FALSE, ".false.")

        T(TK_FORMAT, "format")

        T(KW_ABSTRACT, "abstract")
        T(KW_ALL, "all")
        T(KW_ALLOCATABLE, "allocatable")
        T(KW_ALLOCATE, "allocate")
        T(KW_ASSIGN, "assign")
        T(KW_ASSIGNMENT, "assignment")
        T(KW_ASSOCIATE, "associate")
        T(KW_ASYNCHRONOUS, "asynchronous")
        T(KW_BACKSPACE, "backspace")
        T(KW_BIND, "bind")
        T(KW_BLOCK, "block")
        T(KW_BYTE, "byte")
        T(KW_CALL, "call")
        T(KW_CASE, "case")
        T(KW_CHANGE, "change")
        T(KW_CHANGE_TEAM, "changeteam")
        T(KW_CHARACTER, "character")
        T(KW_CLASS, "class")
        T(KW_CLOSE, "close")
        T(KW_CODIMENSION, "codimension")
        T(KW_COMMON, "common")
        T(KW_COMPLEX, "complex")
        T(KW_CONCURRENT, "concurrent")
        T(KW_CONTAINS, "contains")
        T(KW_CONTIGUOUS, "contiguous")
        T(KW_CONTINUE, "continue")
        T(KW_CRITICAL, "critical")
        T(KW_CYCLE, "cycle")
        T(KW_DATA, "data")
        T(KW_DEALLOCATE, "deallocate")
        T(KW_DEFAULT, "default")
        T(KW_DEFERRED, "deferred")
        T(KW_DICT, "_lfortran_dict")
        T(KW_DIMENSION, "dimension")
        T(KW_DO, "do")
        T(KW_DOWHILE, "dowhile")
        T(KW_DOUBLE, "double")
        T(KW_DOUBLE_PRECISION, "doubleprecision")
        T(KW_DOUBLE_COMPLEX, "doublecomplex")
        T(KW_ELEMENTAL, "elemental")
        T(KW_ELSE, "else")
        T(KW_ELSEIF, "elseif")
        T(KW_ELSEWHERE, "elsewhere")

        T(KW_END, "end")
        T(KW_END_DO, "end do")
        T(KW_ENDDO, "enddo")
        T(KW_END_IF, "end if")
        T(KW_ENDIF, "endif")
        T(KW_END_INTERFACE, "end interface")
        T(KW_ENDINTERFACE, "endinterface")
        T(KW_END_TYPE, "end type")
        T(KW_ENDTYPE, "endtype")
        T(KW_END_PROGRAM, "end program")
        T(KW_ENDPROGRAM, "endprogram")
        T(KW_END_MODULE, "end module")
        T(KW_ENDMODULE, "endmodule")
        T(KW_END_SUBMODULE, "end submodule")
        T(KW_ENDSUBMODULE, "endsubmodule")
        T(KW_END_BLOCK, "end block")
        T(KW_ENDBLOCK, "endblock")
        T(KW_END_BLOCK_DATA, "end block data")
        T(KW_ENDBLOCKDATA, "endblockdata")
        T(KW_BLOCKDATA, "blockdata")
        T(KW_END_SUBROUTINE, "end subroutine")
        T(KW_ENDSUBROUTINE, "endsubroutine")
        T(KW_END_FUNCTION, "end function")
        T(KW_ENDFUNCTION, "endfunction")
        T(KW_END_PROCEDURE, "end procedure")
        T(KW_ENDPROCEDURE, "endprocedure")
        T(KW_END_ENUM, "end enum")
        T(KW_ENDENUM, "endenum")
        T(KW_END_SELECT, "end select")
        T(KW_ENDSELECT, "endselect")
        T(KW_END_ASSOCIATE, "end associate")
        T(KW_ENDASSOCIATE, "endassociate")
        T(KW_END_FORALL, "end forall")
        T(KW_ENDFORALL, "endforall")
        T(KW_END_WHERE, "end where")
        T(KW_ENDWHERE, "endwhere")
        T(KW_END_CRITICAL, "end critical")
        T(KW_ENDCRITICAL, "endcritical")
        T(KW_END_FILE, "end file")
        T(KW_ENDFILE, "endfile")
        T(KW_END_TEAM, "end team")
        T(KW_ENDTEAM, "endteam")
        T(KW_END_UNION_TYPE, "end _lfortran_union_type")

        T(KW_ENTRY, "entry")
        T(KW_ENUM, "enum")
        T(KW_ENUMERATOR, "enumerator")
        T(KW_EQUIVALENCE, "equivalence")
        T(KW_ERRMSG, "errmsg")
        T(KW_ERROR, "error")
        T(KW_EVENT, "event")
        T(KW_NOTIFY, "notify")
        T(KW_EXIT, "exit")
        T(KW_EXTENDS, "extends")
        T(KW_EXTENSIBLE, "extensible")
        T(KW_EXTERNAL, "external")
        T(KW_FILE, "file")
        T(KW_FINAL, "final")
        T(KW_FLUSH, "flush")
        T(KW_FORALL, "forall")
        T(KW_FORMATTED, "formatted")
        T(KW_FORM, "form")
        T(KW_FORM_TEAM, "formteam")
        T(KW_FUNCTION, "function")
        T(KW_GENERIC, "generic")
        T(KW_GO, "go")
        T(KW_GOTO, "goto")
        T(KW_IF, "if")
        T(KW_IMAGES, "images")
        T(KW_IMPLICIT, "implicit")
        T(KW_IMPORT, "import")
        T(KW_IMPURE, "impure")
        T(KW_IN, "in")
        T(KW_IN_OUT, "in out")
        T(KW_INCLUDE, "include")
        T(KW_INOUT, "inout")
        T(KW_INQUIRE, "inquire")
        T(KW_INSTANTIATE, "instantiate")
        T(KW_INTEGER, "integer")
        T(KW_INTENT, "intent")
        T(KW_INTERFACE, "interface")
        T(KW_INTRINSIC, "intrinsic")
        T(KW_IS, "is")
        T(KW_KIND, "kind")
        T(KW_LEN, "len")
        T(KW_LIST, "_lfortran_list")
        T(KW_LOCAL, "local")
        T(KW_LOCAL_INIT, "local_init")
        T(KW_LOGICAL, "logical")
        T(KW_MEMORY, "memory")
        T(KW_MODULE, "module")
        T(KW_MOLD, "mold")
        T(KW_NAME, "name")
        T(KW_NAMELIST, "namelist")
        T(KW_NEW_INDEX, "new_index")
        T(KW_NOPASS, "nopass")
        T(KW_NON_INTRINSIC, "non_intrinsic")
        T(KW_NON_OVERRIDABLE, "non_overridable")
        T(KW_NON_RECURSIVE, "non_recursive")
        T(KW_NONE, "none")
        T(KW_NULLIFY, "nullify")
        T(KW_ONLY, "only")
        T(KW_OPEN, "open")
        T(KW_OPERATOR, "operator")
        T(KW_OPTIONAL, "optional")
        T(KW_OUT, "out")
        T(KW_PARAMETER, "parameter")
        T(KW_PASS, "pass")
        T(KW_PAUSE, "pause")
        T(KW_POINTER, "pointer")
        T(KW_POST, "post")
        T(KW_PRECISION, "precision")
        T(KW_PRINT, "print")
        T(KW_PRIVATE, "private")
        T(KW_PROCEDURE, "procedure")
        T(KW_PROGRAM, "program")
        T(KW_PROTECTED, "protected")
        T(KW_PUBLIC, "public")
        T(KW_PURE, "pure")
        T(KW_QUIET, "quiet")
        T(KW_RANK, "rank")
        T(KW_READ, "read")
        T(KW_REAL, "real")
        T(KW_RECURSIVE, "recursive")
        T(KW_REDUCE, "reduce")
        T(KW_REQUIREMENT, "requirement")
        T(KW_REQUIRE, "require")
        T(KW_RESULT, "result")
        T(KW_RETURN, "return")
        T(KW_REWIND, "rewind")
        T(KW_SAVE, "save")
        T(KW_SELECT, "select")
        T(KW_SELECT_CASE, "selectcase")
        T(KW_SELECT_RANK, "selectrank")
        T(KW_SELECT_TYPE, "selecttype")
        T(KW_SEQUENCE, "sequence")
        T(KW_SET, "_lfortran_set")
        T(KW_SHARED, "shared")
        T(KW_SOURCE, "source")
        T(KW_STAT, "stat")
        T(KW_STOP, "stop")
        T(KW_SUBMODULE, "submodule")
        T(KW_SUBROUTINE, "subroutine")
        T(KW_SYNC, "sync")
        T(KW_SYNC_ALL, "syncall")
        T(KW_SYNC_IMAGES, "synimages")
        T(KW_SYNC_MEMORY, "syncmemory")
        T(KW_SYNC_TEAM, "syncteam")
        T(KW_TARGET, "target")
        T(KW_TEAM, "team")
        T(KW_TEAM_NUMBER, "team_number")
        T(KW_TEMPLATE, "template")
        T(KW_THEN, "then")
        T(KW_TO, "to")
        T(KW_TUPLE, "_lfortran_tuple")
        T(KW_TYPE, "type")
        T(KW_UNFORMATTED, "unformatted")
        T(KW_UNION_TYPE, "_lfortran_union_type")
        T(KW_USE, "use")
        T(KW_VALUE, "value")
        T(KW_VOLATILE, "volatile")
        T(KW_WAIT, "wait")
        T(KW_WHERE, "where")
        T(KW_WHILE, "while")
        T(KW_WRITE, "write")
        default : {
            std::cout << "TOKEN: " << token << std::endl;
            throw LCompilersException("Token conversion not implemented yet.");
        }
    }
}

void Parser::handle_yyerror(const Location &loc, const std::string &msg)
{
    std::string message;
    if (msg == "syntax is ambiguous") {
        message = "Internal Compiler Error: syntax is ambiguous in the parser";
    } else if (msg == "syntax error") {
        int token;
        std::string token_str;
        // Determine the unexpected token's type:
        if (this->fixed_form) {
            unsigned int invalid_token = this->f_tokenizer.token_pos;
            if (invalid_token == 0 || invalid_token > f_tokenizer.tokens.size()) {
                message = "unknown error";
                if (this->continue_compilation) {
                    diag.add(diag::Diagnostic(
                        message,
                        diag::Level::Error, diag::Stage::Parser, {diag::Label("", {loc})}));
                } else {
                    diag.add(diag::Diagnostic(
                        message,
                        diag::Level::Error, diag::Stage::Parser, {diag::Label("", {loc})}));
                    throw parser_local::ParserAbort();
                }
            }
            invalid_token--;
            LCOMPILERS_ASSERT(invalid_token < f_tokenizer.tokens.size())
            LCOMPILERS_ASSERT(invalid_token < f_tokenizer.locations.size())
            token = f_tokenizer.tokens[invalid_token];
            Location loc = f_tokenizer.locations[invalid_token];
            token_str = f_tokenizer.token_at_loc(loc);
        } else {
            LFortran::YYSTYPE yylval_;
            YYLTYPE yyloc_;
            this->m_tokenizer.cur = this->m_tokenizer.tok;
            token = this->m_tokenizer.lex(this->m_a, yylval_, yyloc_, diag, this->continue_compilation);
            token_str = this->m_tokenizer.token();
        }
        // Create a nice error message
        if (token == yytokentype::END_OF_FILE) {
            message =  "End of file is unexpected here";
        } else if (token == yytokentype::TK_NEWLINE) {
            message =  "Newline is unexpected here";
        } else {
            std::string token_type = token2text(token);
            if (token_str == token_type || token_str.size() == 0) {
                message =  "Token '" + token_type + "' is unexpected here";
            } else {
                message =  "Token '" + token_str + "' (of type '" + token2text(token) + "') is unexpected here";
            }
        }
    } else if (msg == "memory exhausted") {
        message = "Internal Compiler Error: parser memory exhausted";
    } else {
        message = "Internal Compiler Error: parser returned unknown error";
    }
    if (this->continue_compilation) {
        diag.add(diag::Diagnostic(
            message,
            diag::Level::Error, diag::Stage::Parser, {diag::Label("", {loc})}));
    } else {
        diag.add(diag::Diagnostic(
            message,
            diag::Level::Error, diag::Stage::Parser, {diag::Label("", {loc})}));
        throw parser_local::ParserAbort();
    }
}

} // namespace LCompilers::LFortran
