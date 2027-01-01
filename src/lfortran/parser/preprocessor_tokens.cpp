#include <cctype>

#include <libasr/assert.h>
#include <lfortran/parser/preprocessor_internal.h>

namespace LCompilers::LFortran::cpp_detail {

const unsigned char *skip_directive_space(const unsigned char *&cur) {
    for (;;) {
        if (is_directive_blank(*cur)) {
            cur++;
        } else if (cur[0] == '/' && cur[1] == '*') {
            const unsigned char *comment = cur;
            cur += 2;
            while (*cur != '\0' && !(cur[0] == '*' && cur[1] == '/')) cur++;
            if (*cur == '\0') return comment;
            cur += 2;
        } else {
            return nullptr;
        }
    }
}

const unsigned char *identifier_end(const unsigned char *name) {
    if (!(std::isalpha(*name) || *name == '_')) return name;
    while (std::isalnum(*name) || *name == '_') name++;
    return name;
}

[[noreturn]] void macro_name_error(const unsigned char *string_start,
        const unsigned char *name, const std::string &directive) {
    Location loc;
    loc.first = source_offset(name - string_start);
    loc.last = loc.first;
    if (*name == '\n' || *name == '\0') {
        throw PreprocessorError("no macro name given in #" + directive
            + " directive", loc);
    }
    throw PreprocessorError("macro names must be identifiers", loc);
}

const unsigned char *directive_end(const unsigned char *string_start,
        const unsigned char *rest, const unsigned char *&cur,
        std::string *text) {
    auto finish = [&](const unsigned char *rest_end) {
        if (text) {
            size_t last = text->find_last_not_of(directive_blanks);
            if (last == std::string::npos) {
                text->clear();
            } else {
                text->erase(last + 1);
            }
        }
        return rest_end;
    };
    cur = rest;
    for (;;) {
        if (*cur == '\0') {
            return finish(cur);
        }
        if (*cur == '\n') {
            const unsigned char *nl = cur++;
            return finish(nl);
        }
        if (*cur == '"' || *cur == '\'') {
            const unsigned char *start = cur;
            unsigned char quote = *cur++;
            while (*cur != '\0' && *cur != '\n' && *cur != quote) {
                if (*cur == '\\' && cur[1] != '\0' && cur[1] != '\n') {
                    cur += 2;
                } else {
                    cur++;
                }
            }
            if (*cur == quote) cur++;
            if (text) text->append(reinterpret_cast<const char *>(start), cur - start);
            continue;
        }
        if (is_directive_blank(*cur) || (cur[0] == '/' && cur[1] == '*')) {
            const unsigned char *start = cur;
            bool saw_comment = false;
            for (;;) {
                if (is_directive_blank(*cur)) {
                    cur++;
                } else if (cur[0] == '/' && cur[1] == '*') {
                    saw_comment = true;
                    const unsigned char *comment_start = cur;
                    cur += 2;
                    while (*cur != '\0' && !(cur[0] == '*' && cur[1] == '/')) cur++;
                    if (*cur == '\0') {
                        Location loc;
                        loc.first = source_offset(comment_start - string_start);
                        loc.last = loc.first;
                        throw PreprocessorError("Unterminated comment", loc);
                    }
                    cur += 2;
                } else {
                    break;
                }
            }
            if (text) {
                if (saw_comment) {
                    *text += ' ';
                } else {
                    text->append(reinterpret_cast<const char *>(start), cur - start);
                }
            }
            continue;
        }
        if (text) text->push_back(static_cast<char>(*cur));
        cur++;
    }
}

std::string token_kind_to_string(PPTokenKind kind) {
    switch (kind) {
        case PPTokenKind::Eof:      return "end of line";
        case PPTokenKind::Name:     return "name";
        case PPTokenKind::Integer:  return "integer";
        case PPTokenKind::Char:     return "character";
        case PPTokenKind::String:   return "string";
        case PPTokenKind::And:      return "&&";
        case PPTokenKind::Or:       return "||";
        case PPTokenKind::Neg:      return "!";
        case PPTokenKind::LParen:   return "(";
        case PPTokenKind::RParen:   return ")";
        case PPTokenKind::Lt:       return "<";
        case PPTokenKind::Gt:       return ">";
        case PPTokenKind::Lte:      return "<=";
        case PPTokenKind::Gte:      return ">=";
        case PPTokenKind::Ne:       return "/=";
        case PPTokenKind::Eq:       return "==";
        case PPTokenKind::Plus:     return "+";
        case PPTokenKind::Minus:    return "-";
        case PPTokenKind::Mul:      return "*";
        case PPTokenKind::Div:      return "/";
        case PPTokenKind::Percent:  return "%";
        case PPTokenKind::LShift:   return "<<";
        case PPTokenKind::RShift:   return ">>";
        case PPTokenKind::BitAnd:   return "&";
        case PPTokenKind::BitOr:    return "|";
        case PPTokenKind::BitXor:   return "^";
        case PPTokenKind::BitNot:   return "~";
        case PPTokenKind::Question: return "?";
        case PPTokenKind::Colon:    return ":";
        case PPTokenKind::Comma:    return ",";
        case PPTokenKind::Hash:     return "#";
        case PPTokenKind::HashHash: return "##";
        case PPTokenKind::Space:    return " ";
        case PPTokenKind::Newline:  return "\n";
        case PPTokenKind::Other:    return "other";
    }
    return "";
}

namespace {

bool is_ident_start(unsigned char c) {
    return std::isalpha(c) || c == '_';
}

bool is_oct_digit(unsigned char c) { return c >= '0' && c <= '7'; }
bool is_bin_digit(unsigned char c) { return c == '0' || c == '1'; }

// Scans an integer literal with optional `_` separators and C suffix (u/U/l/L/ll/LL)
// for `#if` expressions.
void scan_expr_integer(const unsigned char *&cur) {
    if (cur[0] == '0' && (cur[1] == 'x' || cur[1] == 'X')
            && (std::isxdigit(cur[2]) || (cur[2] == '_' && std::isxdigit(cur[3])))) {
        cur += 2;
        while (std::isxdigit(*cur) || (*cur == '_' && std::isxdigit(cur[1]))) {
            cur += (*cur == '_') ? 2 : 1;
        }
    } else if (cur[0] == '0' && (cur[1] == 'o' || cur[1] == 'O')
            && (is_oct_digit(cur[2]) || (cur[2] == '_' && is_oct_digit(cur[3])))) {
        cur += 2;
        while (is_oct_digit(*cur) || (*cur == '_' && is_oct_digit(cur[1]))) {
            cur += (*cur == '_') ? 2 : 1;
        }
    } else if (cur[0] == '0' && (cur[1] == 'b' || cur[1] == 'B')
            && (is_bin_digit(cur[2]) || (cur[2] == '_' && is_bin_digit(cur[3])))) {
        cur += 2;
        while (is_bin_digit(*cur) || (*cur == '_' && is_bin_digit(cur[1]))) {
            cur += (*cur == '_') ? 2 : 1;
        }
    } else {
        while (std::isdigit(*cur)) cur++;
    }
    // Optional integer suffix: [uU] ([lL] | ll | LL)? | ([lL] | ll | LL) [uU]?
    auto consume_long = [&]() {
        if ((cur[0] == 'l' && cur[1] == 'l') || (cur[0] == 'L' && cur[1] == 'L')) {
            cur += 2;
            return true;
        }
        if (cur[0] == 'l' || cur[0] == 'L') {
            cur += 1;
            return true;
        }
        return false;
    };
    if (*cur == 'u' || *cur == 'U') {
        cur++;
        consume_long();
    } else if (consume_long()) {
        if (*cur == 'u' || *cur == 'U') cur++;
    }
}

PPToken make_token(PPTokenKind kind, const unsigned char *string_start,
        const unsigned char *ws_start, const unsigned char *tok_start,
        const unsigned char *tok_end) {
    PPToken t;
    t.kind = kind;
    t.text = slice(tok_start, tok_end);
    t.ws_first = source_offset(ws_start - string_start);
    t.loc.first = source_offset(tok_start - string_start);
    t.loc.last = (kind == PPTokenKind::Eof || tok_end == tok_start)
        ? t.loc.first
        : source_offset(tok_end - 1 - string_start);
    return t;
}

} // namespace

PPToken lex_next_pp_token(const unsigned char *string_start,
        const unsigned char *&cur, PPTokenMode mode) {
    const unsigned char *ws_start = cur;

    if (mode == PPTokenMode::Expr) {
        // Skip horizontal blanks, // comments, and /* */ comments
        for (;;) {
            if (is_directive_blank(*cur)) {
                cur++;
            } else if (cur[0] == '/' && cur[1] == '/') {
                cur += 2;
                while (*cur != '\0' && *cur != '\n') cur++;
            } else if (cur[0] == '/' && cur[1] == '*') {
                const unsigned char *comment_start = cur;
                cur += 2;
                while (*cur != '\0' && !(cur[0] == '*' && cur[1] == '/')) cur++;
                if (*cur == '\0') {
                    Location loc;
                    loc.first = source_offset(comment_start - string_start);
                    loc.last = loc.first;
                    throw PreprocessorError("Unterminated comment", loc);
                }
                cur += 2;
            } else {
                break;
            }
        }
        const unsigned char *tok = cur;
        if (*cur == '\0') {
            return make_token(PPTokenKind::Eof, string_start, ws_start, tok, cur);
        }
        if (*cur == '\n') {
            cur++;
            return make_token(PPTokenKind::Eof, string_start, ws_start, tok, cur);
        }
        if (is_ident_start(*cur)) {
            cur = identifier_end(cur);
            return make_token(PPTokenKind::Name, string_start, ws_start, tok, cur);
        }
        if (std::isdigit(*cur)) {
            scan_expr_integer(cur);
            return make_token(PPTokenKind::Integer, string_start, ws_start, tok, cur);
        }
        if (*cur == '"' || *cur == '\'') {
            unsigned char quote = *cur;
            const unsigned char *p = cur + 1;
            while (*p != '\0' && *p != '\n' && *p != quote) {
                if (*p == '\\' && p[1] != '\0' && p[1] != '\n') {
                    p += 2;
                } else {
                    p++;
                }
            }
            if (*p == quote) {
                cur = p + 1;
                PPTokenKind kind = (quote == '\'')
                    ? PPTokenKind::Char
                    : PPTokenKind::String;
                return make_token(kind, string_start, ws_start, tok, cur);
            }
            cur++;
            return make_token(PPTokenKind::Other, string_start, ws_start, tok, cur);
        }
        // Two-character operators
        unsigned char c0 = cur[0], c1 = cur[1];
        PPTokenKind two = PPTokenKind::Other;
        if (c0 == '&' && c1 == '&') two = PPTokenKind::And;
        else if (c0 == '|' && c1 == '|') two = PPTokenKind::Or;
        else if (c0 == '<' && c1 == '<') two = PPTokenKind::LShift;
        else if (c0 == '>' && c1 == '>') two = PPTokenKind::RShift;
        else if (c0 == '<' && c1 == '=') two = PPTokenKind::Lte;
        else if (c0 == '>' && c1 == '=') two = PPTokenKind::Gte;
        else if (c0 == '=' && c1 == '=') two = PPTokenKind::Eq;
        else if ((c0 == '!' || c0 == '/') && c1 == '=') two = PPTokenKind::Ne;
        else if (c0 == '#' && c1 == '#') two = PPTokenKind::HashHash;
        if (two != PPTokenKind::Other) {
            cur += 2;
            return make_token(two, string_start, ws_start, tok, cur);
        }
        // Single-character operators
        cur++;
        switch (c0) {
            case '+': return make_token(PPTokenKind::Plus, string_start, ws_start, tok, cur);
            case '-': return make_token(PPTokenKind::Minus, string_start, ws_start, tok, cur);
            case '*': return make_token(PPTokenKind::Mul, string_start, ws_start, tok, cur);
            case '/': return make_token(PPTokenKind::Div, string_start, ws_start, tok, cur);
            case '%': return make_token(PPTokenKind::Percent, string_start, ws_start, tok, cur);
            case '&': return make_token(PPTokenKind::BitAnd, string_start, ws_start, tok, cur);
            case '|': return make_token(PPTokenKind::BitOr, string_start, ws_start, tok, cur);
            case '^': return make_token(PPTokenKind::BitXor, string_start, ws_start, tok, cur);
            case '~': return make_token(PPTokenKind::BitNot, string_start, ws_start, tok, cur);
            case '!': return make_token(PPTokenKind::Neg, string_start, ws_start, tok, cur);
            case '?': return make_token(PPTokenKind::Question, string_start, ws_start, tok, cur);
            case ':': return make_token(PPTokenKind::Colon, string_start, ws_start, tok, cur);
            case ',': return make_token(PPTokenKind::Comma, string_start, ws_start, tok, cur);
            case '#': return make_token(PPTokenKind::Hash, string_start, ws_start, tok, cur);
            case '(': return make_token(PPTokenKind::LParen, string_start, ws_start, tok, cur);
            case ')': return make_token(PPTokenKind::RParen, string_start, ws_start, tok, cur);
            case '<': return make_token(PPTokenKind::Lt, string_start, ws_start, tok, cur);
            case '>': return make_token(PPTokenKind::Gt, string_start, ws_start, tok, cur);
            default:  return make_token(PPTokenKind::Other, string_start, ws_start, tok, cur);
        }
    }

    // Fortran and LineControl modes
    for (;;) {
        const unsigned char *tok = cur;
        if (*cur == '\0') {
            return make_token(PPTokenKind::Eof, string_start, ws_start, tok, cur);
        }
        if (*cur == '\n') {
            cur++;
            return make_token(PPTokenKind::Newline, string_start, ws_start, tok, cur);
        }
        if (is_directive_blank(*cur)) {
            skip_blanks(cur);
            return make_token(PPTokenKind::Space, string_start, ws_start, tok, cur);
        }
        if (mode == PPTokenMode::LineControl) {
            if (*cur == '"' || *cur == '\'' || (cur[0] == '/' && cur[1] == '*')) {
                std::string text;
                consume_line_control_token(text, string_start, cur);
                PPToken t;
                t.kind = (text == " ") ? PPTokenKind::Space : PPTokenKind::String;
                t.text = std::move(text);
                t.ws_first = source_offset(ws_start - string_start);
                t.loc.first = source_offset(tok - string_start);
                t.loc.last = source_offset(cur - 1 - string_start);
                return t;
            }
        } else {
            // Fortran mode: strip /* ... */ comments
            if (cur[0] == '/' && cur[1] == '*') {
                const unsigned char *comment_start = cur;
                cur += 2;
                while (*cur != '\0' && !(cur[0] == '*' && cur[1] == '/')) cur++;
                if (*cur == '\0') {
                    Location loc;
                    loc.first = source_offset(comment_start - string_start);
                    loc.last = loc.first;
                    throw PreprocessorError("Unterminated comment", loc);
                }
                cur += 2;
                continue;
            }
            // Fortran string literal with doubled quotes
            if (*cur == '"' || *cur == '\'') {
                unsigned char quote = *cur;
                const unsigned char *p = cur + 1;
                while (*p != '\0') {
                    if (*p == quote) {
                        if (p[1] == quote) {
                            p += 2;
                            continue;
                        }
                        cur = p + 1;
                        return make_token(PPTokenKind::String, string_start, ws_start, tok, cur);
                    }
                    p++;
                }
                // Unterminated literal in macro body/fragment: emit quote as Other
                cur++;
                return make_token(PPTokenKind::Other, string_start, ws_start, tok, cur);
            }
        }
        if (is_ident_start(*cur)) {
            cur = identifier_end(cur);
            return make_token(PPTokenKind::Name, string_start, ws_start, tok, cur);
        }
        if (cur[0] == '#' && cur[1] == '#') {
            cur += 2;
            return make_token(PPTokenKind::HashHash, string_start, ws_start, tok, cur);
        }
        if (*cur == '#') {
            cur++;
            return make_token(PPTokenKind::Hash, string_start, ws_start, tok, cur);
        }
        if (*cur == '(') {
            cur++;
            return make_token(PPTokenKind::LParen, string_start, ws_start, tok, cur);
        }
        if (*cur == ')') {
            cur++;
            return make_token(PPTokenKind::RParen, string_start, ws_start, tok, cur);
        }
        if (*cur == ',') {
            cur++;
            return make_token(PPTokenKind::Comma, string_start, ws_start, tok, cur);
        }
        cur++;
        return make_token(PPTokenKind::Other, string_start, ws_start, tok, cur);
    }
}

std::vector<PPToken> lex_pp_tokens(const unsigned char *string_start,
        const unsigned char *&cur, PPTokenMode mode) {
    std::vector<PPToken> tokens;
    for (;;) {
        PPToken t = lex_next_pp_token(string_start, cur, mode);
        bool done = (t.kind == PPTokenKind::Eof);
        tokens.push_back(std::move(t));
        if (done) return tokens;
    }
}

std::vector<PPToken> lex_pp_string(const std::string &text, PPTokenMode mode,
        bool include_eof) {
    const unsigned char *start = reinterpret_cast<const unsigned char *>(text.c_str());
    const unsigned char *cur = start;
    std::vector<PPToken> tokens = lex_pp_tokens(start, cur, mode);
    if (!include_eof && !tokens.empty() && tokens.back().kind == PPTokenKind::Eof) {
        tokens.pop_back();
    }
    return tokens;
}

std::string tokens_to_string(const std::vector<PPToken> &tokens) {
    std::string out;
    size_t total = 0;
    for (const auto &t : tokens) total += t.text.size();
    out.reserve(total);
    for (const auto &t : tokens) out.append(t.text);
    return out;
}

} // namespace LCompilers::LFortran::cpp_detail
