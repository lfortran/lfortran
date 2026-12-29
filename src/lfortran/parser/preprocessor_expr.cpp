#include <cctype>
#include <cstdint>
#include <limits>
#include <string>
#include <vector>

#include <libasr/assert.h>
#include <lfortran/parser/preprocessor_internal.h>

namespace LCompilers::LFortran::cpp_detail {

namespace {

// Location to report for an unexpected token: from the whitespace that
// precedes it to its end, or the macro invocation that produced it
Location unexpected_loc(const PPToken &t) {
    if (!t.macro.empty()) return t.loc;
    Location loc;
    loc.first = t.ws_first;
    loc.last = t.loc.last + 1;
    return loc;
}

const PPToken &next_token(const std::vector<PPToken> &tokens, size_t &pos) {
    const PPToken &t = tokens[pos];
    if (t.kind == PPTokenKind::Other) {
        throw PreprocessorError("Unknown token '" + t.text + "'", t.loc);
    }
    if (t.kind != PPTokenKind::Eof) pos++;
    return t;
}

void accept(const std::vector<PPToken> &tokens, size_t &pos,
        PPTokenKind expected) {
    const PPToken &t = next_token(tokens, pos);
    if (t.kind != expected) {
        throw PreprocessorError("Unexpected token '"
            + token_kind_to_string(t.kind) + "', expected '"
            + token_kind_to_string(expected) + "'", unexpected_loc(t));
    }
}

std::string accept_name(const std::vector<PPToken> &tokens, size_t &pos) {
    const PPToken &t = next_token(tokens, pos);
    if (t.kind != PPTokenKind::Name) {
        throw PreprocessorError("Unexpected token '"
            + token_kind_to_string(t.kind) + "', expected '"
            + token_kind_to_string(PPTokenKind::Name) + "'", unexpected_loc(t));
    }
    return t.text;
}

// The value of an #if expression or operand: an intmax_t, or a uintmax_t if
// `is_unsigned` (C11 6.10.1p4). `bits` holds the two's complement bits of
// either, so the arithmetic is done in uintmax_t, where an overflow wraps
// around as in cpp instead of being undefined behavior.
struct CPPValue {
    uintmax_t bits;
    bool is_unsigned;

    intmax_t as_signed() const { return static_cast<intmax_t>(bits); }
    bool is_negative() const { return !is_unsigned && as_signed() < 0; }
};

CPPValue signed_value(intmax_t value) {
    return {static_cast<uintmax_t>(value), false};
}

CPPValue parse_bexpr(const std::vector<PPToken> &tokens, size_t &pos,
        const cpp_symtab &macro_definitions, bool evaluate);
CPPValue parse_factor(const std::vector<PPToken> &tokens, size_t &pos,
        const cpp_symtab &macro_definitions, bool evaluate);

int binary_op_precedence(PPTokenKind kind) {
    switch (kind) {
        case PPTokenKind::Or:      return 1;
        case PPTokenKind::And:     return 2;
        case PPTokenKind::BitOr:   return 3;
        case PPTokenKind::BitXor:  return 4;
        case PPTokenKind::BitAnd:  return 5;
        case PPTokenKind::Eq:
        case PPTokenKind::Ne:      return 6;
        case PPTokenKind::Lt:
        case PPTokenKind::Gt:
        case PPTokenKind::Lte:
        case PPTokenKind::Gte:     return 7;
        case PPTokenKind::LShift:
        case PPTokenKind::RShift:  return 8;
        case PPTokenKind::Plus:
        case PPTokenKind::Minus:   return 9;
        case PPTokenKind::Mul:
        case PPTokenKind::Div:
        case PPTokenKind::Percent: return 10;
        default:                   return 0;
    }
}

constexpr uintmax_t intmax_bits = std::numeric_limits<uintmax_t>::digits;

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

bool binary_op_is_unsigned(PPTokenKind kind, const CPPValue &lhs,
        const CPPValue &rhs) {
    switch (kind) {
        case PPTokenKind::Or:
        case PPTokenKind::And:
        case PPTokenKind::Eq:
        case PPTokenKind::Ne:
        case PPTokenKind::Lt:
        case PPTokenKind::Gt:
        case PPTokenKind::Lte:
        case PPTokenKind::Gte:    return false;
        case PPTokenKind::LShift:
        case PPTokenKind::RShift: return lhs.is_unsigned;
        default:                  return lhs.is_unsigned || rhs.is_unsigned;
    }
}

CPPValue apply_binary_op(const PPToken &op, const CPPValue &lhs,
        const CPPValue &rhs) {
    PPTokenKind kind = op.kind;
    if ((kind == PPTokenKind::Div || kind == PPTokenKind::Percent)
            && rhs.bits == 0) {
        throw PreprocessorError("division by zero in #if", op.loc);
    }
    bool is_unsigned = binary_op_is_unsigned(kind, lhs, rhs);
    bool compare_unsigned = lhs.is_unsigned || rhs.is_unsigned;
    uintmax_t a = lhs.bits, b = rhs.bits;
    intmax_t sa = lhs.as_signed(), sb = rhs.as_signed();
    uintmax_t bits;
    switch (kind) {
        case PPTokenKind::Or:      bits = a || b; break;
        case PPTokenKind::And:     bits = a && b; break;
        case PPTokenKind::BitOr:   bits = a | b; break;
        case PPTokenKind::BitXor:  bits = a ^ b; break;
        case PPTokenKind::BitAnd:  bits = a & b; break;
        case PPTokenKind::Eq:      bits = a == b; break;
        case PPTokenKind::Ne:      bits = a != b; break;
        case PPTokenKind::Lt:      bits = compare_unsigned ? a < b : sa < sb; break;
        case PPTokenKind::Gt:      bits = compare_unsigned ? a > b : sa > sb; break;
        case PPTokenKind::Lte:     bits = compare_unsigned ? a <= b : sa <= sb; break;
        case PPTokenKind::Gte:     bits = compare_unsigned ? a >= b : sa >= sb; break;
        case PPTokenKind::LShift:  bits = shift(lhs, rhs, true); break;
        case PPTokenKind::RShift:  bits = shift(lhs, rhs, false); break;
        case PPTokenKind::Plus:    bits = a + b; break;
        case PPTokenKind::Minus:   bits = a - b; break;
        case PPTokenKind::Mul:     bits = a * b; break;
        case PPTokenKind::Div:
            bits = is_unsigned ? a / b : sb == -1 ? 0 - a : sa / sb;
            break;
        case PPTokenKind::Percent:
            bits = is_unsigned ? a % b : sb == -1 ? 0 : sa % sb;
            break;
        default:
            LCOMPILERS_ASSERT(false);
            bits = 0;
    }
    return {bits, is_unsigned};
}

CPPValue parse_binary(const std::vector<PPToken> &tokens, size_t &pos,
        const cpp_symtab &macro_definitions, int min_precedence, bool evaluate) {
    CPPValue lhs = parse_factor(tokens, pos, macro_definitions, evaluate);
    for (;;) {
        size_t old_pos = pos;
        const PPToken &op = next_token(tokens, pos);
        PPTokenKind kind = op.kind;
        int precedence = binary_op_precedence(kind);
        if (precedence == 0 || precedence < min_precedence) {
            pos = old_pos;
            return lhs;
        }
        bool evaluate_rhs = evaluate;
        if (kind == PPTokenKind::And) {
            evaluate_rhs = evaluate && lhs.bits != 0;
        } else if (kind == PPTokenKind::Or) {
            evaluate_rhs = evaluate && lhs.bits == 0;
        }
        CPPValue rhs = parse_binary(tokens, pos, macro_definitions,
            precedence + 1, evaluate_rhs);
        lhs = evaluate ? apply_binary_op(op, lhs, rhs)
            : CPPValue{0, binary_op_is_unsigned(kind, lhs, rhs)};
    }
}

CPPValue parse_conditional(const std::vector<PPToken> &tokens, size_t &pos,
        const cpp_symtab &macro_definitions, bool evaluate) {
    CPPValue condition = parse_binary(tokens, pos, macro_definitions, 1, evaluate);
    size_t old_pos = pos;
    if (next_token(tokens, pos).kind != PPTokenKind::Question) {
        pos = old_pos;
        return condition;
    }
    CPPValue if_true = parse_bexpr(tokens, pos, macro_definitions,
        evaluate && condition.bits != 0);
    accept(tokens, pos, PPTokenKind::Colon);
    CPPValue if_false = parse_conditional(tokens, pos, macro_definitions,
        evaluate && condition.bits == 0);
    return {condition.bits != 0 ? if_true.bits : if_false.bits,
        if_true.is_unsigned || if_false.is_unsigned};
}

CPPValue parse_bexpr(const std::vector<PPToken> &tokens, size_t &pos,
        const cpp_symtab &macro_definitions, bool evaluate) {
    CPPValue value = parse_conditional(tokens, pos, macro_definitions, evaluate);
    for (;;) {
        size_t old_pos = pos;
        if (next_token(tokens, pos).kind != PPTokenKind::Comma) {
            pos = old_pos;
            return value;
        }
        value = parse_conditional(tokens, pos, macro_definitions, evaluate);
    }
}

CPPValue integer_constant_value(const PPToken &t) {
    const std::string &s = t.text;
    size_t i = 0;
    unsigned base = 10;
    char prefix = s.size() > 2 && s[0] == '0' ? std::tolower(static_cast<unsigned char>(s[1])) : 0;
    if (prefix == 'x' || prefix == 'o' || prefix == 'b') {
        base = prefix == 'x' ? 16 : prefix == 'o' ? 8 : 2;
        i = 2;
    } else if (s[0] == '0') {
        base = 8;
    }
    uintmax_t value = 0;
    for (; i < s.size() && (std::isxdigit(static_cast<unsigned char>(s[i])) || s[i] == '_'); i++) {
        if (s[i] == '_') continue;
        unsigned digit = std::isdigit(static_cast<unsigned char>(s[i]))
            ? s[i] - '0'
            : std::tolower(static_cast<unsigned char>(s[i])) - 'a' + 10;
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

CPPValue char_constant_value(const PPToken &t) {
    const std::string &s = t.text;
    if (s.size() <= 2) {
        throw PreprocessorError("empty character constant", t.loc);
    }
    size_t i = 1;
    size_t end = s.size() - 1;
    uintmax_t value = 0;
    size_t count = 0;
    while (i < end) {
        unsigned char ch = 0;
        if (s[i] == '\\') {
            i++;
            LCOMPILERS_ASSERT(i < end);
            char esc = s[i++];
            switch (esc) {
                case '\'': ch = '\''; break;
                case '"':  ch = '"';  break;
                case '?':  ch = '?';  break;
                case '\\': ch = '\\'; break;
                case 'a':  ch = '\a'; break;
                case 'b':  ch = '\b'; break;
                case 'f':  ch = '\f'; break;
                case 'n':  ch = '\n'; break;
                case 'r':  ch = '\r'; break;
                case 't':  ch = '\t'; break;
                case 'v':  ch = '\v'; break;
                case 'x': {
                    if (i >= end || !std::isxdigit(static_cast<unsigned char>(s[i]))) {
                        throw PreprocessorError(
                            "\\x used with no following hex digits", t.loc);
                    }
                    unsigned hex_val = 0;
                    while (i < end && std::isxdigit(static_cast<unsigned char>(s[i]))) {
                        unsigned digit = std::isdigit(static_cast<unsigned char>(s[i]))
                            ? s[i] - '0'
                            : std::tolower(static_cast<unsigned char>(s[i])) - 'a' + 10;
                        hex_val = hex_val * 16 + digit;
                        if (hex_val > 0xFF) {
                            throw PreprocessorError(
                                "hex escape sequence out of range", t.loc);
                        }
                        i++;
                    }
                    ch = static_cast<unsigned char>(hex_val);
                    break;
                }
                default:
                    if (esc >= '0' && esc <= '7') {
                        unsigned oct_val = esc - '0';
                        for (int k = 0; k < 2 && i < end
                                && s[i] >= '0' && s[i] <= '7'; k++, i++) {
                            oct_val = oct_val * 8 + (s[i] - '0');
                        }
                        if (oct_val > 0xFF) {
                            throw PreprocessorError(
                                "octal escape sequence out of range", t.loc);
                        }
                        ch = static_cast<unsigned char>(oct_val);
                    } else {
                        throw PreprocessorError(
                            std::string("unknown escape sequence '\\") + esc + "'",
                            t.loc);
                    }
                    break;
            }
        } else {
            ch = static_cast<unsigned char>(s[i++]);
        }
        if (count >= sizeof(intmax_t)) {
            throw PreprocessorError(
                "character constant too long for its type", t.loc);
        }
        value = (value << 8) | ch;
        count++;
    }
    return signed_value(static_cast<intmax_t>(value));
}

[[noreturn]] void missing_operand_error(const std::vector<PPToken> &tokens,
        size_t start, const PPToken &t, const Location &loc) {
    bool is_operator = binary_op_precedence(t.kind) > 0
        || t.kind == PPTokenKind::Question
        || t.kind == PPTokenKind::Colon
        || t.kind == PPTokenKind::Comma;
    if (t.kind != PPTokenKind::Eof && t.kind != PPTokenKind::RParen
            && !is_operator) {
        throw PreprocessorError("token '" + t.text
            + "' is not valid in preprocessor expressions", loc);
    }
    if (start == 0 || tokens[start - 1].kind == PPTokenKind::LParen) {
        if (t.kind == PPTokenKind::RParen) {
            throw PreprocessorError(start == 0 ? "missing '(' in expression"
                : "missing expression between '(' and ')'", loc);
        } else if (t.kind == PPTokenKind::Eof) {
            throw PreprocessorError("missing ')' in expression", loc);
        }
        throw PreprocessorError("operator '" + t.text
            + "' has no left operand", loc);
    }
    throw PreprocessorError("operator '" + tokens[start - 1].text
        + "' has no right operand", loc);
}

CPPValue parse_factor(const std::vector<PPToken> &tokens, size_t &pos,
        const cpp_symtab &macro_definitions, bool evaluate) {
    size_t start = pos;
    const PPToken &t = next_token(tokens, pos);
    if (t.kind == PPTokenKind::Name && t.text == "defined") {
        std::string macro_name;
        const PPToken &operand = next_token(tokens, pos);
        if (operand.kind == PPTokenKind::LParen) {
            macro_name = accept_name(tokens, pos);
            accept(tokens, pos, PPTokenKind::RParen);
        } else if (operand.kind == PPTokenKind::Name) {
            macro_name = operand.text;
        } else {
            Location loc;
            loc.first = t.macro.empty() ? t.ws_first : t.loc.first;
            loc.last = loc.first;
            throw PreprocessorError("Unexpected token "
                + token_kind_to_string(operand.kind)
                + ", expected '(' or 'name'", loc);
        }
        return signed_value(macro_definitions.find(macro_name) != macro_definitions.end());
    } else if (t.kind == PPTokenKind::Name) {
        return signed_value(0);
    } else if (t.kind == PPTokenKind::Integer) {
        return integer_constant_value(t);
    } else if (t.kind == PPTokenKind::Char) {
        return char_constant_value(t);
    } else if (t.kind == PPTokenKind::Minus) {
        CPPValue result = parse_factor(tokens, pos, macro_definitions, evaluate);
        return {0 - result.bits, result.is_unsigned};
    } else if (t.kind == PPTokenKind::Plus) {
        return parse_factor(tokens, pos, macro_definitions, evaluate);
    } else if (t.kind == PPTokenKind::Neg) {
        CPPValue result = parse_factor(tokens, pos, macro_definitions, evaluate);
        return signed_value(result.bits == 0);
    } else if (t.kind == PPTokenKind::BitNot) {
        CPPValue result = parse_factor(tokens, pos, macro_definitions, evaluate);
        return {~result.bits, result.is_unsigned};
    } else if (t.kind == PPTokenKind::LParen) {
        CPPValue result = parse_bexpr(tokens, pos, macro_definitions, evaluate);
        accept(tokens, pos, PPTokenKind::RParen);
        return result;
    } else if (t.kind == PPTokenKind::Eof) {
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

} // namespace

bool evaluate_expression(const unsigned char *string_start,
        const unsigned char *&cur, const cpp_symtab &macro_definitions,
        const std::string &directive,
        const CPPBuiltinExpansion &builtin_expansion) {
    // Report a comment that does not end, as in a skipped group, before the
    // expression lexer splits its "/*" into operators
    const unsigned char *directive_cur;
    directive_end(string_start, cur, directive_cur);
    std::vector<PPToken> tokens = expand_pp_tokens(
        lex_pp_tokens(string_start, cur, PPTokenMode::Expr),
        macro_definitions, PPTokenMode::Expr, builtin_expansion);
    if (tokens[0].kind == PPTokenKind::Eof) {
        Location loc;
        loc.first = tokens[0].ws_first;
        loc.last = loc.first;
        throw PreprocessorError(directive + " with no expression", loc);
    }
    size_t pos = 0;
    CPPValue value = parse_bexpr(tokens, pos, macro_definitions, true);
    const PPToken &t = next_token(tokens, pos);
    if (t.kind == PPTokenKind::RParen) {
        throw PreprocessorError("missing '(' in expression", t.loc);
    } else if (t.kind == PPTokenKind::Colon) {
        throw PreprocessorError("':' without preceding '?'", t.loc);
    } else if (t.kind != PPTokenKind::Eof) {
        throw PreprocessorError("missing binary operator before token '"
            + t.text + "'", t.loc);
    }
    return value.bits != 0;
}

} // namespace LCompilers::LFortran::cpp_detail
