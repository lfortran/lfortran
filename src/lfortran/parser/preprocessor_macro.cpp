#include <algorithm>
#include <cctype>
#include <deque>
#include <set>
#include <string>
#include <vector>

#include <libasr/assert.h>
#include <lfortran/parser/preprocessor_internal.h>

namespace LCompilers::LFortran::cpp_detail {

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

namespace {

bool is_ws_token(const PPToken &t) {
    return t.kind == PPTokenKind::Space || t.kind == PPTokenKind::Newline;
}

std::string stringize_macro_argument(const std::string &arg) {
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

// Replaces each bare newline in a free-form macro call argument with a single
// space (C11 6.10.3p10), keeping newlines that end a `&` continuation or a `!`
// comment, or that precede or end a `#` directive line.
void join_argument_tokens(std::vector<PPToken> &tokens) {
    bool has_newline = false;
    for (const auto &t : tokens) {
        if (t.kind == PPTokenKind::Newline) {
            has_newline = true;
            break;
        }
    }
    if (!has_newline) return;

    // The argument starts after `(` or `,`, not at the start of a line.
    bool line_start = false;
    bool directive = false;
    bool comment = false;
    bool fortran_line_end = false;

    for (size_t i = 0; i < tokens.size(); i++) {
        PPToken &t = tokens[i];
        if (t.kind == PPTokenKind::Newline) {
            // Check whether the next non-blank token starts a `#` directive
            size_t next = i + 1;
            while (next < tokens.size() && tokens[next].kind == PPTokenKind::Space) {
                next++;
            }
            bool before_directive = next < tokens.size()
                && (tokens[next].kind == PPTokenKind::Hash
                    || tokens[next].kind == PPTokenKind::HashHash);
            if (!fortran_line_end && !directive && !before_directive) {
                // Also drop a trailing `\r` from preceding Space if present
                if (i > 0 && tokens[i - 1].kind == PPTokenKind::Space
                        && !tokens[i - 1].text.empty()
                        && tokens[i - 1].text.back() == '\r') {
                    tokens[i - 1].text.back() = ' ';
                }
                t.kind = PPTokenKind::Space;
                t.text = " ";
            }
            line_start = true;
            directive = false;
            comment = false;
            fortran_line_end = false;
            continue;
        }
        if (t.kind == PPTokenKind::Space || comment || directive) {
            continue;
        }
        if (line_start && (t.kind == PPTokenKind::Hash || t.kind == PPTokenKind::HashHash)) {
            directive = true;
        } else if (t.kind == PPTokenKind::Other && t.text == "!") {
            comment = true;
            fortran_line_end = true;
        } else if (t.kind == PPTokenKind::Other && t.text == "&") {
            fortran_line_end = true;
        } else {
            fortran_line_end = false;
        }
        line_start = false;
    }
}

// Trims leading and trailing whitespace tokens from a token slice (for `##` operands).
std::vector<PPToken> trim_ws_tokens(const std::vector<PPToken> &tokens) {
    size_t first = 0;
    while (first < tokens.size() && is_ws_token(tokens[first])) first++;
    size_t last = tokens.size();
    while (last > first && is_ws_token(tokens[last - 1])) last--;
    return std::vector<PPToken>(tokens.begin() + first, tokens.begin() + last);
}

std::set<std::string> intersect_hidesets(const std::set<std::string> &a,
        const std::set<std::string> &b) {
    std::set<std::string> out;
    for (const auto &s : a) {
        if (b.count(s) > 0) out.insert(s);
    }
    return out;
}

// Substitutes parameters in `m.expansion` for both function-like and
// object-like macros (C11 6.10.3.1-3): handles `#` stringification, `##` token
// pasting with placemarkers, and argument pre-expansion.
std::vector<PPToken> substitute_macro(
        const CPPMacro &m,
        const std::vector<std::vector<PPToken>> &raw_args,
        const cpp_symtab &macro_definitions,
        PPTokenMode mode,
        const CPPBuiltinExpansion &builtin_expansion,
        bool join_free_form_args,
        const Location &invocation_loc,
        uint32_t invocation_end_offset = 0) {
    std::vector<PPToken> body = lex_pp_string(m.expansion, mode, false);
    for (auto &b : body) {
        b.loc = invocation_loc;
        b.ws_first = invocation_loc.first;
    }
    std::vector<PPToken> result;

    // For function-like macros, `__LINE__` inside arguments evaluates at the
    // closing `)` of the invocation (matching GCC cpp).
    CPPBuiltinExpansion arg_builtin = builtin_expansion;
    if (m.function_like && mode == PPTokenMode::LineControl) {
        arg_builtin = [&](const std::string &name, uint32_t) {
            return builtin_expansion(name, invocation_end_offset);
        };
    }

    // Pre-expand each argument lazily (only if used outside `#` / `##`).
    std::vector<bool> arg_expanded(raw_args.size(), false);
    std::vector<std::vector<PPToken>> expanded_args(raw_args.size());
    auto get_expanded_arg = [&](size_t idx) -> const std::vector<PPToken> & {
        if (!arg_expanded[idx]) {
            std::vector<PPToken> arg = raw_args[idx];
            if (mode == PPTokenMode::Expr) {
                PPToken eof;
                eof.kind = PPTokenKind::Eof;
                arg.push_back(std::move(eof));
                expanded_args[idx] = expand_pp_tokens(std::move(arg),
                    macro_definitions, mode, arg_builtin, false, nullptr);
                if (!expanded_args[idx].empty()
                        && expanded_args[idx].back().kind == PPTokenKind::Eof) {
                    expanded_args[idx].pop_back();
                }
            } else {
                expanded_args[idx] = expand_pp_tokens(std::move(arg),
                    macro_definitions, mode, arg_builtin,
                    join_free_form_args, nullptr);
            }
            arg_expanded[idx] = true;
        }
        return expanded_args[idx];
    };

    auto find_param = [&](const std::string &name) -> int {
        if (!m.function_like) return -1;
        auto it = std::find(m.args.begin(), m.args.end(), name);
        if (it == m.args.end()) return -1;
        return static_cast<int>(std::distance(m.args.begin(), it));
    };

    // Whether the next non-blank token in `body` after index `k` is `##`
    auto followed_by_paste = [&](size_t k) {
        size_t j = k + 1;
        while (j < body.size() && is_ws_token(body[j])) j++;
        return j < body.size() && body[j].kind == PPTokenKind::HashHash;
    };

    bool paste = false;
    bool left_placemarker = false;

    auto emit_operand = [&](std::vector<PPToken> part) {
        bool right_empty = part.empty();
        if (paste && !left_placemarker && !right_empty && !result.empty()) {
            PPToken left = std::move(result.back());
            result.pop_back();
            PPToken right = std::move(part.front());
            part.erase(part.begin());
            std::string combined = left.text + right.text;
            std::vector<PPToken> pasted = lex_pp_string(combined, mode, false);
            std::set<std::string> pasted_hs = intersect_hidesets(left.hideset, right.hideset);
            for (auto &pt : pasted) {
                pt.loc = invocation_loc;
                pt.ws_first = invocation_loc.first;
                pt.hideset = pasted_hs;
                result.push_back(std::move(pt));
            }
        }
        for (auto &pt : part) {
            result.push_back(std::move(pt));
        }
        left_placemarker = paste ? (left_placemarker && right_empty) : right_empty;
        paste = false;
    };

    for (size_t k = 0; k < body.size(); k++) {
        const PPToken &t = body[k];

        if (t.kind == PPTokenKind::HashHash && (k > 0 || !result.empty())) {
            if (!left_placemarker) {
                while (!result.empty() && is_ws_token(result.back())) {
                    result.pop_back();
                }
            }
            paste = true;
            // Skip spaces immediately following `##`
            while (k + 1 < body.size() && is_ws_token(body[k + 1])) k++;
            continue;
        }

        if (is_ws_token(t)) {
            // Preserve whitespace outside of paste operations
            result.push_back(t);
            continue;
        }

        // Stringification `# param` in function-like macros
        if (m.function_like && t.kind == PPTokenKind::Hash) {
            size_t j = k + 1;
            while (j < body.size() && is_ws_token(body[j])) j++;
            if (j < body.size() && body[j].kind == PPTokenKind::Name) {
                int p = find_param(body[j].text);
                if (p >= 0) {
                    PPToken str_tok;
                    str_tok.kind = PPTokenKind::String;
                    str_tok.text = stringize_macro_argument(tokens_to_string(raw_args[p]));
                    str_tok.loc = invocation_loc;
                    str_tok.ws_first = invocation_loc.first;
                    k = j;
                    emit_operand({std::move(str_tok)});
                    continue;
                }
            }
        }

        if (t.kind == PPTokenKind::Name) {
            int p = find_param(t.text);
            if (p >= 0) {
                if (paste || followed_by_paste(k)) {
                    emit_operand(trim_ws_tokens(raw_args[p]));
                } else {
                    emit_operand(get_expanded_arg(p));
                }
                continue;
            }
        }

        emit_operand({t});
    }

    return result;
}

// Returns the number of tokens in `queue` that complete a Fortran directive
// sentinel starting with `!` (`!$omp`, `!$acc`, or the `!$` OpenMP conditional
// compilation sentinel), or 0 if `!` starts a plain Fortran comment.
size_t directive_sentinel_tokens(const std::deque<PPToken> &queue) {
    if (queue.empty() || queue[0].kind != PPTokenKind::Other
            || queue[0].text != "$") {
        return 0;
    }
    if (queue.size() == 1) {
        return 1;
    }
    const PPToken &after = queue[1];
    if (after.kind == PPTokenKind::Space || after.kind == PPTokenKind::Newline
            || (after.kind == PPTokenKind::Other && after.text == "&")) {
        return 1;
    }
    if (after.kind == PPTokenKind::Name && after.text.size() == 3) {
        std::string lower;
        lower.reserve(3);
        for (char c : after.text) {
            lower.push_back(static_cast<char>(
                std::tolower(static_cast<unsigned char>(c))));
        }
        if (lower == "omp" || lower == "acc") {
            return 2;
        }
    }
    return 0;
}

} // namespace

std::vector<PPToken> expand_pp_tokens(
        std::vector<PPToken> tokens,
        const cpp_symtab &macro_definitions,
        PPTokenMode mode,
        const CPPBuiltinExpansion &builtin_expansion,
        bool join_free_form_args,
        const SourceTokenPuller *puller) {
    std::deque<PPToken> queue;
    for (auto &t : tokens) {
        queue.push_back(std::move(t));
    }

    std::vector<PPToken> output;
    bool in_fortran_comment = false;
    bool at_line_start = true;
    auto emit = [&](PPToken tok) {
        if (tok.kind == PPTokenKind::Newline) {
            at_line_start = true;
        } else if (tok.kind != PPTokenKind::Space) {
            at_line_start = false;
        }
        output.push_back(std::move(tok));
    };

    while (!queue.empty()) {
        PPToken t = std::move(queue.front());
        queue.pop_front();

        // In Fortran mode, do not expand macros inside `!` comments (e.g. inside
        // multiline macro arguments), except for directive sentinels (`!$omp`,
        // `!$acc`, `!$`) at the start of a line whose clauses must be rescanned.
        if (mode == PPTokenMode::Fortran) {
            if (in_fortran_comment) {
                if (t.kind == PPTokenKind::Newline) in_fortran_comment = false;
                emit(std::move(t));
                continue;
            }
            if (t.kind == PPTokenKind::Other && t.text == "!") {
                size_t sentinel_rest = at_line_start
                    ? directive_sentinel_tokens(queue) : 0;
                emit(std::move(t));
                if (sentinel_rest > 0) {
                    for (size_t i = 0; i < sentinel_rest; i++) {
                        emit(std::move(queue.front()));
                        queue.pop_front();
                    }
                } else {
                    in_fortran_comment = true;
                }
                continue;
            }
        }

        if (t.kind != PPTokenKind::Name) {
            emit(std::move(t));
            continue;
        }

        // In `#if` expressions, `defined NAME` and `defined(NAME)` must not
        // macro-expand their operand (C11 6.10.1p4).
        if (mode == PPTokenMode::Expr && t.text == "defined") {
            emit(std::move(t));
            if (!queue.empty() && queue.front().kind == PPTokenKind::Name) {
                emit(std::move(queue.front()));
                queue.pop_front();
            } else if (queue.size() >= 2
                    && queue[0].kind == PPTokenKind::LParen
                    && queue[1].kind == PPTokenKind::Name) {
                emit(std::move(queue.front()));
                queue.pop_front();
                emit(std::move(queue.front()));
                queue.pop_front();
            }
            continue;
        }

        auto search = macro_definitions.find(t.text);
        if (search == macro_definitions.end() || t.hideset.count(t.text) > 0) {
            emit(std::move(t));
            continue;
        }

        const CPPMacro &m = search->second;
        std::vector<PPToken> replacement;
        std::set<std::string> hideset = t.hideset;

        if (m.function_like) {
            // Peek ahead for `(` skipping horizontal/vertical blanks and newlines.
            struct SkippedTok {
                PPToken tok;
                bool from_puller;
            };
            std::vector<SkippedTok> skipped;
            bool found_lparen = false;
            PPToken lparen_tok;

            for (;;) {
                PPToken next;
                bool from_puller = false;
                if (!queue.empty()) {
                    next = std::move(queue.front());
                    queue.pop_front();
                } else if (puller) {
                    next = puller->pull(/*inside_args=*/false);
                    from_puller = true;
                    if (next.kind == PPTokenKind::Eof) break;
                } else {
                    break;
                }
                if (is_ws_token(next)) {
                    skipped.push_back({std::move(next), from_puller});
                    continue;
                }
                if (next.kind == PPTokenKind::LParen) {
                    found_lparen = true;
                    lparen_tok = std::move(next);
                    break;
                }
                // Not `(`, put `next` back
                if (from_puller) {
                    puller->push_back(std::move(next));
                } else {
                    queue.push_front(std::move(next));
                }
                break;
            }

            if (!found_lparen) {
                // Restore skipped whitespace in reverse order
                for (auto it = skipped.rbegin(); it != skipped.rend(); ++it) {
                    if (it->from_puller) {
                        puller->push_back(std::move(it->tok));
                    } else {
                        queue.push_front(std::move(it->tok));
                    }
                }
                emit(std::move(t));
                continue;
            }

            // Collect macro call arguments up to the matching `)`
            std::vector<std::vector<PPToken>> raw_args;
            raw_args.emplace_back();
            std::vector<Location> paren_stack;
            PPToken rparen_tok;
            bool closed = false;
            for (;;) {
                PPToken arg_tok;
                if (!queue.empty()) {
                    arg_tok = std::move(queue.front());
                    queue.pop_front();
                    if (arg_tok.kind == PPTokenKind::Eof) {
                        // In Expr mode, Eof is in queue and terminates input
                        if (mode == PPTokenMode::Expr) {
                            queue.push_front(std::move(arg_tok));
                            break;
                        }
                        continue;
                    }
                } else if (puller) {
                    arg_tok = puller->pull(/*inside_args=*/true);
                    if (arg_tok.kind == PPTokenKind::Eof) break;
                } else {
                    break;
                }

                if (arg_tok.kind == PPTokenKind::LParen) {
                    paren_stack.push_back(arg_tok.loc);
                } else if (arg_tok.kind == PPTokenKind::RParen) {
                    if (paren_stack.empty()) {
                        rparen_tok = std::move(arg_tok);
                        closed = true;
                        break;
                    }
                    paren_stack.pop_back();
                } else if (arg_tok.kind == PPTokenKind::Comma && paren_stack.empty()) {
                    raw_args.emplace_back();
                    continue;
                }
                raw_args.back().push_back(std::move(arg_tok));
            }
            if (!closed) {
                if (!paren_stack.empty()) {
                    throw PreprocessorError("unmatched parentheses",
                        paren_stack.back(), !t.macro.empty());
                }
                throw PreprocessorError("Argument list is not closed with ')'",
                    lparen_tok.loc, !t.macro.empty());
            }

            // Single blank/empty argument of `M()` means 0 args when `M` has 0 params
            if (m.args.empty() && raw_args.size() == 1) {
                bool all_ws = true;
                for (const auto &at : raw_args[0]) {
                    if (!is_ws_token(at)) {
                        all_ws = false;
                        break;
                    }
                }
                if (all_ws) raw_args.clear();
            }
            try {
                check_macro_argument_count(t.text, m.args.size(), raw_args.size(), t.loc);
            } catch (PreprocessorError &e) {
                if (!t.macro.empty()) e.in_replacement = true;
                throw;
            }

            if (join_free_form_args) {
                for (auto &arg : raw_args) {
                    join_argument_tokens(arg);
                }
            }

            // Prosser's algorithm: hideset = (name.hideset ∩ rparen.hideset) ∪ {name}
            hideset = intersect_hidesets(hideset, rparen_tok.hideset);

            try {
                replacement = substitute_macro(m, raw_args, macro_definitions,
                    mode, builtin_expansion, join_free_form_args,
                    t.loc, rparen_tok.loc.first);
            } catch (PreprocessorError &e) {
                e.in_replacement = true;
                throw;
            }
        } else if (t.text == "__LINE__" || t.text == "__FILE__") {
            std::string val = builtin_expansion(t.text, t.loc.first);
            if (t.text == "__FILE__") {
                PPToken file_tok;
                file_tok.kind = PPTokenKind::String;
                file_tok.text = std::move(val);
                file_tok.loc = t.loc;
                file_tok.ws_first = t.loc.first;
                replacement.push_back(std::move(file_tok));
            } else {
                replacement = lex_pp_string(val, mode, false);
                for (auto &r : replacement) {
                    r.loc = t.loc;
                    r.ws_first = t.loc.first;
                }
            }
        } else {
            // Object-like macro (also handles `##` pasting uniformly in all modes!)
            std::vector<std::vector<PPToken>> no_args;
            replacement = substitute_macro(m, no_args, macro_definitions,
                mode, builtin_expansion, join_free_form_args, t.loc);
        }

        hideset.insert(t.text);
        for (auto &r : replacement) {
            if (r.macro.empty()) r.macro = t.text;
            if (mode == PPTokenMode::Expr) {
                r.loc = t.loc;
                r.ws_first = t.loc.first;
            }
            r.hideset.insert(hideset.begin(), hideset.end());
        }

        // Push replacement onto front of `queue` so it is rescanned together
        // with following tokens (C11 6.10.3.4p1).
        for (auto it = replacement.rbegin(); it != replacement.rend(); ++it) {
            queue.push_front(std::move(*it));
        }
    }

    return output;
}

} // namespace LCompilers::LFortran::cpp_detail
