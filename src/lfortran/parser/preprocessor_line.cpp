#include <algorithm>
#include <cctype>
#include <charconv>

#include <libasr/string_utils.h>
#include <lfortran/parser/preprocessor_internal.h>

namespace LCompilers::LFortran {

namespace {

bool parse_line_filename(const char *&cur, const char *end,
        std::string &filename) {
    cur++;
    filename.clear();
    while (cur != end && *cur != '"') {
        char ch = *cur++;
        if (ch == '\\') {
            if (cur == end) return false;
            ch = *cur++;
            if (ch >= '0' && ch <= '7') {
                unsigned int value = ch - '0';
                for (int i = 1; i < 3 && cur != end && *cur >= '0' && *cur <= '7'; i++) {
                    value = 8 * value + (*cur++ - '0');
                }
                ch = static_cast<char>(value);
            } else if (ch == 'x' || ch == 'u' || ch == 'U') {
                const char *escape_end = end;
                if (ch != 'x') {
                    int digits = ch == 'u' ? 4 : 8;
                    if (end - cur < digits) return false;
                    escape_end = cur + digits;
                }
                uint32_t value;
                auto number = std::from_chars(cur, escape_end, value, 16);
                if (number.ec != std::errc()
                    || (ch != 'x' && number.ptr != escape_end)) return false;
                cur = number.ptr;
                if (ch == 'x') {
                    ch = static_cast<char>(value);
                } else {
                    if (value > 0x10ffff || (value >= 0xd800 && value <= 0xdfff)) return false;
                    utf8_encode_codepoint(filename, value);
                    continue;
                }
            } else {
                switch (ch) {
                    case 'a': ch = '\a'; break;
                    case 'b': ch = '\b'; break;
                    case 'f': ch = '\f'; break;
                    case 'n': ch = '\n'; break;
                    case 'r': ch = '\r'; break;
                    case 't': ch = '\t'; break;
                    case 'v': ch = '\v'; break;
                }
            }
        }
        filename += ch;
    }
    if (cur == end) return false;
    cur++;
    // Like GNU CPP, logical filenames end at the first decoded NUL.
    filename.erase(std::find(filename.begin(), filename.end(), '\0'), filename.end());
    return true;
}

bool is_line_marker_at(const std::string &s, size_t pos) {
    if (pos >= s.size() || s[pos] != '#') return false;
    size_t i = pos + 1;
    while (i < s.size() && cpp_detail::is_directive_blank(static_cast<unsigned char>(s[i]))) {
        i++;
    }
    if (i < s.size() && std::isdigit(static_cast<unsigned char>(s[i]))) {
        return true;
    }
    return i + 4 < s.size() && s.compare(i, 4, "line") == 0
        && cpp_detail::is_directive_blank(static_cast<unsigned char>(s[i + 4]));
}

} // namespace

namespace cpp_detail {

std::string quote_line_filename(const std::string &filename) {
    std::string quoted = "\"";
    for (char ch : filename) {
        if (ch == '\n') {
            quoted += "\\n";
        } else {
            if (ch == '\\' || ch == '"') quoted += '\\';
            quoted += ch;
        }
    }
    return quoted + "\"";
}

// Line-control operands use C quoting and comment separators, including
// while expanding macros. Ordinary Fortran text keeps its own quoting rules.
bool consume_line_control_token(std::string &text,
        const unsigned char *string_start, const unsigned char *&cur) {
    const unsigned char *start = cur;
    if (*cur == '"' || *cur == '\'') {
        unsigned char quote = *cur++;
        while (*cur != quote) {
            if (*cur == '\0' || *cur == '\n') {
                Location loc;
                loc.first = source_offset(start - string_start);
                loc.last = loc.first;
                throw PreprocessorError("unterminated string literal in line control", loc);
            }
            if (*cur == '\\' && cur[1] != '\0' && cur[1] != '\n') cur++;
            cur++;
        }
        cur++;
        text.append(reinterpret_cast<const char *>(start), cur - start);
        return true;
    }
    if (*cur == '/' && cur[1] == '*') {
        cur += 2;
        while (*cur != '\0' && !(*cur == '*' && cur[1] == '/')) cur++;
        if (*cur == '\0') {
            Location loc;
            loc.first = source_offset(start - string_start);
            loc.last = loc.first;
            throw PreprocessorError("unterminated comment in line control", loc);
        }
        cur += 2;
        text += ' ';
        return true;
    }
    return false;
}

} // namespace cpp_detail

bool parse_line_control(const std::string &text, bool marker,
        uint32_t &line, std::string &filename) {
    const char *cur = text.data(), *end = cur + text.size();
    auto skip_space = [&]() {
        while (cur != end && std::isspace(static_cast<unsigned char>(*cur))) cur++;
    };
    skip_space();
    auto number = std::from_chars(cur, end, line);
    if (number.ec != std::errc()) return false;
    cur = number.ptr;
    if (cur != end && *cur != '"' && !std::isspace(static_cast<unsigned char>(*cur))) return false;
    skip_space();
    std::string new_filename = filename;
    bool has_filename = cur != end && *cur == '"';
    if (has_filename) {
        if (!parse_line_filename(cur, end, new_filename)) return false;
        skip_space();
    }
    if (cur != end && (!marker || !has_filename)) return false;
    while (cur != end) {
        if (!std::isdigit(static_cast<unsigned char>(*cur))) return false;
        while (cur != end && std::isdigit(static_cast<unsigned char>(*cur))) cur++;
        if (cur != end && !std::isspace(static_cast<unsigned char>(*cur))) return false;
        skip_space();
    }
    filename = new_filename;
    return true;
}

void record_line_directives(const std::string &s,
        LocationManager::FileLocations &fl) {
    std::string filename = fl.in_filename;
    uint32_t line = 1;
    for (size_t pos = utf8_bom_size(s); pos < s.size(); line++) {
        size_t end = s.find('\n', pos);
        if (end == std::string::npos) end = s.size();
        if (is_line_marker_at(s, pos)) {
            size_t start = pos + 1;
            while (start < end && cpp_detail::is_directive_blank(
                    static_cast<unsigned char>(s[start]))) {
                start++;
            }
            bool marker = std::isdigit(static_cast<unsigned char>(s[start]));
            if (!marker) start += 4;
            uint32_t logical_line;
            if (parse_line_control(s.substr(start, end - start), marker,
                    logical_line, filename)) {
                fl.line_directives.push_back({line + 1, logical_line,
                    filename});
            }
        }
        pos = end + 1;
    }
}

} // namespace LCompilers::LFortran
