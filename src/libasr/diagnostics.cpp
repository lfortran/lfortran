#include <algorithm>
#include <iomanip>
#include <map>
#include <optional>
#include <sstream>

#include <libasr/diagnostics.h>
#include <libasr/assert.h>
#include <libasr/exception.h>
#include <libasr/utils.h>
#include <libasr/string_utils.h>

namespace LCompilers::diag {

const static std::string redon  = ColorsANSI::RED;
const static std::string redoff = ColorsANSI::RESET;

std::string highlight_line(const std::string &line,
        const size_t first_column,
        const size_t last_column,
        bool use_colors)
{
    if (first_column == 0 || last_column == 0) return "";
    if (last_column > line.size()+1) {
        throw LCompilersException("The `last_column` in highlight_line is longer than the source line");
    }
    LCOMPILERS_ASSERT(first_column >= 1)
    LCOMPILERS_ASSERT(first_column <= last_column)
    LCOMPILERS_ASSERT(last_column <= line.size()+1)
    std::stringstream out;
    if (line.size() > 0) {
        out << line.substr(0, first_column-1);
        if(use_colors) out << redon;
        if (last_column <= line.size()) {
            out << line.substr(first_column-1,
                    last_column-first_column+1);
        } else {
            // `last_column` points to the \n character
            out << line.substr(first_column-1,
                    last_column-first_column+1-1);
        }
        if(use_colors) out << redoff;
        if (last_column < line.size()) out << line.substr(last_column);
    }
    out << std::endl;
    if (first_column > 0) {
        for (size_t i=0; i < first_column-1; i++) {
            out << " ";
        }
    }
    if(use_colors) out << redon << "^";
    else out << "^";
    for (size_t i=first_column; i < last_column; i++) {
        out << "~";
    }
    if(use_colors) out << redoff;
    out << std::endl;
    return out.str();
}

bool Diagnostics::has_error() const {
    for (auto &d : this->diagnostics) {
        if (d.level == Level::Error) return true;
    }
    return false;
}

bool Diagnostics::has_warning() const {
    for (auto &d : this->diagnostics) {
        if (d.level == Level::Warning) return true;
    }
    return false;
}

bool Diagnostics::has_style() const {
    for (auto &d : this->diagnostics) {
        if (d.level == Level::Style) return true;
    }
    return false;
}

size_t Diagnostics::apply_warning_controls(
        const std::vector<WarningControl> &controls) {
    size_t promoted = 0;
    std::vector<Diagnostic> kept;
    kept.reserve(diagnostics.size());
    for (auto &d : diagnostics) {
        if (d.level != Level::Warning || d.controls_applied) {
            kept.push_back(std::move(d));
            continue;
        }
        d.controls_applied = true;
        if (!warning_enabled(controls, d.warning_name, d.default_enabled)) {
            continue;
        }
        bool error = warning_is_error(controls, d.warning_name);
        d.message += warning_option_suffix(d.warning_name, error);
        if (error) {
            d.level = Level::Error;
            promoted++;
        }
        kept.push_back(std::move(d));
    }
    diagnostics = std::move(kept);
    return promoted;
}

// A source text with the offset each of its lines starts at
struct SourceLines {
    std::string text;
    std::vector<size_t> starts;

    explicit SourceLines(std::string source) : text{std::move(source)} {
        starts.push_back(0);
        for (size_t i = text.find('\n'); i != std::string::npos;
                i = text.find('\n', i + 1)) {
            starts.push_back(i + 1);
        }
    }

    // The line `n`, counted from 1, or the last line if there are fewer
    std::string line(uint32_t n) const {
        if (n == 0) return "";
        size_t i = std::min<size_t>(n, starts.size()) - 1;
        size_t end = i + 1 < starts.size() ? starts[i + 1] - 1 : text.size();
        return text.substr(starts[i], end - starts[i]);
    }
};

// Keeps the sources that diagnostics quote, so that rendering many of them
// reads and splits each source once
struct SourceCache {
    // nullopt for a file that cannot be read
    std::map<std::string, std::optional<SourceLines>> files;
    std::map<const std::string *, SourceLines> in_memory;

    const SourceLines *file(const std::string &filename) {
        auto it = files.find(filename);
        if (it == files.end()) {
            std::optional<SourceLines> source;
            std::string text;
            if (read_file(filename, text)) source.emplace(std::move(text));
            it = files.emplace(filename, std::move(source)).first;
        }
        return it->second ? &*it->second : nullptr;
    }

    const SourceLines *memory(const std::string *text) {
        return &in_memory.try_emplace(text, *text).first->second;
    }
};

static std::string render_diagnostic_human(Diagnostic &d,
    const LocationManager &lm, SourceCache &sources, bool use_colors,
    bool show_stacktrace);
static std::string render_diagnostic_short(Diagnostic &d,
    const LocationManager &lm, SourceCache &sources);

std::string Diagnostics::render(LocationManager &lm,
        const CompilerOptions &compiler_options) {
    apply_warning_controls(compiler_options.warning_controls);
    SourceCache sources;
    std::string out;
    for (auto &d : this->diagnostics) {
        if (!compiler_options.show_style_suggestions && d.level == Level::Style) {
            continue;
        }
        if (compiler_options.error_format == "human") {
            out += render_diagnostic_human(d, lm, sources,
                compiler_options.use_colors, compiler_options.show_stacktrace);
            if (&d != &this->diagnostics.back()) out += "\n";
        } else if (compiler_options.error_format == "short") {
            out += render_diagnostic_short(d, lm, sources);
        } else {
            throw LCompilersException("Error format not supported.");
        }
    }
    if (compiler_options.error_format == "human") {
        if (this->diagnostics.size() > 0 && compiler_options.show_error_banner) {
            if ((compiler_options.show_style_suggestions && has_style()) || has_warning() || has_error()) {
                std::string bold  = ColorsANSI::BOLD;
                std::string reset = ColorsANSI::RESET;
                if (!compiler_options.use_colors) {
                    bold = "";
                    reset = "";
                }
                out += "\n\n";
                out += bold + "Note" + reset
                    + ": Please report unclear, confusing or incorrect messages as bugs at\nhttps://github.com/lfortran/lfortran/issues.\n";
            }
        }
    }
    return out;
}

std::string render_diagnostic_short_nospan(const Diagnostic &d);

std::string Diagnostics::render2() {
    std::string out;
    for (auto &d : this->diagnostics) {
        out += render_diagnostic_short_nospan(d);
        if (&d != &this->diagnostics.back()) out += "\n";
    }
    return out;
}

// The text of the file named `filename`, or nullptr when that file has to be
// read from disk
static const std::string *source_of(const LocationManager &lm,
        const std::string &filename) {
    for (size_t i = lm.files.size(); i-- > 0;) {
        if (lm.files[i].in_filename == filename) {
            if (lm.files[i].source.empty()) return nullptr;
            return &lm.files[i].source;
        }
    }
    return nullptr;
}

// Converts the linear `loc` of the span to lines and columns in the original
// code and returns the text of the file `loc.first` is in, or nullptr when
// that file has to be read from disk. A located span already has its lines
// and columns, in the file of its name. Sets `file`, if given, to the file
// `loc.first` is in (nullptr for a span located already).
static const std::string *populate_span_linecol(diag::Span &s,
        const LocationManager &lm, bool skip_output_to_input,
        const LocationManager::FileLocations **file = nullptr) {
    if (file) *file = nullptr;
    if (s.located) return source_of(lm, s.filename);
    std::string first_filename, last_filename;
    const std::string *source = nullptr;
    const LocationManager::FileLocations *first_file;
    if (skip_output_to_input) {
        first_file = lm.pos_to_linecol(s.loc.first,
            s.first_line, s.first_column, first_filename);
        lm.pos_to_linecol(s.loc.last,
            s.last_line, s.last_column, last_filename);
        source = lm.source_at(s.loc.first);
    } else {
        first_file = lm.output_pos_to_linecol(s.loc.first, false,
            s.first_line, s.first_column, first_filename);
        lm.output_pos_to_linecol(s.loc.last, true,
            s.last_line, s.last_column, last_filename);
        uint32_t include_pos;
        if (lm.include_at(s.loc.first, include_pos) == nullptr
                && lm.cpp_include_at(s.loc.first, false, include_pos)
                    == nullptr) {
            source = lm.source_at(lm.output_to_input_pos(s.loc.first, false));
        }
    }
    if (file) *file = first_file;
    s.filename = first_filename;
    if (first_filename != last_filename
            || s.last_line < s.first_line
            || (s.last_line == s.first_line
                && s.last_column < s.first_column)) {
        s.last_line = s.first_line;
        s.last_column = s.first_column;
    }
    return source;
}

// Diagnostics emitted by the C preprocessor itself carry input-buffer
// offsets (not output-buffer offsets), so we must bypass the
// output->input remapping that LocationManager normally applies.
static bool has_input_offsets(const diag::Diagnostic &d) {
    return d.stage == diag::Stage::CPreprocessor;
}

// Moves the lines of the span `s` to the logical lines and file set by the
// line directives `directives` of its file. The source code of the span
// stays that of the physical lines, as the logical file may not exist.
static void apply_line_directives(diag::Span &s,
        const std::vector<LocationManager::FileLocations::LineDirective>
            &directives) {
    using FileLocations = LocationManager::FileLocations;
    const FileLocations::LineDirective *directive
        = FileLocations::line_directive_at(directives, s.first_line);
    if (directive
            != FileLocations::line_directive_at(directives, s.last_line)) {
        // The span crosses a line directive: keep its first line
        s.last_line = s.first_line;
        s.last_column = s.first_column;
        s.source_code.resize(1);
    }
    if (directive == nullptr) return;
    s.first_line = directive->logical(s.first_line);
    s.last_line = directive->logical(s.last_line);
    s.filename = directive->filename;
}

static void populate_span(diag::Span &s, const LocationManager &lm,
        SourceCache &sources, bool skip_output_to_input) {
    // An interactive cell is only ever in memory, so the text comes with the
    // location rather than from a file of that name.
    const LocationManager::FileLocations *file;
    const std::string *in_memory = populate_span_linecol(s, lm,
        skip_output_to_input, &file);
    const SourceLines *source = in_memory != nullptr
        ? sources.memory(in_memory) : sources.file(s.filename);
    if (source != nullptr) {
        for (uint32_t i = s.first_line; i <= s.last_line; i++) {
            s.source_code.push_back(source->line(i));
        }
    } else {
        s.source_code.push_back("File not found.\n");
    }
    if (file != nullptr) {
        apply_line_directives(s, file->line_directives);
    } else if (s.located) {
        apply_line_directives(s, s.line_directives);
    }
    LCOMPILERS_ASSERT(s.source_code.size() > 0)
}

// Loop over all labels and their spans, populate all of them
static void populate_spans(diag::Diagnostic &d, const LocationManager &lm,
        SourceCache &sources) {
    bool skip = has_input_offsets(d);
    for (auto &l : d.labels) {
        for (auto &s : l.spans) {
            populate_span(s, lm, sources, skip);
        }
    }
}

void populate_spans_linecol(Diagnostic &d, const LocationManager &lm) {
    bool skip = has_input_offsets(d);
    for (auto &l : d.labels) {
        for (auto &s : l.spans) {
            populate_span_linecol(s, lm, skip);
        }
    }
}

// Fills Diagnostic with span details and renders it
static std::string render_diagnostic_human(Diagnostic &d,
        const LocationManager &lm, SourceCache &sources, bool use_colors,
        bool show_stacktrace) {
    std::string out;
    if (show_stacktrace) {
        out += error_stacktrace(d.stacktrace);
    }
    // Convert to line numbers and get source code strings
    populate_spans(d, lm, sources);
    // Render the message
    out += render_diagnostic_human(d, use_colors);
    return out;
}

std::string render_diagnostic_human(Diagnostic &d, const LocationManager &lm,
        bool use_colors, bool show_stacktrace) {
    SourceCache sources;
    return render_diagnostic_human(d, lm, sources, use_colors, show_stacktrace);
}

// Fills Diagnostic with span details and renders it
static std::string render_diagnostic_short(Diagnostic &d,
        const LocationManager &lm, SourceCache &sources) {
    std::string out;
    // Convert to line numbers and get source code strings
    populate_spans(d, lm, sources);
    // Render the message
    out += render_diagnostic_short(d);
    return out;
}

std::string render_diagnostic_short(Diagnostic &d, const LocationManager &lm) {
    SourceCache sources;
    return render_diagnostic_short(d, lm, sources);
}

std::string render_diagnostic_human(const Diagnostic &d, bool use_colors) {
    std::string bold  = ColorsANSI::BOLD;
    std::string red_bold  = ColorsANSI::BOLDCYAN;
    std::string yellow_bold  = ColorsANSI::BOLDYELLOW;
    std::string green_bold  = ColorsANSI::BOLDGREEN;
    std::string blue_bold  = ColorsANSI::BOLDBLUE;
    std::string reset = ColorsANSI::RESET;
    if (!use_colors) {
        bold = "";
        red_bold = "";
        yellow_bold = "";
        green_bold = "";
        blue_bold = "";
        reset = "";
    }
    std::stringstream out;

    auto [message_type, primary_color, type_color] = diag_level_to_str(d, use_colors);
    out << type_color << message_type;
    if (!d.code.empty()) out << " [" << d.code << "]";
    out << reset << bold << ": " << d.message << reset << std::endl;

    int line_num_width = 1;
    if (d.labels.size() > 0 && d.labels[0].spans.size() > 0) {
        Label l = d.labels[0];
        Span s = l.spans[0];
        if (s.last_line >= 10000) {
            line_num_width = 5;
        } else if (s.last_line >= 1000) {
            line_num_width = 4;
        } else if (s.last_line >= 100) {
            line_num_width = 3;
        } else if (s.last_line >= 10) {
            line_num_width = 2;
        }
        // TODO: print the primary line+column here, not the first label:
        out << std::string(line_num_width, ' ') << blue_bold << "-->" << reset << " " << s.filename << ":" << s.first_line << ":" << s.first_column;
        if (s.first_line != s.last_line) {
            out << " - " << s.last_line << ":" << s.last_column;
        }
        out << std::endl;
        for (auto &l : d.labels) {
            if (l.spans.size() == 0) {
                throw LCompilersException("ICE: Label does not have a span");
            }
            std::string color;
            char symbol;
            if (l.primary) {
                color = primary_color;
                symbol = '^';
            } else {
                color = blue_bold;
                symbol = '~';
            }
            Span s0 = l.spans[0];
            for (size_t i=0; i < l.spans.size(); i++) {
                Span s2=l.spans[i];
                // If the span is on the same line as the last span and to
                // the right, we add it to the same line. Otherwise we start
                // a new line.
                if (i >= 1) {
                    if (s0.first_line == s0.last_line) {
                        // Previous span was single line
                        if (s2.first_line == s2.last_line && s2.first_line == s0.first_line)  {
                            // Current span is single line and on the same line
                            if (s2.first_column > s0.last_column+1) {
                                // And it comes after the previous span
                                // Append the span and continue
                                out << std::string(s2.first_column-s0.last_column-1, ' ');
                                out << std::string(s2.last_column-s2.first_column+1, symbol);
                                s0 = s2;
                                continue;
                            }
                        }
                        // Otherwise finish the line
                        out << " " << l.message << reset << std::endl;
                    }
                }
                // and start a new one:
                s0 = s2;
                if (s0.filename != s.filename) {
                    out << std::endl;
                    // TODO: print the primary line+column here, not the first label:
                    out << std::string(line_num_width, ' ') << blue_bold;
                    out << "-->" << reset << " " << s0.filename << ":";
                    out << s0.first_line << ":" << s0.first_column;
                    if (s0.first_line != s0.last_line) {
                        out << " - " << s0.last_line << ":" << s0.last_column;
                    }
                    out << std::endl;
                }

                if (s0.first_line == s0.last_line) {
                    out << std::string(line_num_width+1, ' ') << blue_bold << "|"
                        << reset << std::endl;
                    std::string line = s0.source_code[0];
                    std::replace(std::begin(line), std::end(line), '\t', ' ');
                    line.erase(std::remove(line.begin(), line.end(), '\r'), line.end());
                    out << blue_bold << std::setw(line_num_width)
                        << std::to_string(s0.first_line) << " |" << reset << " "
                        << line << std::endl;
                    out << std::string(line_num_width+1, ' ') << blue_bold << "|"
                        << reset << " ";
                    out << std::string(s0.first_column-1, ' ');
                    out << color << std::string(s0.last_column-s0.first_column+1, symbol);
                } else {
                    if (s0.first_line < s0.last_line) {
                        out << std::string(line_num_width+1, ' ') << blue_bold << "|"
                            << reset << std::endl;
                        std::string line = s0.source_code[0];
                        std::replace(std::begin(line), std::end(line), '\t', ' ');
                        line.erase(std::remove(line.begin(), line.end(), '\r'), line.end());
                        out << blue_bold << std::setw(line_num_width)
                            << std::to_string(s0.first_line) << " |" << reset << " "
                            << "   " + line << std::endl;
                        out << std::string(line_num_width+1, ' ') << blue_bold << "|"
                            << reset << " ";
                        out << "   " + std::string(s0.first_column-1, ' ');
                        int64_t repeat = (int64_t)line.size()-(int64_t)s0.first_column+1;
                        if (repeat > 0) {
                            out << color << std::string(repeat, symbol);
                        }
                        out << "..." << reset << std::endl;

                        out << "..." << std::endl;

                        out << std::string(line_num_width+1, ' ') << blue_bold << "|"
                            << reset << std::endl;
                        line = s0.source_code[s0.source_code.size()-1];
                        std::replace(std::begin(line), std::end(line), '\t', ' ');
                        line.erase(std::remove(line.begin(), line.end(), '\r'), line.end());
                        out << blue_bold << std::setw(line_num_width)
                            << std::to_string(s0.last_line) << " |" << reset << " "
                            << "   " + line << std::endl;
                        out << std::string(line_num_width+1, ' ') << blue_bold << "|"
                            << reset << " ";
                        out << color << "..." + std::string(s0.last_column-1+1, symbol);
                        out << " " << l.message << reset << std::endl;
                    } else {
                        throw LCompilersException("location last_line < first_line");
                    }
                }
            }
            if (s0.first_line == s0.last_line) {
                out << " " << l.message << reset << std::endl;
            }
        } // Labels
    }
    // Children without labels, such as a help, follow as `= help: ...`,
    // with the lines of a message of several lines aligned
    for (auto &c : d.children) {
        std::string child_type = std::get<0>(diag_level_to_str(c, use_colors));
        std::string prefix = "= " + child_type + ": ";
        out << std::string(line_num_width+1, ' ') << blue_bold << "=" << reset
            << " " << bold << child_type << reset << ": ";
        std::string message = c.message;
        size_t pos;
        while ((pos = message.find('\n')) != std::string::npos) {
            out << message.substr(0, pos) << std::endl
                << std::string(line_num_width+1+prefix.size(), ' ');
            message = message.substr(pos+1);
        }
        out << message << std::endl;
    }
    return out.str();
}

std::string render_diagnostic_short(const Diagnostic &d) {
    std::stringstream out;

    // Message anatomy:
    // <filename>:<line start>-<end>:<column start>-<end>: <severity>: <message>
    if (d.labels.size() > 0 && d.labels[0].spans.size() > 0) {
        Label l = d.labels[0];
        Span s = l.spans[0];
        // TODO: print the primary line+column here, not the first label:
        out << s.filename << ":" << s.first_line << "-" << s.last_line << ":";
        out << s.first_column << "-" << s.last_column << ": ";
    }
    auto [message_type, primary, type] = diag_level_to_str(d, false);
    out << message_type;
    if (!d.code.empty()) out << " [" << d.code << "]";
    out << ": " << d.message << std::endl;

    return out.str();
}

std::string render_diagnostic_short_nospan(const Diagnostic &d) {
    std::stringstream out;
    auto [message_type, primary, type] = diag_level_to_str(d, false);
    out << message_type;
    if (!d.code.empty()) out << " [" << d.code << "]";
    out << ": " << d.message << std::endl;
    return out.str();
}

std::tuple<std::string, std::string, std::string> diag_level_to_str(
    const Diagnostic &d, const bool use_color) {
    std::string message_type = "";
    std::string primary_color = "";
    std::string type_color = "";
    switch (d.level) {
        case (Level::Error):
            primary_color = use_color ? ColorsANSI::BOLDRED : "";
            type_color = primary_color;
            switch (d.stage) {
                case (Stage::CPreprocessor):
                    message_type = "C preprocessor error";
                    break;
                case (Stage::Prescanner):
                    message_type = "prescanner error";
                    break;
                case (Stage::Tokenizer):
                    message_type = "tokenizer error";
                    break;
                case (Stage::Parser):
                    message_type = "syntax error";
                    break;
                case (Stage::Semantic):
                    message_type = "semantic error";
                    break;
                case (Stage::ASRPass):
                    message_type = "ASR pass error";
                    break;
                case (Stage::ASRVerify):
                    message_type = "ASR verify pass error";
                    break;
                case (Stage::CodeGen):
                    message_type = "code generation error";
                    break;
                case (Stage::ASRParser):
                    message_type = "ASR syntax error";
                    break;
            }
            break;
        case (Level::Warning):
            primary_color = use_color ? ColorsANSI::BOLDYELLOW : "";
            type_color = primary_color;
            message_type = "warning";
            break;
        case (Level::Note):
            primary_color = use_color ? ColorsANSI::BOLD : "";
            type_color = primary_color;
            message_type = "note";
            break;
        case (Level::Help):
            primary_color = use_color ? ColorsANSI::BOLD : "";
            type_color = primary_color;
            message_type = "help";
            break;
        case (Level::Style):
            primary_color = use_color ? ColorsANSI::BOLDGREEN : "";
            type_color = use_color ? ColorsANSI::BOLDYELLOW : "";
            message_type = "style suggestion";
            break;
    }
    return std::make_tuple(message_type, primary_color, type_color);
}

} // namespace LCompilers::diag
