#include <tests/doctest.h>

#include <iostream>
#include <fstream>

#include <libasr/diagnostics.h>
#include <lfortran/parser/parser.h>
#include <lfortran/parser/source_offset.h>

namespace {

    // Strips the first character (\n)
    std::string S(const std::string &s) {
        return s.substr(1, s.size());
    }

}

using LCompilers::diag::Diagnostic;
using LCompilers::diag::Level;
using LCompilers::diag::Stage;
using LCompilers::diag::Label;
using LCompilers::Location;
using LCompilers::LocationManager;

TEST_CASE("Error Render: no labels") {
    std::string out, ref;

    out = render_diagnostic_human(Diagnostic(
            "Error no label",
            Level::Error, Stage::Parser
        ), false
    );
    ref = S(R"""(
syntax error: Error no label
)""");
    CHECK(out == ref);


    out = render_diagnostic_human(Diagnostic(
            "Error no label",
            Level::Error, Stage::Semantic
        ), false
    );
    ref = S(R"""(
semantic error: Error no label
)""");
    CHECK(out == ref);

    out = render_diagnostic_human(Diagnostic(
            "Error no label",
            Level::Warning, Stage::Semantic
        ), false
    );
    ref = S(R"""(
warning: Error no label
)""");
    CHECK(out == ref);
}

TEST_CASE("Error Render: primary/secondary labels, single line") {
    // All combinations of primary error labels
    std::string out, ref, input;
    Location loc1, loc2, loc3;
    LocationManager lm;
    input = "One line text\n";
    {
        std::ofstream out("input.txt");
        out << input;
        LocationManager::FileLocations fl;
        fl.in_filename = "input.txt";
        lm.get_newlines(input, fl.in_newlines);
        fl.out_start.push_back(0);
        fl.in_start.push_back(0);
        fl.in_start.push_back(LCompilers::LFortran::source_offset(input.size()));
        fl.out_start.push_back(LCompilers::LFortran::source_offset(input.size()));
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }

    loc1.first = 4;
    loc1.last = 7;
    loc2.first = 9;
    loc2.last = 12;
    loc3.first = 0;
    loc3.last = 2;

    // 1 Label 1 Span
    auto d = Diagnostic(
            "Error with label no message",
            Level::Error, Stage::Semantic, {
                Label("", {loc1})
            }
        );
    out = render_diagnostic_human(d, lm, false, false);
    ref = S(R"""(
semantic error: Error with label no message
 --> input.txt:1:5
  |
1 | One line text
  |     ^^^^ 
)""");
    CHECK(out == ref);


    // 1 Label 2 Spans
    d = Diagnostic(
            "Error with label and message",
            Level::Error, Stage::Semantic, {
                Label("label message", {loc1, loc2})
            }
        );
    out = render_diagnostic_human(d, lm, false, false);
    ref = S(R"""(
semantic error: Error with label and message
 --> input.txt:1:5
  |
1 | One line text
  |     ^^^^ ^^^^ label message
)""");
    CHECK(out == ref);

    // 1 Label 3 Spans
    d = Diagnostic(
            "Error with label and message",
            Level::Error, Stage::Semantic, {
                Label("label message", {loc1, loc2, loc3})
            }
        );
    out = render_diagnostic_human(d, lm, false, false);
    ref = S(R"""(
semantic error: Error with label and message
 --> input.txt:1:5
  |
1 | One line text
  |     ^^^^ ^^^^ label message
  |
1 | One line text
  | ^^^ label message
)""");
    CHECK(out == ref);

    // 2 Label 1 Span
    d = Diagnostic(
            "Error with two labels and message",
            Level::Error, Stage::Semantic, {
                Label("label1 message", {loc1}),
                Label("label2 message", {loc2})
            }
        );
    out = render_diagnostic_human(d, lm, false, false);
    ref = S(R"""(
semantic error: Error with two labels and message
 --> input.txt:1:5
  |
1 | One line text
  |     ^^^^ label1 message
  |
1 | One line text
  |          ^^^^ label2 message
)""");
    CHECK(out == ref);

    // 3 Label 1 Span
    d = Diagnostic(
            "Error with two labels and message",
            Level::Error, Stage::Semantic, {
                Label("label1 message", {loc1}),
                Label("label2 message", {loc2}),
                Label("label3 message", {loc3})
            }
        );
    out = render_diagnostic_human(d, lm, false, false);
    ref = S(R"""(
semantic error: Error with two labels and message
 --> input.txt:1:5
  |
1 | One line text
  |     ^^^^ label1 message
  |
1 | One line text
  |          ^^^^ label2 message
  |
1 | One line text
  | ^^^ label3 message
)""");
    CHECK(out == ref);

    // 3 Label 1 Span, one primary, two secondary
    d = Diagnostic(
            "Error with two labels and message",
            Level::Error, Stage::Semantic, {
                Label("label1 primary message", {loc1}),
                Label("label2 secondary message", {loc2}, false),
                Label("label3 secondary message", {loc3}, false)
            }
        );
    out = render_diagnostic_human(d, lm, false, false);
    ref = S(R"""(
semantic error: Error with two labels and message
 --> input.txt:1:5
  |
1 | One line text
  |     ^^^^ label1 primary message
  |
1 | One line text
  |          ~~~~ label2 secondary message
  |
1 | One line text
  | ~~~ label3 secondary message
)""");
    CHECK(out == ref);

    // 3 Label 2 Spans, secondary, primary, secondary
    d = Diagnostic(
            "Error with three labels and message, two spans",
            Level::Error, Stage::Semantic, {
                Label("label1 secondary message", {loc1, loc2}, false),
                Label("label2 primary message", {loc3, loc2}),
                Label("label3 secondary message", {loc3}, false)
            }
        );
    out = render_diagnostic_human(d, lm, false, false);
    ref = S(R"""(
semantic error: Error with three labels and message, two spans
 --> input.txt:1:5
  |
1 | One line text
  |     ~~~~ ~~~~ label1 secondary message
  |
1 | One line text
  | ^^^      ^^^^ label2 primary message
  |
1 | One line text
  | ~~~ label3 secondary message
)""");
    CHECK(out == ref);
}

TEST_CASE("Error Render: primary/secondary labels, multi line") {
    std::string out, ref, input;
    Location loc1, loc2, loc3;
    LocationManager lm;
    input = "One line text\nSecond line text\nThird line text\n";
    {
        std::ofstream out("input.txt");
        out << input;
        LocationManager::FileLocations fl;
        fl.in_filename = "input.txt";
        lm.get_newlines(input, fl.in_newlines);
        fl.out_start.push_back(0);
        fl.in_start.push_back(0);
        fl.in_start.push_back(LCompilers::LFortran::source_offset(input.size()));
        fl.out_start.push_back(LCompilers::LFortran::source_offset(input.size()));
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }

    loc1.first = 4; // 1 line
    loc1.last = 24; // 2 line
    loc2.first = 9; // 1 text
    loc2.last = 35; // 3 Third
    loc3.first = 0; // 1 One
    loc3.last = 2; // 3 Third

    // 1 Label 1 Span
    auto d = Diagnostic(
            "Error with label no message",
            Level::Error, Stage::Semantic, {
                Label("Multilines", {loc1})
            }
        );
    out = render_diagnostic_human(d, lm, false, false);
    ref = S(R"""(
semantic error: Error with label no message
 --> input.txt:1:5 - 2:11
  |
1 |    One line text
  |        ^^^^^^^^^...
...
  |
2 |    Second line text
  | ...^^^^^^^^^^^ Multilines
)""");
    CHECK(out == ref);

    // 1 Label 2 Span
    d = Diagnostic(
            "Error with label, two spans",
            Level::Error, Stage::Semantic, {
                Label("Two spans", {loc1, loc2})
            }
        );
    out = render_diagnostic_human(d, lm, false, false);
    ref = S(R"""(
semantic error: Error with label, two spans
 --> input.txt:1:5 - 2:11
  |
1 |    One line text
  |        ^^^^^^^^^...
...
  |
2 |    Second line text
  | ...^^^^^^^^^^^ Two spans
  |
1 |    One line text
  |             ^^^^...
...
  |
3 |    Third line text
  | ...^^^^^ Two spans
)""");
    CHECK(out == ref);

    // 1 Label 2 Span
    d = Diagnostic(
            "Error with label, two spans",
            Level::Error, Stage::Semantic, {
                Label("Two spans", {loc3, loc2})
            }
        );
    out = render_diagnostic_human(d, lm, false, false);
    ref = S(R"""(
semantic error: Error with label, two spans
 --> input.txt:1:1
  |
1 | One line text
  | ^^^ Two spans
  |
1 |    One line text
  |             ^^^^...
...
  |
3 |    Third line text
  | ...^^^^^ Two spans
)""");
    CHECK(out == ref);
}

TEST_CASE("Error Render: help") {
    std::string out, ref, input;
    Location loc1;
    LocationManager lm;
    input = "One line text\n";
    {
        std::ofstream out("input.txt");
        out << input;
        LocationManager::FileLocations fl;
        fl.in_filename = "input.txt";
        lm.get_newlines(input, fl.in_newlines);
        fl.out_start.push_back(0);
        fl.in_start.push_back(0);
        fl.in_start.push_back(LCompilers::LFortran::source_offset(input.size()));
        fl.out_start.push_back(LCompilers::LFortran::source_offset(input.size()));
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    loc1.first = 4;
    loc1.last = 7;

    auto d = Diagnostic(
            "Style with a help",
            Level::Style, Stage::Semantic, {
                Label("label message", {loc1})
            }
        );
    d.children.push_back(Diagnostic("first line\nsecond line",
        Level::Help, Stage::Semantic));
    out = render_diagnostic_human(d, lm, false, false);
    ref = S(R"""(
style suggestion: Style with a help
 --> input.txt:1:5
  |
1 | One line text
  |     ^^^^ label message
  = help: first line
          second line
)""");
    CHECK(out == ref);

    d = Diagnostic("Warning with a help", Level::Warning, Stage::Semantic);
    d.children.push_back(Diagnostic("a help", Level::Help, Stage::Semantic));
    out = render_diagnostic_human(d, false);
    ref = S(R"""(
warning: Warning with a help
  = help: a help
)""");
    CHECK(out == ref);
}

TEST_CASE("Error Render: several diagnostics in several files") {
    LocationManager lm;
    // Adds the text of a file, which is kept in memory unless `on_disk`
    uint32_t start = 0;
    auto add_file = [&](const std::string &name, const std::string &text,
            bool on_disk) {
        LocationManager::FileLocations fl;
        fl.in_filename = name;
        if (on_disk) {
            std::ofstream(name) << text;
        } else {
            fl.source = text;
        }
        lm.get_newlines(text, fl.in_newlines);
        uint32_t size = LCompilers::LFortran::source_offset(text.size());
        fl.out_start = {start, start + size};
        fl.in_start = {0, size};
        lm.files.push_back(fl);
        start += size;
        lm.file_ends.push_back(start);
    };
    // The last line of the first file has no newline
    add_file("input1.txt", "one\ntwo\nthree", true);
    add_file("input2.txt", "four\nfive\n", false);

    LCompilers::diag::Diagnostics diagnostics;
    auto add = [&](uint32_t first, uint32_t last) {
        Location loc;
        loc.first = first;
        loc.last = last;
        diagnostics.semantic_warning_label("A warning", {loc}, "label");
    };
    add(8, 12);
    add(4, 6);
    add(18, 21);
    add(0, 2);
    add(13, 16);

    LCompilers::CompilerOptions options;
    options.use_colors = false;
    options.show_error_banner = false;
    auto copy = diagnostics;
    CHECK(copy.render(lm, options) == S(R"""(
warning: A warning
 --> input1.txt:3:1
  |
3 | three
  | ^^^^^ label

warning: A warning
 --> input1.txt:2:1
  |
2 | two
  | ^^^ label

warning: A warning
 --> input2.txt:2:1
  |
2 | five
  | ^^^^ label

warning: A warning
 --> input1.txt:1:1
  |
1 | one
  | ^^^ label

warning: A warning
 --> input2.txt:1:1
  |
1 | four
  | ^^^^ label
)"""));
    options.error_format = "short";
    CHECK(diagnostics.render(lm, options) == S(R"""(
input1.txt:3-3:1-5: warning: A warning
input1.txt:2-2:1-3: warning: A warning
input2.txt:2-2:1-4: warning: A warning
input1.txt:1-1:1-3: warning: A warning
input2.txt:1-1:1-4: warning: A warning
)"""));
}
