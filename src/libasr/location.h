#ifndef LFORTRAN_PARSER_LOCATION_H
#define LFORTRAN_PARSER_LOCATION_H

#include <algorithm>
#include <cstdint>
#include <limits>
#include <stdexcept>
#include <string>
#include <vector>

namespace LCompilers {

struct Location
{
  uint32_t first;
  uint32_t last;
};

// Source positions, and therefore the sizes of the position tables, are 32-bit.
static inline uint32_t location_size_to_uint32(size_t n) {
    if (n > std::numeric_limits<uint32_t>::max()) {
        throw std::length_error("source size exceeds the 32-bit location range");
    }
    return static_cast<uint32_t>(n);
}

static inline uint32_t bisection(const std::vector<uint32_t> &vec, uint32_t i) {
    if (vec.size() == 0) return 0;
    if (i < vec[0]) return 0;
    uint32_t n = location_size_to_uint32(vec.size());
    if (i >= vec[n-1]) return n;
    uint32_t i1 = 0, i2 = n-1;
    while (i1 < i2-1) {
        // Use i1 + (i2-i1)/2 to avoid overflow for large uint32_t values
        uint32_t imid = i1 + (i2 - i1) / 2;
        if (i < vec[imid]) {
            i2 = imid;
        } else {
            i1 = imid;
        }
    }
    return i1+1;
}

// A signed difference of source positions as an unsigned integer that is
// small when the difference is small (0, -1, 1, -2, ... -> 0, 1, 2, 3, ...),
// for the varint encoding of module files.
static inline uint64_t zigzag_encode(int64_t n) {
    return (static_cast<uint64_t>(n) << 1) ^ static_cast<uint64_t>(n >> 63);
}

static inline int64_t zigzag_decode(uint64_t n) {
    return static_cast<int64_t>(n >> 1) ^ -static_cast<int64_t>(n & 1);
}

struct LocationManager {
    // The index into these vectors is the interval ID, starting from 0
    //
    // The output code is partitioned into consecutive (non-overlapping)
    // interval by a single array `out_start` of the starting points: interval N
    // is (out_start[N], out_start[N+1]). Each interval has an ID (starting from
    // 0), and each interval corresponds to some interval in the original code.
    //
    // There are two types of intervals, stored in `interval_type`:
    //
    // 0 ... 1:1 interval. One to one intervals have the same lengths in both in
    //       and out codes and they correspond to just copying text from in to
    //       out. The length of the interval N is out_start[N+1]-out_start[N],
    //       and it starts at in_start[N] in input code and out_start[N] in
    //       output code. Every character in output code can be mapped to a
    //       character in input code and vice versa.
    // 1 ... Many to many interval: This type happens for example in a macro
    //       expansion, e.g.:
    //           #define X(a,b) -> sin(a*x)+cos(b*y)
    //           X(1.5, 3.5)
    //       gets expanded to:
    //           sin(1.5*x)+cos(3.5*y)
    //       So the single input code interval `X(1.5, 3.5)` corresponds to an interval
    //       `sin(1.5*x)+cos(3.5*y)`, but we do not specify any more detailed
    //       correspondence on a character basis. If for example `x` is defined
    //       but `y` is undefined, then the compiler error message can for
    //       example look like this:
    //           Semantic error: `y` is undefined:
    //           sin(1.5*x)+cos(3.5*y)
    //                              ^
    //           Note: In a macro expansion:
    //           X(1.5, 3.5)
    //           ^~~~~~~~~~~
    //           Note: the macro was defined at:
    //           #define X(a,b) -> sin(a*x)+cos(b*y)
    //                   ^~~~~~
    //       The last part can be inferred from a Preprocessor symbol table: The
    //       error message of undefined `y` leads to line with the macro `X`, so
    //       we can lookup `X` in a macro symbol table and find its definition.
    //
    // # Handling of include files
    //
    // Example of input file `A.cpp`:
    //     #include "B.h"
    //     void f(const MyType &x);
    // Expands to the output file:
    //     struct MyType {
    //         int i;
    //     }
    //     void f(const MyType &x);
    // Here `f` from the output file maps using interval type 0 to `f` in A.cpp.
    // The `struct MyType` maps using interval type 0 to `struct MyType` in B.h.
    // In addition, for this interval we store a list of files+positions
    // of all recursive include lines.
    //
    // Note: even for macro expansion we can use intervals type 0 to point to
    // the copied text, such as `cos(` can point directly into the macro
    // definition, `3.5` can point to `b` using interval 1 (but can also point
    // to `3.5` in `X(1.5, 3.5)` using interval 0), `*y)` can again use interval
    // 0.
    // Macros are recursive, so the same idea: one interval of type 0, and a
    // list of files+positions.
    //
    //
    //
    struct FileLocations {
        std::vector<uint32_t> out_start; // consecutive intervals in the output code
        std::vector<uint32_t> in_start; // start + size in the original code
        std::vector<uint32_t> in_newlines; // position of all \n in the original code

        // For preprocessor (if preprocessor==true).
        // TODO: design a common structure, that also works with #include, that
        // has these mappings for each file
        bool preprocessor = false;
        std::string in_filename;
        // The file's text, when it is not on disk to be read back: an
        // interactive cell is only ever in memory. Empty means read
        // `in_filename`.
        std::string source;
        uint32_t current_line=0;
        std::vector<uint32_t> out_start0; // consecutive intervals in the output code
        std::vector<uint32_t> in_start0; // start + size in the original code
        std::vector<uint32_t> in_size0; // Size of the `in` interval
        std::vector<uint32_t> interval_type0; // 0 .... 1:1; 1 ... many to many;
        std::vector<uint32_t> in_newlines0; // position of all \n in the original code

        // INCLUDE files expanded into the output code of this file. The
        // interval `include_intervals[i]` (an index into `out_start`,
        // increasing) holds the output code of `includes[i]`, whose own
        // `out_start` begins at 0 there. An INCLUDE file can include others.
        std::vector<uint32_t> include_intervals;
        std::vector<FileLocations> includes;

        // Files read by the C preprocessor's `#include` into the
        // preprocessed code of this file. The preprocessed code of
        // `cpp_includes[i]` starts at the position `cpp_include_starts[i]`
        // (increasing) of the preprocessed code of this file, the code that
        // `out_start0` describes, and maps to that file by its own
        // `out_start0`, ..., which begin at 0 there. Can nest.
        std::vector<uint32_t> cpp_include_starts;
        std::vector<FileLocations> cpp_includes;

        // The line directives of this file (`#line 42 "foo.f90"`, `# 42
        // "foo.f90" 1` or `#line 42`), in the order of their lines: from
        // the line `line` of the original code on (the line after the
        // directive), lines are numbered from `logical_line` in the file
        // `filename` (that of the previous directive or of this file if the
        // directive has none). Recorded by the C preprocessor when it reads
        // this file, otherwise by the prescanner. Diagnostics and debug
        // information report the logical lines; positions for tools such
        // as the language server stay physical.
        struct LineDirective {
            uint32_t line;
            uint32_t logical_line;
            std::string filename;

            // The logical line of the line `physical_line` (at least
            // `line`) of the original code
            uint32_t logical(uint32_t physical_line) const {
                return logical_line + (physical_line - line);
            }
        };
        std::vector<LineDirective> line_directives;

        // The line directive in effect at the line `physical_line` of the
        // original code, or nullptr if there is none
        const LineDirective *line_directive_at(uint32_t physical_line) const {
            return line_directive_at(line_directives, physical_line);
        }

        // The line directive of `directives` (line directives of a file, in
        // the order of their lines) in effect at the line `physical_line`
        // of the original code, or nullptr if there is none
        static const LineDirective *line_directive_at(
                const std::vector<LineDirective> &directives,
                uint32_t physical_line) {
            auto it = std::upper_bound(directives.begin(), directives.end(),
                physical_line,
                [](uint32_t l, const LineDirective &d) { return l < d.line; });
            if (it == directives.begin()) return nullptr;
            return &*(it - 1);
        }
    };
    std::vector<FileLocations> files;
    // Location is continued for the imported files, i.e.,if the new file is
    // imported then the location starts from the size of the previous file.
    // For example: file_ends = [120, 200, 350]
    std::vector<uint32_t> file_ends; // position of all ends of files
    // TODO: store file_ends of input files
    // For a given Location, we use the `file_ends` and `bisection` to determine
    // the file (files' index), which the location is from. Then we use this index into
    // the `files` vector and use `in_newlines` and other information to
    // determine the line and column inside this file, and the `in_filename`
    // field to determine the filename. This happens when the diagnostic is
    // printed.

    // Converts a position in the output code to a position in the original code
    // Every character in the output code has a corresponding location in the
    // original code, so this function always succeeds
    uint32_t output_to_input_pos(uint32_t out_pos, bool show_last) const {
        // Check if out_pos is beyond all known file ranges
        // This can happen when locations from loaded modfiles don't map to the
        // current LocationManager state (e.g., symbols imported from modules
        // that were compiled in a different context with different offsets)
        if (!file_ends.empty() && out_pos > file_ends.back()) {
            return 0;
        }
        // Determine where the error is from using position, i.e., loc
        uint32_t index = bisection(file_ends, out_pos);
        if (index != 0 && index == file_ends.size()) index -= 1;
        if (files[index].out_start.size() == 0) return 0;
        uint32_t interval = bisection(files[index].out_start, out_pos)-1;
        uint32_t rel_pos = out_pos - files[index].out_start[interval];
        uint32_t in_pos = files[index].in_start[interval] + rel_pos;
        // For positions from imported modules (index > 0), we need to add a
        // global offset so that pos_to_linecol can correctly identify the file
        // using bisection on file_ends. We use file_ends[index-1] as the offset
        // since that represents where this file's range starts in the global space.
        uint32_t global_offset = (index > 0) ? file_ends[index - 1] : 0;

        if (files[index].preprocessor) {
            // If preprocessor was used, do one more remapping
            uint32_t in_pos0;
            if (!preprocessed_to_input_pos(files[index], in_pos, show_last,
                    in_pos0)) {
                return 0;
            }
            return global_offset + in_pos0;
        } else {
            return global_offset + in_pos;
        }
    }

    // Converts a position `pos` in the preprocessed code of `file` to the
    // position `in_pos` in the original code of `file`, see
    // `output_to_input_pos` for `show_last`. Returns false for a position
    // that is not in the preprocessed code.
    static bool preprocessed_to_input_pos(const FileLocations &file,
            uint32_t pos, bool show_last, uint32_t &in_pos) {
        if (!file.out_start0.empty() && pos == file.out_start0.back()
                && file.in_start0.size() == file.out_start0.size()) {
            // The end of the preprocessed code (such as the position of an
            // end of file error) is the end of the original code: the last
            // elements of `out_start0` and `in_start0` hold both ends
            in_pos = file.in_start0.back();
            return true;
        }
        uint32_t interval0 = bisection(file.out_start0, pos)-1;
        // Check for out-of-bounds access which can happen with invalid
        // locations from imported symbols
        if (interval0 >= file.interval_type0.size()) {
            return false;
        }
        if (file.interval_type0[interval0] == 0) {
            // 1:1 interval
            uint32_t rel_pos0 = pos - file.out_start0[interval0];
            in_pos = file.in_start0[interval0] + rel_pos0;
        } else {
            // many to many interval: every position in the "out" code maps to
            // the whole interval in the "in" code. `show_last` tells whether
            // `pos` ends a location, not where `pos` is in the interval: a
            // one-character expansion starts and ends at the same position.
            if (show_last) {
                // Return the end of the interval in "in" code
                in_pos = file.in_start0[interval0]+file.in_size0[interval0]-1;
            } else {
                // Return the beginning of the interval in "in" code
                in_pos = file.in_start0[interval0];
            }
        }
        return true;
    }

    // Note: This function is currently only used for positions from the main
    // file (obtained via linecol_to_pos which uses files[0]). It does NOT
    // handle global offsets for imported modules because linecol_to_pos cannot
    // produce modfile positions. If this function is ever extended to handle
    // modfile positions, it would need symmetric global_offset handling like
    // output_to_input_pos has.
    uint32_t input_to_output_pos(uint32_t in_pos, bool show_last) const {
        // Determine which file this position belongs to
        uint32_t index = bisection(file_ends, in_pos);
        if (index != 0 && index == file_ends.size()) index -= 1;
        const FileLocations &file = files[index];
        if (file.in_start.size() == 0) return 0;
        // The position in the code that the prescanner read: the
        // preprocessed code if the preprocessor was used
        uint32_t pos = in_pos;
        if (file.preprocessor && !file.interval_type0.empty()) {
            uint32_t interval0 = bisection(file.in_start0, in_pos)-1;
            if (interval0 >= file.interval_type0.size()) {
                // The end of the original code
                interval0 = file.interval_type0.size()-1;
            }
            uint32_t out_end0 = file.out_start0[interval0+1];
            if (file.interval_type0[interval0] == 0) {
                // 1:1 interval
                uint32_t rel_pos0 = in_pos - file.in_start0[interval0];
                if (rel_pos0 < file.in_size0[interval0]) {
                    pos = file.out_start0[interval0] + rel_pos0;
                } else {
                    // The position is in text that the preprocessor
                    // removed, such as a directive or a skipped line: use
                    // the last character before it
                    pos = out_end0 > 0 ? out_end0-1 : 0;
                }
            } else {
                // many to many interval
                if (in_pos == file.in_start0[interval0]
                        + file.in_size0[interval0] - 1 || show_last) {
                    // The end of the interval in "in" code
                    // Return the end of the interval in "out" code
                    pos = out_end0 > 0 ? out_end0-1 : 0;
                } else {
                    // Otherwise return the beginning of the interval in "out"
                    pos = file.out_start0[interval0];
                }
            }
        }
        uint32_t interval = bisection(file.in_start, pos)-1;
        uint32_t rel_pos = pos - file.in_start[interval];
        return file.out_start[interval] + rel_pos;
    }

    // Converts given line and column to the position in the original code
    // `line` and `col` starts from 1
    // uses precomputed `in_newlines` (`in_newlines0` if the preprocessor was
    // used) to compute the position
    uint64_t linecol_to_pos(uint16_t line, uint16_t col) {
        // in_newlines holds the newlines of the preprocessed code if the
        // preprocessor was used, but `line` is a line of the original code
        const std::vector<uint32_t> &newlines = files[0].preprocessor
            ? files[0].in_newlines0 : files[0].in_newlines;
        uint64_t pos = 0;
        uint64_t l = 1;
        while(true) {
            if (l == line) break;
            if (l >= newlines.size()) return 0;
            l++;
        }
        // `col` is 1-based: the line starts at column 1
        if ( l == 1 ) pos = col > 0 ? col - 1 : 0;
        else pos = newlines[l-2] + col;
        return pos;
    }

    // Converts a linear position `position` to a (line, col) tuple
    // `position` starts from 0
    // `line` and `col` starts from 1
    // `in_newlines` starts from 0
    // Returns the file the position is in.
    const FileLocations *pos_to_linecol(uint32_t position, uint32_t &line,
            uint32_t &col, std::string &filename) const {
        // Determine where the error is from using position, i.e., loc
        uint32_t index = bisection(file_ends, position);
        if (index != 0 && index == file_ends.size()) index -= 1;
        filename = files[index].in_filename;
        // Get the actual location by subtracting the previous file size.
        if (index > 0) position -= file_ends[index - 1];
        if (files[index].preprocessor) {
            file_pos_to_linecol(files[index].in_newlines0, position, line, col);
        } else {
            file_pos_to_linecol(files[index].in_newlines, position, line, col);
        }
        return &files[index];
    }

    // Converts a linear position `position` in a file with the given
    // positions of `\n` to a (line, col) tuple
    static void file_pos_to_linecol(const std::vector<uint32_t> &newlines,
            uint32_t position, uint32_t &line, uint32_t &col) {
        int32_t interval = bisection(newlines, position);
        if (interval >= 1 && position == newlines[interval-1]) {
            // position is exactly the \n character, make sure `line` is
            // the line with \n, and `col` points to the position of \n
            interval -= 1;
        }
        line = interval+1;
        if (line == 1) {
            col = position+1;
        } else {
            col = position-newlines[interval-1];
        }
    }

    // The innermost INCLUDE file whose expansion holds the position `out_pos`
    // of the output code, with `in_pos` set to the position in the original
    // code of that file. Returns nullptr when the position is not in an
    // INCLUDE file.
    const FileLocations *include_at(uint32_t out_pos, uint32_t &in_pos) const {
        if (files.empty()) return nullptr;
        if (!file_ends.empty() && out_pos > file_ends.back()) return nullptr;
        uint32_t index = bisection(file_ends, out_pos);
        if (index != 0 && index == file_ends.size()) index -= 1;
        const FileLocations *file = &files[index];
        const FileLocations *include = nullptr;
        while (true) {
            uint32_t n_intervals = bisection(file->out_start, out_pos);
            if (n_intervals == 0) return nullptr;
            uint32_t interval = n_intervals-1;
            uint32_t rel_pos = out_pos - file->out_start[interval];
            auto it = std::lower_bound(file->include_intervals.begin(),
                file->include_intervals.end(), interval);
            if (it == file->include_intervals.end() || *it != interval) {
                in_pos = file->in_start[interval] + rel_pos;
                return include;
            }
            include = &file->includes[it - file->include_intervals.begin()];
            file = include;
            out_pos = rel_pos;
        }
    }

    // The innermost file read by the C preprocessor's `#include` whose
    // preprocessed code holds the position `out_pos` of the output code,
    // with `in_pos` set to the position in the original code of that file,
    // see `output_to_input_pos` for `show_last`. Returns nullptr when the
    // position is not in such a file.
    const FileLocations *cpp_include_at(uint32_t out_pos, bool show_last,
            uint32_t &in_pos) const {
        if (files.empty()) return nullptr;
        if (!file_ends.empty() && out_pos > file_ends.back()) return nullptr;
        uint32_t index = bisection(file_ends, out_pos);
        if (index != 0 && index == file_ends.size()) index -= 1;
        const FileLocations *file = &files[index];
        if (!file->preprocessor || file->cpp_includes.empty()) return nullptr;
        uint32_t n_intervals = bisection(file->out_start, out_pos);
        if (n_intervals == 0) return nullptr;
        uint32_t interval = n_intervals-1;
        uint32_t pos = file->in_start[interval]
            + (out_pos - file->out_start[interval]);
        return cpp_include_at_preprocessed_pos(*file, pos, show_last, in_pos);
    }

    // The innermost file read by the C preprocessor's `#include` whose
    // preprocessed code holds the position `pos` of the preprocessed code of
    // `file0`, with `in_pos` set to the position in the original code of that
    // file, see `output_to_input_pos` for `show_last`. Returns nullptr when
    // the position is not in such a file.
    static const FileLocations *cpp_include_at_preprocessed_pos(
            const FileLocations &file0, uint32_t pos, bool show_last,
            uint32_t &in_pos) {
        const FileLocations *file = &file0;
        const FileLocations *include = nullptr;
        while (true) {
            auto it = std::upper_bound(file->cpp_include_starts.begin(),
                file->cpp_include_starts.end(), pos);
            if (it == file->cpp_include_starts.begin()) break;
            size_t i = it - file->cpp_include_starts.begin() - 1;
            const FileLocations &candidate = file->cpp_includes[i];
            uint32_t rel_pos = pos - file->cpp_include_starts[i];
            if (candidate.out_start0.empty()
                    || rel_pos >= candidate.out_start0.back()) {
                break;
            }
            include = &candidate;
            file = include;
            pos = rel_pos;
        }
        if (include == nullptr
                || !preprocessed_to_input_pos(*include, pos, show_last, in_pos)) {
            return nullptr;
        }
        return include;
    }

    // Converts a position `out_pos` in the output code (such as
    // `Location::first` or `Location::last` of an AST or ASR node) to a
    // (line, col) tuple in the original code, see `output_to_input_pos` for
    // `show_last`. Returns the file the position is in.
    const FileLocations *output_pos_to_linecol(uint32_t out_pos,
            bool show_last, uint32_t &line, uint32_t &col,
            std::string &filename) const {
        uint32_t in_pos;
        const FileLocations *include = include_at(out_pos, in_pos);
        if (include != nullptr) {
            filename = include->in_filename;
            file_pos_to_linecol(include->in_newlines, in_pos, line, col);
            return include;
        }
        include = cpp_include_at(out_pos, show_last, in_pos);
        if (include != nullptr) {
            filename = include->in_filename;
            file_pos_to_linecol(include->in_newlines0, in_pos, line, col);
            return include;
        }
        return pos_to_linecol(output_to_input_pos(out_pos, show_last), line,
            col, filename);
    }

    // Like `output_pos_to_linecol`, with the logical line and file set by
    // the line directives (see `FileLocations::line_directives`)
    void output_pos_to_logical_linecol(uint32_t out_pos, bool show_last,
            uint32_t &line, uint32_t &col, std::string &filename) const {
        const FileLocations *file = output_pos_to_linecol(out_pos, show_last,
            line, col, filename);
        const FileLocations::LineDirective *directive
            = file->line_directive_at(line);
        if (directive != nullptr) {
            line = directive->logical(line);
            filename = directive->filename;
        }
    }

    void get_newlines(const std::string &s, std::vector<uint32_t> &newlines) {
        for (uint32_t pos=0; pos < s.size(); pos++) {
            if (s[pos] == '\n') newlines.push_back(pos);
        }
    }

    // The text of the file the given position is in, or nullptr when that file
    // has to be read from disk.
    const std::string *source_at(uint32_t position) const {
        if (file_ends.empty()) return nullptr;
        uint32_t index = bisection(file_ends, position);
        if (index != 0 && index == file_ends.size()) index -= 1;
        if (files[index].source.empty()) return nullptr;
        return &files[index].source;
    }

    void init_simple(const std::string &input) {
        uint32_t n = location_size_to_uint32(input.size());
        files.back().out_start = {0, n};
        files.back().in_start = {0, n};
        get_newlines(input, files.back().in_newlines);
    }

};


} // namespace LCompilers


#endif
