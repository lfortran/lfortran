#include <algorithm>

#include <lfortran/parser/preprocessor_internal.h>

namespace LCompilers::LFortran::cpp_detail {

void SpliceMap::add(size_t spliced_pos, size_t orig_pos) {
    if (spliced.back() == spliced_pos) {
        orig.back() = source_offset(orig_pos);
    } else {
        spliced.push_back(source_offset(spliced_pos));
        orig.push_back(source_offset(orig_pos));
    }
}

size_t SpliceMap::piece(uint32_t pos) const {
    return std::upper_bound(spliced.begin(), spliced.end(), pos)
        - spliced.begin() - 1;
}

uint32_t SpliceMap::map(uint32_t pos) const {
    size_t k = piece(pos);
    return orig[k] + (pos - spliced[k]);
}

// Splice lines like the (traditional) C preprocessor does before anything
// else: every backslash followed by optional horizontal whitespace and a
// newline is removed, everywhere in the source. The removed newlines are
// emitted after the end of the logical line, so that the following lines keep
// their line numbers. Returns false if there is nothing to splice.
bool splice_lines(const std::string &input, std::string &out,
        SpliceMap &splices) {
    size_t n = input.size();
    size_t pending = 0;
    bool spliced = false;
    size_t i = 0;
    out.reserve(n);
    while (i < n) {
        char c = input[i];
        if (c == '\\') {
            size_t j = i + 1;
            while (j < n && is_directive_blank(static_cast<unsigned char>(input[j]))) {
                j++;
            }
            if (j < n && input[j] == '\n') {
                spliced = true;
                splices.newlines.push_back(
                    source_offset(out.empty() ? 0 : out.size() - 1));
                pending++;
                i = j + 1;
                splices.add(out.size(), i);
                continue;
            }
        }
        if (c == '\n') splices.newlines.push_back(source_offset(out.size()));
        out.push_back(c);
        i++;
        if (c == '\n' && pending > 0) {
            splices.add(out.size(), i);
            out.append(pending, '\n');
            splices.add(out.size(), i);
            pending = 0;
        }
    }
    if (pending > 0) {
        splices.add(out.size(), i);
        out.append(pending, '\n');
        splices.add(out.size(), i);
    }
    return spliced;
}

void unsplice_location(Location &loc, const SpliceMap &splices) {
    uint32_t first = loc.first, last = loc.last;
    loc.first = splices.map(first);
    loc.last = last < first ? loc.first : splices.map(last);
}

void unsplice_file_locations(LocationManager &lm, const std::string &input,
        const SpliceMap &splices, size_t n_newlines0, size_t n_starts,
        size_t n_intervals) {
    LocationManager::FileLocations &fl = lm.files.back();
    // Line numbers refer to the original text
    fl.in_newlines0.resize(n_newlines0);
    lm.get_newlines(input, fl.in_newlines0);
    // Map the intervals created for the spliced text to the original text,
    // splitting the 1:1 intervals where a line was spliced
    std::vector<uint32_t> out_start0(fl.out_start0.begin(),
        fl.out_start0.begin() + n_starts);
    std::vector<uint32_t> in_start0(fl.in_start0.begin(),
        fl.in_start0.begin() + n_starts);
    std::vector<uint32_t> in_size0(fl.in_size0.begin(),
        fl.in_size0.begin() + n_intervals);
    std::vector<uint32_t> interval_type0(fl.interval_type0.begin(),
        fl.interval_type0.begin() + n_intervals);
    size_t n_new = fl.in_size0.size() - n_intervals;
    for (size_t k = 0; k < n_new; k++) {
        uint32_t out = fl.out_start0[n_starts + k];
        uint32_t in = fl.in_start0[n_starts + k];
        uint32_t size = fl.in_size0[n_intervals + k];
        uint32_t type = fl.interval_type0[n_intervals + k];
        if (type == 0) {
            uint32_t in_end = in + (fl.out_start0[n_starts + k + 1] - out);
            for (;;) {
                size_t next = splices.piece(in) + 1;
                uint32_t piece_end = in_end;
                if (next < splices.spliced.size()
                        && splices.spliced[next] < in_end) {
                    piece_end = splices.spliced[next];
                }
                out_start0.push_back(out);
                in_start0.push_back(splices.map(in));
                in_size0.push_back(piece_end - in);
                interval_type0.push_back(0);
                if (piece_end == in_end) break;
                out += piece_end - in;
                in = piece_end;
            }
        } else {
            uint32_t orig_in = splices.map(in);
            out_start0.push_back(out);
            in_start0.push_back(orig_in);
            in_size0.push_back(size == 0 ? 0
                : splices.map(in + size - 1) + 1 - orig_in);
            interval_type0.push_back(type);
        }
    }
    out_start0.push_back(fl.out_start0.back());
    in_start0.push_back(source_offset(input.size()));
    fl.out_start0 = std::move(out_start0);
    fl.in_start0 = std::move(in_start0);
    fl.in_size0 = std::move(in_size0);
    fl.interval_type0 = std::move(interval_type0);
}

} // namespace LCompilers::LFortran::cpp_detail
