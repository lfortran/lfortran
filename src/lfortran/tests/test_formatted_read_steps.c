// A formatted READ in steps gives the same result as one call with all items,
// wherever the steps end in the format.
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <libasr/runtime/lfortran_intrinsics.h>

enum { MAX_ITEMS = 12, WIDTH = 8 };
// CHILD and CHILD_NO: the READ is in a defined input procedure that a READ with
// ADVANCE='yes' or 'no' calls.
enum { ADVANCE, ADVANCE_NO, CHILD, CHILD_NO, N_MODES };
enum { FILE_SEQUENTIAL, FILE_STREAM, INTERNAL, INTERNAL_ARRAY, N_SOURCES };

typedef struct {
    const char *types;  // of the items: i, r or a
    const char *fmt;
    const char *records[5];
} Case;

static const Case cases[] = {
    // Reversion, also to a group with a repeat count
    {"iiiiii", "(2i3)", {" 11 12 13", " 21 22 23", " 31 32 33"}},
    {"iririri", "(i3,2(f4.1,i2))", {" 11 1.5 2 3.5 4", " 5.5 6"}},
    {"iiiiii", "(i1,(2i2))", {"1 2 3 4", " 5 6", " 7 8", "9"}},
    // Nested, unlimited and deep groups
    {"iaaiiaaiiaai", "(2(i1,2(a1,1x),i1))", {"1a b 23c d 4", "5e f 6"}},
    {"iiiii", "(i2,*(i3,1x))", {" 1 11  12  13  14 "}},
    {"iiii", "((((((((((i2,1x))))))))))", {" 1  2", " 3", " 4", " 5"}},
    // Control edits between and after the items
    {"iii", "(i2,/,i2,t1,i1,//)", {" 1", "72", " 3", " 4", " 5"}},
    {"iii", "(i2,:,/,3x,i2,tl2,i1,tr2,/)", {" 1", "   45", " 6", " 7"}},
    {"iii", "(3(i2,:,/),'x',i9)", {" 1", " 2", " 3", " 4"}},
    {"rrii", "(1p,f6.2,0p,f6.2,bz,i3,bn,i3)", {" 12.50 12.50 1  1 "}},
    {"rir", "(dc,f5.2,1x,i1,1x,dp,f5.2)", {" 1,50 3  2.50"}},
    {"iriri", "(2 i 3, f 4 . 1)", {"  1 2.5  3 4.5", "  5"}},
    // A short record, the end of the file, a bad field
    {"iaia", "(2(i2,a3))", {" 1ab", " 2"}},
    {"iiii", "(i2)", {" 1", " 2"}},
    {"iiii", "(2i2)", {" 1x2", " 3 4"}},
    // No items for the format, no format for the items
    {"", "(1x,/,i2,/)", {" 1", " 2", " 3"}},
    {"ii", "(1x)", {" 1", " 2"}},
};

typedef struct {
    int32_t integers[MAX_ITEMS];
    float reals[MAX_ITEMS];
    char strings[MAX_ITEMS][4];
    int32_t iostat, chunk;
    char next[WIDTH];       // what the next READ of the unit gets
    int32_t next_iostat;
} Result;

static void push_items(void **list, Result *r, const char *types, int first, int last) {
    for (int i = first; i < last; i++) {
        if (types[i] == 'i') {
            _lfortran_read_target_list_push(list, 2, &r->integers[i], 0, 1);
        } else if (types[i] == 'r') {
            _lfortran_read_target_list_push(list, 4, &r->reals[i], 0, 1);
        } else {
            _lfortran_read_target_list_push(list, 0, r->strings[i], 3, 1);
        }
    }
}

// The items before `split` are one step, the others steps of `size` items.
// `size` == 0 reads all items in one call.
static Result read_case(const Case *c, int source, int mode, int split, int size) {
    int32_t unit = 10;
    const char *advance = mode == ADVANCE_NO ? "no" : "yes";
    Result r;
    memset(&r, 0, sizeof(r));
    char records[5][40];
    int n_records = 0;
    for (; n_records < 5 && c->records[n_records]; n_records++) {
        memset(records[n_records], ' ', sizeof(records[0]));
        memcpy(records[n_records], c->records[n_records], strlen(c->records[n_records]));
    }
    int n = (int)strlen(c->types);
    fchar *fmt = (fchar*)c->fmt, *adv = (fchar*)advance;
    int64_t fmt_len = (int64_t)strlen(c->fmt), adv_len = (int64_t)strlen(advance);
    if (source <= FILE_STREAM) {
        const char *access = source == FILE_STREAM ? "stream" : "sequential";
        int32_t iostat = 0;
        FILE *fp = (FILE*)_lfortran_open(unit, NULL, 0, "scratch", 7,
            "formatted", 9, (char*)access, (int64_t)strlen(access), NULL, 0, &iostat,
            NULL, 0, NULL, 0, NULL, 0, NULL, 0, NULL, 0, NULL, NULL, 0,
            NULL, 0, NULL, 0, NULL, 0, NULL, 0);
        if (iostat != 0 || fp == NULL) {
            fprintf(stderr, "open failed: iostat=%d\n", (int)iostat);
            exit(1);
        }
        for (int i = 0; i < n_records; i++) fprintf(fp, "%s\n", c->records[i]);
        rewind(fp);
    }
    if (mode >= CHILD) _lfortran_dtio_formatted_read_begin(&unit);
    if (size == 0) {
        void *list = NULL;
        push_items(&list, &r, c->types, 0, n);
        if (source <= FILE_STREAM) {
            _lfortran_formatted_read(unit, &r.iostat, &r.chunk, adv, adv_len,
                fmt, fmt_len, 1, NULL, 0, 2, list);
        } else if (source == INTERNAL) {
            _lfortran_string_formatted_read((fchar*)records[0], sizeof(records[0]),
                &r.iostat, &r.chunk, adv, adv_len, fmt, fmt_len, 1, NULL, 0, 2, list);
        } else {
            _lfortran_string_array_formatted_read((fchar*)records[0], sizeof(records[0]),
                n_records, &r.iostat, &r.chunk, adv, adv_len, fmt, fmt_len, 1, NULL, 0,
                2, list);
        }
        _lfortran_read_target_list_free(list);
    } else {
        void *state;
        if (source <= FILE_STREAM) {
            state = _lfortran_formatted_read_begin(unit, &r.iostat, &r.chunk,
                adv, adv_len, fmt, fmt_len, NULL, 0);
        } else if (source == INTERNAL) {
            state = _lfortran_string_formatted_read_begin((fchar*)records[0],
                sizeof(records[0]), &r.iostat, &r.chunk, adv, adv_len, fmt, fmt_len,
                NULL, 0);
        } else {
            state = _lfortran_string_array_formatted_read_begin((fchar*)records[0],
                sizeof(records[0]), n_records, &r.iostat, &r.chunk, adv, adv_len,
                fmt, fmt_len, NULL, 0);
        }
        for (int first = 0; first < n;) {
            int last = first < split ? split : first + size;
            if (last > n) last = n;
            void *list = NULL;
            push_items(&list, &r, c->types, first, last);
            _lfortran_formatted_read_items(state, 1, 2, list);
            _lfortran_read_target_list_free(list);
            // A step without items changes nothing
            _lfortran_formatted_read_items(state, 1, 2, NULL);
            _lfortran_formatted_read_items(state, 0);
            first = last;
        }
        _lfortran_formatted_read_end(state);
    }
    if (mode >= CHILD) {
        int32_t advance_no = mode == CHILD_NO;
        _lfortran_dtio_formatted_read_end(&unit, &advance_no);
    }
    if (source <= FILE_STREAM) {
        void *list = NULL;
        _lfortran_read_target_list_push(&list, 0, r.next, WIDTH, 1);
        _lfortran_formatted_read(unit, &r.next_iostat, NULL, (fchar*)"yes", 3,
            (fchar*)"(a)", 3, 1, NULL, 0, 2, list);
        _lfortran_read_target_list_free(list);
        _lfortran_close(unit, NULL, 0, NULL);
    }
    return r;
}

int main(void) {
    int n_failed = 0;
    for (size_t k = 0; k < sizeof(cases)/sizeof(cases[0]); k++) {
        const Case *c = &cases[k];
        int n = (int)strlen(c->types);
        for (int variant = 0; variant < N_MODES*N_SOURCES; variant++) {
            int source = variant/N_MODES;
            int mode = variant % N_MODES;
            if (source >= INTERNAL && mode != ADVANCE) continue;
            Result expected = read_case(c, source, mode, 0, 0);
            for (int split = 0; split <= n; split++) {
                for (int size = 1; size <= 3; size++) {
                    Result r = read_case(c, source, mode, split, size);
                    if (memcmp(&r, &expected, sizeof(r)) == 0) continue;
                    n_failed++;
                    fprintf(stderr, "%s: source %d, mode %d, split %d, size %d: "
                        "iostat %d, expected %d, next `%.8s`, expected `%.8s`\n",
                        c->fmt, source, mode, split, size, (int)r.iostat,
                        (int)expected.iostat, r.next, expected.next);
                }
            }
        }
    }
    // A child READ does not end the record, so the next READ of the parent's
    // unit gets the rest of it.
    const Case child = {"i", "(i3)", {" 11rest", "record"}};
    if (memcmp(read_case(&child, FILE_SEQUENTIAL, CHILD_NO, 0, 1).next, "rest", 4) != 0 ||
            memcmp(read_case(&child, FILE_SEQUENTIAL, CHILD, 0, 1).next, "record", 6) != 0) {
        n_failed++;
        fprintf(stderr, "a child READ left the unit at the wrong place\n");
    }
    return n_failed != 0;
}
