#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include "hashtable.h"
#include <math.h>
#include <complex.h>
#include <string.h>
#include <inttypes.h>
#include <time.h>
#include <float.h>
#include <limits.h>
#include <ctype.h>
#include <errno.h>  
#include <limits.h>
#include <stdint.h>
#include <stddef.h>  /* ptrdiff_t */
#include <sys/stat.h>
#if !defined(_WIN32)
#include <fcntl.h>
#if defined(__linux__) && defined(__GLIBC__) && !defined(__EMSCRIPTEN__)
#include <sys/mman.h>
#endif
#endif
#if !defined(COMPILE_TO_WASM)
#include <fenv.h>
#endif
#if !defined(COMPILE_TO_WASM) && !defined(__EMSCRIPTEN__)
#include <locale.h>
#if defined(__APPLE__)
#include <xlocale.h>
#endif
#endif

#define PI 3.14159265358979323846
// Enum for float format types to avoid string comparison
typedef enum {
    FLOAT_FORMAT_F64,     // for default 64-bit float formatting
    FLOAT_FORMAT_F32,     // for default 32-bit float formatting
    FLOAT_FORMAT_CUSTOM   // for custom format strings like "F10.5"
} FloatFormatType;

#if defined(_WIN32)
#  include <winsock2.h>
#  include <windows.h>
#  include <io.h>
#  include <direct.h>
#  define ftruncate _chsize_s
#else
#  include <unistd.h>
#if !defined(COMPILE_TO_WASM)
#  include <sys/wait.h>
#  include <spawn.h>
#  include <signal.h>
#if !defined(__EMSCRIPTEN__)
#  include <pwd.h>
#  include <sys/resource.h>
#endif
#endif
#endif

static int lfortran_fileno(FILE *fp) {
#if defined(_WIN32)
    return _fileno(fp);
#else
    return fileno(fp);
#endif
}



#if defined(__APPLE__)
#  include <sys/time.h>
#endif

#include <libasr/runtime/lfortran_intrinsics.h>
#include <libasr/runtime/lfortran_stdin.h>
#include <libasr/runtime/lfortran_interrupt.h>
#include <libasr/config.h>

/* Interrupting an interactive cell (lfortran_interrupt.h). Supported where
   the evaluator can interrupt cells: native Linux and macOS. */
#if (defined(__linux__) || defined(__APPLE__)) && !defined(COMPILE_TO_WASM) \
        && !defined(__EMSCRIPTEN__)
#include <setjmp.h>

LFORTRAN_API int _lfortran_cell_interrupt;
/* The cell's thread: where a stop returns to, and how many statements that
   must finish are running. */
static _Thread_local jmp_buf *interrupt_env;
static _Thread_local int interrupt_defer;

LFORTRAN_API void _lfortran_set_cell_interrupt(int requested)
{
    __atomic_store_n(&_lfortran_cell_interrupt, requested ? 1 : 0,
        __ATOMIC_RELAXED);
}

LFORTRAN_API int _lfortran_cell_interrupt_requested(void)
{
    return __atomic_load_n(&_lfortran_cell_interrupt, __ATOMIC_RELAXED);
}

LFORTRAN_API void _lfortran_set_interrupt_env(void *env)
{
    interrupt_env = (jmp_buf *)env;
    interrupt_defer = 0;
}

LFORTRAN_API void _lfortran_interrupt_defer_enter(void)
{
    if (interrupt_env) interrupt_defer++;
}

LFORTRAN_API void _lfortran_interrupt_defer_leave(void)
{
    if (interrupt_env && interrupt_defer > 0) interrupt_defer--;
}

LFORTRAN_API void _lfortran_stop_if_interrupted(void)
{
    jmp_buf *env = interrupt_env;
    if (env == NULL || interrupt_defer > 0
            || !_lfortran_cell_interrupt_requested()) {
        return;
    }
    interrupt_env = NULL;
    interrupt_defer = 0;
    longjmp(*env, 1);
}

/* Whether this thread runs an interruptible cell, whose runtime waits then
   look at the request. */
static inline int interrupt_armed(void)
{
    return interrupt_env != NULL;
}

/* Ends the program after a runtime error. In a cell, it ends only the
   cell: it returns to the cell's env (with 2) as an interrupt does, and the
   session goes on. */
__attribute__((noreturn))
static void error_exit(void)
{
    jmp_buf *env = interrupt_env;
    if (env != NULL) {
        interrupt_env = NULL;
        interrupt_defer = 0;
        longjmp(*env, 2);
    }
    exit(1);
}
#else
LFORTRAN_API int _lfortran_cell_interrupt;
LFORTRAN_API void _lfortran_set_cell_interrupt(int requested)
{
    _lfortran_cell_interrupt = requested ? 1 : 0;
}
LFORTRAN_API int _lfortran_cell_interrupt_requested(void)
{
    return _lfortran_cell_interrupt;
}
LFORTRAN_API void _lfortran_set_interrupt_env(void *env) { (void)env; }
LFORTRAN_API void _lfortran_interrupt_defer_enter(void) {}
LFORTRAN_API void _lfortran_interrupt_defer_leave(void) {}
LFORTRAN_API void _lfortran_stop_if_interrupted(void) {}
static inline int interrupt_armed(void) { return 0; }
/* Ends the program after a runtime error. */
#ifdef _MSC_VER
__declspec(noreturn)
#else
__attribute__((noreturn))
#endif
static void error_exit(void)
{
    exit(1);
}
#endif

static lfortran_stdin_provider stdin_provider;
static void *stdin_context;
static char *stdin_record;
static size_t stdin_record_length, stdin_record_pos;
static int stdin_status;
static void reset_stdin_units(void);

LFORTRAN_API void _lfortran_stdin_reset(void)
{
    stdin_provider = NULL;
    stdin_context = NULL;
    free(stdin_record);
    stdin_record = NULL;
    stdin_record_length = stdin_record_pos = 0;
    stdin_status = 0;
    reset_stdin_units();
}

LFORTRAN_API void _lfortran_stdin_install(lfortran_stdin_provider provider, void *context)
{
    _lfortran_stdin_reset();
    stdin_provider = provider;
    stdin_context = context;
}

static bool provided_stdin(FILE *file) {
    return stdin_provider && file == stdin;
}

static int input_end_status(FILE *file) {
    return provided_stdin(file) && stdin_status > 0 ? 5010 : -1;
}

static int input_getc(FILE *file)
{
    if (!provided_stdin(file)) return fgetc(file);
    if (stdin_record_pos == stdin_record_length) {
        if (stdin_status) return EOF;
        const char *record = NULL;
        size_t length = 0;
        int status = stdin_provider(stdin_context, &record, &length);
        if (status || (!record && length) || length == SIZE_MAX ||
                (length && memchr(record, '\n', length))) {
            stdin_status = status < 0 ? -1 : 1;
            return EOF;
        }
        char *buffer = (char *)realloc(stdin_record, length + 1);
        if (!buffer) {
            stdin_status = 1;
            return EOF;
        }
        stdin_record = buffer;
        if (length) memcpy(stdin_record, record, length);
        stdin_record[length] = '\n';
        stdin_record_length = length + 1;
        stdin_record_pos = 0;
    }
    return (unsigned char)stdin_record[stdin_record_pos++];
}

static int input_ungetc(int c, FILE *file)
{
    if (!provided_stdin(file)) return ungetc(c, file);
    if (c == EOF || !stdin_record_pos) return EOF;
    stdin_record[--stdin_record_pos] = (char)c;
    return (unsigned char)c;
}

static int input_eof(FILE *file) {
    if (!provided_stdin(file)) return feof(file);
    return stdin_status < 0 && stdin_record_pos == stdin_record_length;
}

static int input_error(FILE *file) {
    if (!provided_stdin(file)) return ferror(file);
    return stdin_status > 0;
}

static char *input_gets(char *buffer, int size, FILE *file)
{
    if (!provided_stdin(file)) return fgets(buffer, size, file);
    if (size <= 0) return NULL;
    int i = 0, c = 0;
    while (i < size - 1 && (c = input_getc(file)) != EOF) {
        buffer[i++] = (char)c;
        if (c == '\n') break;
    }
    buffer[i] = '\0';
    return i || size == 1 ? buffer : NULL;
}

#if defined(__linux__) && defined(__GLIBC__) \
        && !defined(__EMSCRIPTEN__) && defined(LFORTRAN_READAHEAD_THREADS)
#define LFORTRAN_READAHEAD 1
#include <pthread.h>
#endif

#ifdef LFORTRAN_READAHEAD
static int64_t ra_big_read(FILE *file, void *buffer, size_t bytes);
#endif

static size_t input_read(void *buffer, size_t size, size_t count, FILE *file)
{
#ifdef LFORTRAN_READAHEAD
    if (size && count <= SIZE_MAX / size && size * count >= (1u << 20)) {
        int64_t got = ra_big_read(file, buffer, size * count);
        if (got >= 0) return (size_t)got / size;
    }
#endif
    if (!provided_stdin(file)) return fread(buffer, size, count, file);
    if (!size || count > SIZE_MAX / size) return 0;
    size_t i = 0, bytes = size * count;
    int c;
    while (i < bytes && (c = input_getc(file)) != EOF) {
        ((unsigned char *)buffer)[i++] = (unsigned char)c;
    }
    return i / size;
}

// Locale-independent ("C" LC_NUMERIC) formatting and parsing helpers.
// Fortran numeric I/O follows Fortran DECIMAL= / DP / DC semantics
// independently of the process's active C locale (e.g. de_DE.UTF-8).
#if !defined(_WIN32) && !defined(COMPILE_TO_WASM) && !defined(__EMSCRIPTEN__)

typedef locale_t lf_c_locale_guard_t;

static locale_t lf_get_c_locale(void) {
    static locale_t c_loc = (locale_t)0;
    locale_t loc = __atomic_load_n(&c_loc, __ATOMIC_ACQUIRE);
    if (loc == (locale_t)0) {
        locale_t created = newlocale(LC_NUMERIC_MASK, "C", (locale_t)0);
        if (created != (locale_t)0) {
            locale_t expected = (locale_t)0;
            if (__atomic_compare_exchange_n(&c_loc, &expected, created,
                    false, __ATOMIC_RELEASE, __ATOMIC_ACQUIRE)) {
                loc = created;
            } else {
                freelocale(created);
                loc = expected;
            }
        }
    }
    return loc;
}

static inline lf_c_locale_guard_t lf_c_locale_enter(void) {
    locale_t cloc = lf_get_c_locale();
    return cloc != (locale_t)0 ? uselocale(cloc) : (locale_t)0;
}

static inline void lf_c_locale_leave(lf_c_locale_guard_t prev) {
    if (prev != (locale_t)0) {
        uselocale(prev);
    }
}

static int lf_c_vsnprintf(char *buf, size_t size, const char *fmt, va_list ap) {
    lf_c_locale_guard_t prev = lf_c_locale_enter();
    int n = vsnprintf(buf, size, fmt, ap);
    lf_c_locale_leave(prev);
    return n;
}

static int lf_c_vsprintf(char *buf, const char *fmt, va_list ap) {
    lf_c_locale_guard_t prev = lf_c_locale_enter();
    int n = vsprintf(buf, fmt, ap);
    lf_c_locale_leave(prev);
    return n;
}

static int lf_c_vsscanf(const char *str, const char *fmt, va_list ap) {
    lf_c_locale_guard_t prev = lf_c_locale_enter();
    int n = vsscanf(str, fmt, ap);
    lf_c_locale_leave(prev);
    return n;
}

static float lf_c_strtof(const char *nptr, char **endptr) {
    lf_c_locale_guard_t prev = lf_c_locale_enter();
    float v = strtof(nptr, endptr);
    lf_c_locale_leave(prev);
    return v;
}

static double lf_c_strtod(const char *nptr, char **endptr) {
    lf_c_locale_guard_t prev = lf_c_locale_enter();
    double v = strtod(nptr, endptr);
    lf_c_locale_leave(prev);
    return v;
}

static long double lf_c_strtold(const char *nptr, char **endptr) {
    lf_c_locale_guard_t prev = lf_c_locale_enter();
    long double v = strtold(nptr, endptr);
    lf_c_locale_leave(prev);
    return v;
}

#elif defined(_WIN32) && (defined(_MSC_VER) || defined(_UCRT))

typedef int lf_c_locale_guard_t;

static _locale_t lf_get_c_locale(void) {
    static void * volatile c_loc = NULL;
    void *loc = c_loc;
    if (loc == NULL) {
        _locale_t created = _create_locale(LC_NUMERIC, "C");
        if (created != NULL) {
            void *prev = InterlockedCompareExchangePointer(&c_loc, (void *)created, NULL);
            if (prev == NULL) {
                loc = (void *)created;
            } else {
                _free_locale(created);
                loc = prev;
            }
        }
    }
    return (_locale_t)loc;
}

static inline lf_c_locale_guard_t lf_c_locale_enter(void) { return 0; }
static inline void lf_c_locale_leave(lf_c_locale_guard_t prev) { (void)prev; }

static int lf_c_vsnprintf(char *buf, size_t size, const char *fmt, va_list ap) {
    _locale_t cloc = lf_get_c_locale();
    if (cloc == NULL) {
        return vsnprintf(buf, size, fmt, ap);
    }
    if (buf == NULL || size == 0) {
        return _vscprintf_l(fmt, cloc, ap);
    }
    va_list ap_copy;
    va_copy(ap_copy, ap);
    int n = _vsnprintf_l(buf, size, fmt, cloc, ap);
    if (n < 0 || (size_t)n >= size) {
        buf[size - 1] = '\0';
        n = _vscprintf_l(fmt, cloc, ap_copy);
    }
    va_end(ap_copy);
    return n;
}

static int lf_c_vsprintf(char *buf, const char *fmt, va_list ap) {
    _locale_t cloc = lf_get_c_locale();
    return cloc != NULL ? _vsprintf_l(buf, fmt, cloc, ap) : vsprintf(buf, fmt, ap);
}

static int lf_c_vsscanf(const char *str, const char *fmt, va_list ap) {
    _locale_t cloc = lf_get_c_locale();
    return cloc != NULL ? _vsscanf_l(str, fmt, cloc, ap) : vsscanf(str, fmt, ap);
}

static float lf_c_strtof(const char *nptr, char **endptr) {
    _locale_t cloc = lf_get_c_locale();
    return cloc != NULL ? _strtof_l(nptr, endptr, cloc) : strtof(nptr, endptr);
}

static double lf_c_strtod(const char *nptr, char **endptr) {
    _locale_t cloc = lf_get_c_locale();
    return cloc != NULL ? _strtod_l(nptr, endptr, cloc) : strtod(nptr, endptr);
}

static long double lf_c_strtold(const char *nptr, char **endptr) {
    _locale_t cloc = lf_get_c_locale();
    return cloc != NULL ? _strtold_l(nptr, endptr, cloc) : strtold(nptr, endptr);
}

#else

typedef int lf_c_locale_guard_t;
static inline lf_c_locale_guard_t lf_c_locale_enter(void) { return 0; }
static inline void lf_c_locale_leave(lf_c_locale_guard_t prev) { (void)prev; }

static int lf_c_vsnprintf(char *buf, size_t size, const char *fmt, va_list ap) {
    return vsnprintf(buf, size, fmt, ap);
}

static int lf_c_vsprintf(char *buf, const char *fmt, va_list ap) {
    return vsprintf(buf, fmt, ap);
}

static int lf_c_vsscanf(const char *str, const char *fmt, va_list ap) {
    return vsscanf(str, fmt, ap);
}

static float lf_c_strtof(const char *nptr, char **endptr) {
    return strtof(nptr, endptr);
}

static double lf_c_strtod(const char *nptr, char **endptr) {
    return strtod(nptr, endptr);
}

static long double lf_c_strtold(const char *nptr, char **endptr) {
    return strtold(nptr, endptr);
}

#endif

static int lf_c_snprintf(char *buf, size_t size, const char *fmt, ...) {
    va_list ap;
    va_start(ap, fmt);
    int n = lf_c_vsnprintf(buf, size, fmt, ap);
    va_end(ap);
    return n;
}

static int lf_c_sprintf(char *buf, const char *fmt, ...) {
    va_list ap;
    va_start(ap, fmt);
    int n = lf_c_vsprintf(buf, fmt, ap);
    va_end(ap);
    return n;
}

static int lf_c_sscanf(const char *str, const char *fmt, ...) {
    va_list ap;
    va_start(ap, fmt);
    int n = lf_c_vsscanf(str, fmt, ap);
    va_end(ap);
    return n;
}

static inline double lf_c_atof(const char *nptr) {
    return lf_c_strtod(nptr, NULL);
}

/* ---- real(16) / binary128 support ---- */
#include "lfortran_float128_quadmath.h"
#include "lfortran_float128.c"
/* ---- integer(16) / int128 support ---- */
#include "lfortran_int128.h"
#include "lfortran_int128.c"
#include "lfortran_erfc_scaled.h"
#include "lfortran_trig.h"
#include "lfortran_complex128.h"
/* ----------------------------------------------------- */
/* --- Memory debug implementation (Compiler's side) --- */
/* ----------------------------------------------------- */
#define MEM_DEBUG_INITIAL_BUCKETS 1024

typedef struct Alloc_info {
    size_t size;
} Alloc_info;

static unsigned long mem_debugger_HASH(void* const ptr) { // Thomas Wang hash
    // Hash only; truncating the address where unsigned long is narrower is fine.
    unsigned long v = (unsigned long)(uintptr_t)ptr;
    v ^= v >> 16;
    v *= 0x45d9f3b;
    v ^= v >> 16;
    return v;
}

static int mem_debugger_EQUAL(void *a, void *b){
    return (a == b);
}

DEFINE_HASHTABLE_FOR_TYPES(void*, Alloc_info, mem_debugger)

static mem_debugger mem_dbg_hashTable = {NULL, 0, 0, 0};

// Create `Alloc_info` and map to the ptr
static void register_ptr(void* const ptr, size_t size){
    if(!ptr) return;
    if(!mem_dbg_hashTable.buckets) mem_debugger_init(&mem_dbg_hashTable, MEM_DEBUG_INITIAL_BUCKETS);

    Alloc_info a;
    a.size = size;
    mem_debugger_insert(&mem_dbg_hashTable, ptr, a);
}

static void* dbg_malloc(void *context, int64_t size) {
    (void)context;
    size_t alloc_size = (size_t)size;
    void *ptr = malloc(alloc_size);
    if(alloc_size && !ptr) fprintf(stderr, "ERROR : Unexpected error at dbg_malloc\n");
    register_ptr(ptr, alloc_size);
    return ptr;

}
static void dbg_free(void *context, void *ptr) {
    (void)context;
    if (!ptr) return;
    if(!mem_dbg_hashTable.buckets){
        fprintf(stderr, "Error: at dbg_free -- hastable not initialized\n");
        error_exit();
    }
    Alloc_info *found = mem_debugger_get(&mem_dbg_hashTable, ptr);
    if (!found) {
        fprintf(stderr, "Error: at dbg_free -- ptr not found\n");
        error_exit();
    }
    free(ptr);
    mem_debugger_remove(&mem_dbg_hashTable, ptr);
}

static void* dbg_calloc(void *context, int64_t nmemb, int64_t size) {
    (void)context;
    size_t count = (size_t)nmemb;
    size_t alloc_size = (size_t)size;
    void *ptr = calloc(count, alloc_size);
    if((alloc_size * count) && !ptr) fprintf(stderr, "ERROR : Unexpected error at dbg_calloc\n");
    register_ptr(ptr, alloc_size * count);
    return ptr;
}

static void  *dbg_realloc(void *context, void *ptr, int64_t size){
    if (!ptr) {
        return dbg_malloc(context, size);
    }
    if (size == 0) {
        dbg_free(context, ptr);
        return NULL;
    }

    size_t alloc_size = (size_t)size;
    void *new_ptr = realloc(ptr, alloc_size);
    if (alloc_size && !new_ptr) {
        fprintf(stderr, "ERROR : Unexpected error at dbg_realloc\n");
        return NULL;
    }

    if(!mem_dbg_hashTable.buckets){
        fprintf(stderr, "ERROR : Unexpected error at dbg_realloc:hashtable not initialized\n");
        return NULL;
    }


    Alloc_info *found = mem_debugger_get(&mem_dbg_hashTable, ptr);
    if(!found){
        fprintf(stderr, "ERROR : Not registered ptr\n");
        error_exit();
    }

    if (new_ptr == ptr) {
        found->size = alloc_size;
    } else {
        mem_debugger_remove(&mem_dbg_hashTable, ptr);
        register_ptr(new_ptr, alloc_size);
    }

    return new_ptr;
}




// Called to report any leaks
LFORTRAN_API void _lfortran_dbg_report(void) {
    size_t leaks = 0;
    size_t total_bytes = 0;
    fprintf(stdout, "\n---------------- Memory Leak Report ----------------\n");
    for (size_t i = 0; i < mem_dbg_hashTable.num_buckets; i++) {
        if (mem_dbg_hashTable.buckets[i].state != OCCUPIED_BKT) continue;
        Alloc_info *a = &mem_dbg_hashTable.buckets[i].value;
        fprintf(stderr, "   ==> LEAK: %zu bytes\n", a->size);
        leaks++;
        total_bytes += a->size;
    }
    fprintf(stdout, "----------------------------------------------------\n");
    if (leaks){
        fprintf(stderr, "\n----------------------------------------------------\n");
        fprintf(stderr, "TOTAL LEAKS FOUND : %zu, %zu bytes total\n", leaks, total_bytes);
        fprintf(stderr, "----------------------------------------------------\n");
        error_exit();
    }
    else {
        fprintf(stdout, "NO LEAKS FOUND\n");
    }
}
/* ------------------------------------------------------------- */
/* -------------- End memory debug implementation -------------- */
/* ------------------------------------------------------------- */

static void lfortran_error(const char *message);

#if defined (WITH_LFORTRAN_ASSERT)
    #define lfortran_assert(cond, msg)\
        if(!(cond)){\
            lfortran_error(msg);\
        }
#else
    #define lfortran_assert(cond, msg) ((void)0);
#endif

// Global flag to control runtime error colors
static int _lfortran_use_runtime_colors = 0;  // disabled by default

#ifdef HAVE_RUNTIME_STACKTRACE

#ifdef COMPILE_TO_WASM
    #undef HAVE_LFORTRAN_MACHO
    #undef HAVE_LFORTRAN_LINK
#endif

#ifdef HAVE_LFORTRAN_LINK
// For dl_iterate_phdr() functionality
#  include <link.h>
#ifndef _GNU_SOURCE
struct dl_phdr_info {
    ElfW(Addr) dlpi_addr;
    const char *dlpi_name;
    const ElfW(Phdr) *dlpi_phdr;
    ElfW(Half) dlpi_phnum;
};
extern int dl_iterate_phdr (int (*__callback) (struct dl_phdr_info *,
    size_t, void *), void *__data);
#endif
#endif

#ifdef HAVE_LFORTRAN_UNWIND
// For _Unwind_Backtrace() function
// This header file does not always contain _Unwind_Backtrace()
//#  include <unwind.h>
// So we define these defines manually
typedef enum {
    _URC_NO_REASON = 0,
    _URC_FOREIGN_EXCEPTION_CAUGHT = 1,
    _URC_FATAL_PHASE2_ERROR = 2,
    _URC_FATAL_PHASE1_ERROR = 3,
    _URC_NORMAL_STOP = 4,
    _URC_END_OF_STACK = 5,
    _URC_HANDLER_FOUND = 6,
    _URC_INSTALL_CONTEXT = 7,
    _URC_CONTINUE_UNWIND = 8,
    _URC_FAILURE = 9
} _Unwind_Reason_Code;

struct _Unwind_Context;  // Opaque type, no need for full definition

typedef _Unwind_Reason_Code (*_Unwind_Trace_Fn)(struct _Unwind_Context *, void *);

extern _Unwind_Reason_Code _Unwind_Backtrace(_Unwind_Trace_Fn callback, void *data);

extern uintptr_t _Unwind_GetIP(struct _Unwind_Context *context);
#endif

#ifdef HAVE_LFORTRAN_MACHO
#  include <mach-o/dyld.h>
#endif

// Runtime Stacktrace
#define LCOMPILERS_MAX_STACKTRACE_LENGTH 200
static char *source_filename;
static char *binary_executable_path = "/proc/self/exe";

struct Stacktrace {
    uintptr_t pc[LCOMPILERS_MAX_STACKTRACE_LENGTH];
    uint64_t pc_size;
    uintptr_t current_pc;

    uintptr_t local_pc[LCOMPILERS_MAX_STACKTRACE_LENGTH];
    char *binary_filename[LCOMPILERS_MAX_STACKTRACE_LENGTH];
    uint64_t local_pc_size;

    uint64_t addresses[LCOMPILERS_MAX_STACKTRACE_LENGTH];
    uint64_t line_numbers[LCOMPILERS_MAX_STACKTRACE_LENGTH];
    // Index into the file table in `filenames_path` (UINT64_MAX if unknown)
    uint64_t file_ids[LCOMPILERS_MAX_STACKTRACE_LENGTH];
    uint64_t stack_size;
    char filenames_path[4096];
};

// Styles and Colors
#define DIM "\033[2m"
#define BOLD "\033[1m"
#define S_RESET "\033[0m"
#define MAGENTA "\033[35m"
#define C_RESET "\033[39m"

#endif // HAVE_RUNTIME_STACKTRACE

#ifdef HAVE_LFORTRAN_MACHO
    #define INT64 "%lld"
#elif HAVE_BUILD_TO_WASM
    #define INT64 "%lld"
#else
    #define INT64 "%ld"
#endif

#define MIN(x, y) ((x < y) ? x : y)
#define MAX(x, y) ((x < y) ? y : x)

/* --- Default allocator implementation --- */

static void* default_alloc(void* context, int64_t size) {
    (void)context;
    return malloc((size_t)size);
}

static void* default_realloc_func(void* context, void* ptr, int64_t new_size) {
    (void)context;
    return realloc(ptr, (size_t)new_size);
}

static void default_dealloc(void* context, void* ptr) {
    (void)context;
    free(ptr);
}

static lfortran_allocator_t _default_allocator = {
    default_alloc,
    default_realloc_func,
    default_dealloc,
    NULL
};

static lfortran_allocator_t compiler_mem_dbg_allocator = {
    dbg_malloc,
    dbg_realloc,
    dbg_free,
    NULL
};

#if defined(__GLIBC__) && !defined(__EMSCRIPTEN__) && !defined(COMPILE_TO_WASM)
#include <malloc.h>
__attribute__((constructor))
static void _lfortran_tune_glibc_malloc(void) {
    /* Keep megabyte-sized work and ALLOCATABLE/POINTER arrays hot in glibc's
       brk arena instead of hitting mmap/munmap and kernel page-fault zeroing.
       Calling mallopt(M_MMAP_THRESHOLD, N) disables glibc's dynamic threshold
       growth (which otherwise grows up to 32 MB on 64-bit Linux), so set the
       threshold to 64 MB (and trim threshold to 128 MB) to avoid capping
       glibc below its own 32 MB dynamic limit and to cover 16-64 MB grids. */
    mallopt(M_MMAP_THRESHOLD, 64 * 1024 * 1024);
    mallopt(M_TRIM_THRESHOLD, 128 * 1024 * 1024);
}
#endif

LFORTRAN_API lfortran_allocator_t* _lfortran_get_default_allocator(void) {
    return &_default_allocator;
}

LFORTRAN_API lfortran_allocator_t* _lfortran_get_compiler_mem_dbg_allocator(void) {
    return &compiler_mem_dbg_allocator;
}

/* --- CFI allocation helpers --- */
/* Route CFI_allocate/CFI_deallocate through the debug allocator when
   --detect-leaks is active, so that C-side frees are properly tracked. */

static int _cfi_debug_mode = 0;

LFORTRAN_API void _lfortran_set_cfi_debug_mode(int mode) {
    _cfi_debug_mode = mode;
}

LFORTRAN_API void* _lfortran_cfi_calloc(size_t nmemb, size_t size) {
    if (_cfi_debug_mode) {
        return dbg_calloc(NULL, (int64_t)nmemb, (int64_t)size);
    }
    return calloc(nmemb, size);
}

LFORTRAN_API void _lfortran_cfi_free(void* ptr) {
    if (_cfi_debug_mode) {
        dbg_free(NULL, ptr);
    } else {
        free(ptr);
    }
}

/* --- End default allocator --- */

/* Internal allocation wrappers — used for memory that stays within the
   runtime and is never returned to compiler-generated code. */

#ifdef LFORTRAN_INTERNAL_ALLOC_CHECK

/* ---------- Leak-detector bookkeeping ---------- */

#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
static SRWLOCK _internal_alloc_mutex = SRWLOCK_INIT;
#define ALLOC_LOCK()   AcquireSRWLockExclusive(&_internal_alloc_mutex)
#define ALLOC_UNLOCK() ReleaseSRWLockExclusive(&_internal_alloc_mutex)
#else
#include <pthread.h>
static pthread_mutex_t _internal_alloc_mutex = PTHREAD_MUTEX_INITIALIZER;
#define ALLOC_LOCK()   pthread_mutex_lock(&_internal_alloc_mutex)
#define ALLOC_UNLOCK() pthread_mutex_unlock(&_internal_alloc_mutex)
#endif

typedef struct {
    void       *ptr;
    const char *file;
    int         line;
    size_t      size;
    uint64_t    serial;
} _internal_alloc_record;

static _internal_alloc_record *_internal_alloc_table = NULL;
static size_t _internal_alloc_count    = 0;
static size_t _internal_alloc_capacity = 0;
/* Serial number of the next allocation: records are numbered in the order
   they are made, so a live record can be attributed to the statement that
   was executing when it was made. */
static uint64_t _internal_alloc_serial = 0;
/* Allocations older than this were abandoned by an interrupted cell
   (_lfortran_reset_after_interrupt); they are not reported. */
static uint64_t _internal_alloc_abandoned_serial = 0;

static void _internal_alloc_record_add(void *ptr, size_t size,
                                       const char *file, int line)
{
    if (ptr == NULL) return;
    if (_internal_alloc_count == _internal_alloc_capacity) {
        _internal_alloc_capacity = _internal_alloc_capacity == 0
                                   ? 256 : _internal_alloc_capacity * 2;
        _internal_alloc_table = (_internal_alloc_record *)realloc(
            _internal_alloc_table,
            _internal_alloc_capacity * sizeof(_internal_alloc_record));
    }
    _internal_alloc_record *r = &_internal_alloc_table[_internal_alloc_count++];
    r->ptr  = ptr;
    r->file = file;
    r->line = line;
    r->size = size;
    r->serial = _internal_alloc_serial++;
}

static int _internal_alloc_record_remove(void *ptr,
                                          const char *file, int line)
{
    if (ptr == NULL) return 1;
    for (size_t i = 0; i < _internal_alloc_count; i++) {
        if (_internal_alloc_table[i].ptr == ptr) {
            _internal_alloc_table[i] =
                _internal_alloc_table[--_internal_alloc_count];
            return 1;
        }
    }
    fprintf(stderr,
            "INTERNAL ALLOC CHECK: free of untracked pointer %p "
            "at %s:%d\n", ptr, file, line);
    error_exit();
}

static void *_lfortran_internal_malloc_tracked(size_t size,
                                               const char *file, int line)
{
    void *ptr = malloc(size);
    ALLOC_LOCK();
    _internal_alloc_record_add(ptr, size, file, line);
    ALLOC_UNLOCK();
    return ptr;
}

static void *_lfortran_internal_calloc_tracked(size_t count, size_t size,
                                               const char *file, int line)
{
    void *ptr = calloc(count, size);
    ALLOC_LOCK();
    _internal_alloc_record_add(ptr, count * size, file, line);
    ALLOC_UNLOCK();
    return ptr;
}

static void *_lfortran_internal_realloc_tracked(void *old_ptr, size_t size,
                                                const char *file, int line)
{
    ALLOC_LOCK();
    if (old_ptr) _internal_alloc_record_remove(old_ptr, file, line);
    void *ptr = realloc(old_ptr, size);
    _internal_alloc_record_add(ptr, size, file, line);
    ALLOC_UNLOCK();
    return ptr;
}

static void _lfortran_internal_free_tracked(void *ptr,
                                            const char *file, int line)
{
    if (ptr == NULL) return;
    ALLOC_LOCK();
    _internal_alloc_record_remove(ptr, file, line);
    ALLOC_UNLOCK();
    free(ptr);
}

// Returns the serial number that the next internal allocation gets.
static uint64_t internal_alloc_next_serial(void)
{
    ALLOC_LOCK();
    uint64_t serial = _internal_alloc_serial;
    ALLOC_UNLOCK();
    return serial;
}

static uint64_t dtio_in_flight_alloc_serial(void);

#define internal_malloc(size)           _lfortran_internal_malloc_tracked(size, __FILE__, __LINE__)
#define internal_calloc(count, size)    _lfortran_internal_calloc_tracked(count, size, __FILE__, __LINE__)
#define internal_realloc(ptr, size)     _lfortran_internal_realloc_tracked(ptr, size, __FILE__, __LINE__)
#define internal_free(ptr)              _lfortran_internal_free_tracked(ptr, __FILE__, __LINE__)

#else /* !LFORTRAN_INTERNAL_ALLOC_CHECK */

#define internal_malloc(size)           malloc(size)
#define internal_calloc(count, size)    calloc(count, size)
#define internal_realloc(ptr, size)     realloc(ptr, size)
#define internal_free(ptr)              free(ptr)

#endif /* LFORTRAN_INTERNAL_ALLOC_CHECK */

static const char *scratch_prefix = "_lfortran_generated_file";

static bool is_scratch_filename(const char *filename) {
    return filename != NULL &&
        strncmp(filename, scratch_prefix, strlen(scratch_prefix)) == 0;
}

static void _lfortran_close_all_units(void);
static void lfortran_arena_cleanup_current_thread(void);
static void lfortran_transfer_cleanup_cloned_descriptors(void);

LFORTRAN_API void _lfortran_internal_alloc_finalize(void)
{
    _lfortran_close_all_units();
    lfortran_arena_cleanup_current_thread();
    lfortran_transfer_cleanup_cloned_descriptors();
#ifdef LFORTRAN_INTERNAL_ALLOC_CHECK
    // A defined output procedure can end the program (STOP, ERROR STOP,
    // EXIT) while its parent output statement is still executing. The
    // allocations made since that statement began are its live state, not
    // leaks; everything allocated before it is still checked.
    uint64_t in_flight_serial = dtio_in_flight_alloc_serial();
    size_t n_leaks = 0;
    for (size_t i = 0; i < _internal_alloc_count; i++) {
        if (_internal_alloc_table[i].serial < in_flight_serial
                && _internal_alloc_table[i].serial >= _internal_alloc_abandoned_serial) {
            n_leaks++;
        }
    }
    int has_leaks = (n_leaks > 0);
    if (has_leaks) {
        fprintf(stderr,
                "INTERNAL ALLOC CHECK: %zu allocation(s) still live:\n",
                n_leaks);
        for (size_t i = 0; i < _internal_alloc_count; i++) {
            _internal_alloc_record *r = &_internal_alloc_table[i];
            if (r->serial >= in_flight_serial
                    || r->serial < _internal_alloc_abandoned_serial) continue;
            fprintf(stderr,
                    "  LEAK: %zu bytes at %s:%d (ptr=%p)\n",
                    r->size, r->file, r->line, r->ptr);
        }
    }
    free(_internal_alloc_table);
    _internal_alloc_table    = NULL;
    _internal_alloc_count    = 0;
    _internal_alloc_capacity = 0;
    if (has_leaks) exit(1);
#endif
}

// Uninstrumented allocator helpers for the per-thread automatic-array arena.
// OpenMP worker threads keep one warm TLS chunk alive in the thread pool
// past _lfortran_internal_alloc_finalize() and release it via the pthread
// destructor at thread exit, so tracking arena chunks would report false
// leaks under LFORTRAN_INTERNAL_ALLOC_CHECK.
static inline void *lfortran_arena_raw_malloc(size_t n) {
    return malloc(n);
}

static inline void lfortran_arena_raw_free(void *p) {
    free(p);
}

// All code below must use internal_malloc/internal_realloc/internal_free
// instead of malloc/realloc/free to ensure proper memory tracking.
#if defined(__GNUC__)
#pragma GCC poison malloc free realloc calloc
#endif

static int64_t lfortran_getline(char **lineptr, size_t *n, FILE *stream) {
    if (!lineptr || !n || !stream) {
        errno = EINVAL;
        return -1;
    }
    if (*lineptr == NULL || *n == 0) {
        *n = 128;
        *lineptr = (char *)internal_malloc(*n);
        if (!*lineptr) {
            errno = ENOMEM;
            return -1;
        }
    }
    size_t pos = 0;
    int c = 0;
    while ((c = input_getc(stream)) != EOF) {
        if (pos + 1 >= *n) {
            size_t new_n = (*n) * 2;
            char *new_ptr = (char *)internal_realloc(*lineptr, new_n);
            if (!new_ptr) {
                errno = ENOMEM;
                return -1;
            }
            *lineptr = new_ptr;
            *n = new_n;
        }
        (*lineptr)[pos++] = (char)c;
        if (c == '\n') {
            break;
        }
    }
    if (pos == 0 && c == EOF) {
        return -1;
    }
    (*lineptr)[pos] = '\0';
    return (int64_t)pos;
}

// This function performs case insensitive string comparison
static bool streql(const char *s1, const char* s2) {
#if defined(_MSC_VER)
    return _stricmp(s1, s2) == 0;
#else
    return strcasecmp(s1, s2) == 0;
#endif
}

LFORTRAN_API void _lfortran_random_number(int n, double *v)
{
    int i;
    for (i=0; i < n; i++) {
        v[i] = rand() / ((double) RAND_MAX + 1.0);
    }
}

LFORTRAN_API int _lfortran_init_random_seed(unsigned seed)
{
    srand(seed);
    return seed;
}

LFORTRAN_API void _lfortran_init_random_clock()
{
    // The old implementation used the clock to initialize the random seed.
    // Fortran requires random numbers to be deterministic, so we always
    // initialize with the same seed. The old code should be refactored to
    // some other function, possibly controllable with a compiler option or
    // some other mechanism.
/*
    unsigned int count;
#if defined(_WIN32)
    count = (unsigned int)clock();
#else
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) == 0) {
        count = (unsigned int)(ts.tv_nsec);
    } else {
        count = (unsigned int)clock();
    }
#endif
    srand(count);
*/
    srand(0);
}

LFORTRAN_API double _lfortran_random()
{
    return rand() / ((double) RAND_MAX + 1.0);
}

LFORTRAN_API int _lfortran_randrange(int lower, int upper)
{
    int rr = lower + (rand() % (upper - lower));
    return rr;
}

LFORTRAN_API int _lfortran_random_int(int lower, int upper)
{
    int randint = lower + (rand() % (upper - lower + 1));
    return randint;
}

// Appends the UTF-8 encoding of one code point to `out`, returning how many
// bytes it wrote. `out` must have room for 4 bytes.
static int utf8_encode_code_point(char* out, uint32_t cp)
{
    if (cp <= 0x7f) {
        out[0] = (char)cp;
        return 1;
    } else if (cp <= 0x7ff) {
        out[0] = (char)(0xc0 | (cp >> 6));
        out[1] = (char)(0x80 | (cp & 0x3f));
        return 2;
    } else if (cp <= 0xffff) {
        out[0] = (char)(0xe0 | (cp >> 12));
        out[1] = (char)(0x80 | ((cp >> 6) & 0x3f));
        out[2] = (char)(0x80 | (cp & 0x3f));
        return 3;
    }
    out[0] = (char)(0xf0 | (cp >> 18));
    out[1] = (char)(0x80 | ((cp >> 12) & 0x3f));
    out[2] = (char)(0x80 | ((cp >> 6) & 0x3f));
    out[3] = (char)(0x80 | (cp & 0x3f));
    return 4;
}

// Number of bytes the UTF-8 sequence starting with `c` occupies, or 0 if `c`
// is not a lead byte.
static int utf8_sequence_length(unsigned char c)
{
    if (c < 0x80) return 1;
    if ((c & 0xe0) == 0xc0) return 2;
    if ((c & 0xf0) == 0xe0) return 3;
    if ((c & 0xf8) == 0xf0) return 4;
    return 0;
}

/*
 * A character value of kind > 1 is held in memory as `count` little-endian
 * code units of `kind` bytes each (kind 4 is UCS-4). Files and the terminal
 * are byte streams, so such a value is written out as UTF-8. This matches LLVM
 * Flang, which transcodes kind 4 output regardless of the unit's ENCODING=.
 *
 * Returns a newly allocated buffer and stores its length in `*out_len`. The
 * caller frees it with internal_free.
 */
char* _lfortran_unicode_to_utf8(const char* data, int64_t count, int32_t kind,
        int64_t* out_len)
{
    char* out = (char*)internal_malloc((size_t)(count * 4 + 1));
    int64_t pos = 0;
    for (int64_t i = 0; i < count; i++) {
        uint32_t cp = 0;
        for (int32_t b = 0; b < kind; b++) {
            cp |= ((uint32_t)(unsigned char)data[i * kind + b]) << (8 * b);
        }
        pos += utf8_encode_code_point(out + pos, cp);
    }
    out[pos] = '\0';
    *out_len = pos;
    return out;
}

/*
 * The inverse: decodes at most `count` characters of UTF-8 from `data` into
 * `kind`-wide little-endian code units written to `dest`, blank padding any
 * remaining characters. Returns the number of characters decoded.
 */
int64_t _lfortran_utf8_to_unicode(const char* data, int64_t data_len,
        char* dest, int64_t count, int32_t kind)
{
    int64_t i = 0, written = 0;
    while (i < data_len && written < count) {
        int length = utf8_sequence_length((unsigned char)data[i]);
        uint32_t cp;
        if (length == 0 || i + length > data_len) {
            // Not well-formed; pass the byte through so we always make progress
            cp = (unsigned char)data[i];
            length = 1;
        } else if (length == 1) {
            cp = (unsigned char)data[i];
        } else {
            static const uint32_t lead_mask[5] = {0, 0, 0x1f, 0x0f, 0x07};
            cp = (unsigned char)data[i] & lead_mask[length];
            for (int k = 1; k < length; k++) {
                cp = (cp << 6) | ((unsigned char)data[i + k] & 0x3f);
            }
        }
        for (int32_t b = 0; b < kind; b++) {
            dest[written * kind + b] = (char)((cp >> (8 * b)) & 0xff);
        }
        written++;
        i += length;
    }
    for (int64_t j = written; j < count; j++) {
        dest[j * kind] = ' ';
        for (int32_t b = 1; b < kind; b++) dest[j * kind + b] = 0;
    }
    return written;
}

static FILE* get_file_pointer_from_unit(int32_t unit_num, bool *unit_file_bin, int *access_id, bool *read_access, bool *write_access, int *delim, bool *blank_zero, int32_t *recl, int *sign_mode, int *decimal_mode, int *encoding_mode, int *round_mode, int *pad_mode);
static bool dtio_capture_formatted(int32_t unit_num, int32_t* iostat,
    const char* str, int64_t str_len);
static int32_t dtio_take_error(int32_t* iostat);
static void dtio_report_formatted(int64_t len, int64_t cursor);
static void clear_formatted_output_report(void);
// Positions in a formatted output at which the format ended a record. If they
// are not known, every newline character counts as the end of a record.
typedef struct {
    bool known;
    int64_t* pos;
    int64_t n;
    int64_t capacity;
} RecordEnds;
static int64_t take_formatted_output_report(const char* ptr, int64_t len,
    bool* keeps_record_open, RecordEnds* record_ends);
static void flush_pending_spaces_before_write(int32_t unit_num, FILE* filep,
    bool has_data, bool starts_with_newline);
static void update_pending_spaces_after_write(int32_t unit_num, FILE* filep,
    bool record_terminated, int64_t trailing_spaces);

LFORTRAN_API void _lfortran_printf(const char* format, const fchar* str, uint32_t str_len, int32_t str_kind, const fchar* end, uint32_t end_len)
{
    if (str == NULL) {
        str = (fchar*)" "; // dummy output
        str_len = 1; // length of dummy output
        str_kind = 1;
    }
    FILE *unit_6_file = get_file_pointer_from_unit(6, NULL, NULL, NULL, NULL,
        NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (unit_6_file != NULL && unit_6_file != stdout) {
        // An OPEN statement has connected unit 6, which PRINT writes to, to a file
        if (str_kind > 1) {
            _lfortran_file_write(6, NULL, "%S%s", 4, str, (int64_t)str_len,
                str_kind, end, (int64_t)end_len);
        } else {
            _lfortran_file_write(6, NULL, "%F%s", 4, str, (int64_t)str_len,
                end, (int64_t)end_len);
        }
        return;
    }
    dtio_take_error(NULL);
    const char* orig_str = (const char*)str;
    int64_t orig_len = (int64_t)str_len;
    // `str_len` counts characters. A kind > 1 value is code units in memory and
    // is written out as UTF-8.
    char* encoded = NULL;
    if (str_kind > 1) {
        int64_t encoded_len;
        encoded = _lfortran_unicode_to_utf8((const char*)str, str_len, str_kind, &encoded_len);
        str = (const fchar*)encoded;
        str_len = (uint32_t)encoded_len;
    }
    // Detect "\b" to raise error (only if still null-terminated)
    if (str_len > 0 && ((char*)str)[0] == '\b') {
        clear_formatted_output_report();
        str++;
        str_len--;
        fwrite((char*)str, 1, str_len, stderr);
        fputc('\n', stderr);
        error_exit();
    }
    // Taken before `dtio_capture_formatted`, which drops the report.
    bool keeps_record_open;
    int64_t trailing_spaces = take_formatted_output_report(orig_str, orig_len,
        &keeps_record_open, NULL);
    if (keeps_record_open) end_len = 0;
    // PRINT in a defined output procedure of a statement writing to unit 6.
    if (dtio_capture_formatted(6, NULL, (const char*)str, str_len)) {
        internal_free(encoded);
        return;
    }
    dtio_report_formatted(-1, 0);

    bool has_data = (str_len > 0);
    bool starts_with_nl = (str_len > 0 && ((const char*)str)[0] == '\n');
    bool record_terminated = (end_len > 0);
    flush_pending_spaces_before_write(6, stdout, has_data, starts_with_nl);

    // Printing without depending on null termination:
    fwrite((char*)str, sizeof(char), str_len, stdout);
    fwrite((char*)end, sizeof(char), end_len, stdout);
    update_pending_spaces_after_write(6, stdout, record_terminated, trailing_spaces);
    fflush(stdout);
    internal_free(encoded);
}

static char* substring(const char* str, int start, int end) {
    int len = end - start;
    char* substr = (char*)internal_malloc((len + 1) * sizeof(char));
    strncpy(substr, str + start, len);
    substr[len] = '\0';
    return substr;
}

// Memory for `size` characters: `stack_buf` if they fit, otherwise the heap.
// Release it with free_text_buffer().
static char* get_text_buffer(char* stack_buf, size_t stack_size, size_t size) {
    return size <= stack_size ? stack_buf : (char*)internal_malloc(size);
}

static void free_text_buffer(char* buf, const char* stack_buf) {
    if (buf != stack_buf) internal_free(buf);
}

static char* append_to_string(char* str, const char* append) {
    size_t len1 = strlen(str);
    size_t len2 = strlen(append);
    str = (char*)internal_realloc(str, (len1 + len2 + 1) * sizeof(char));
    strcat(str, append);
    return str;
}

static void append_n_chars(char **result, char c, int n) {
    char *s;
    if (n <= 0) {
        return;
    }
    s = (char*)internal_malloc((size_t)n + 1);
    memset(s, c, (size_t)n);
    s[n] = '\0';
    *result = append_to_string(*result, s);
    internal_free(s);
}

static void handle_integer(char* format, int64_t val, char** result, bool is_signed_plus) {
    int width = 0, min_width = 0;
    char* dot_pos = strchr(format, '.');
    int len;
    int sign_width = (val < 0) ? 1 : 0;
    bool sign_plus_exist = (is_signed_plus && val >= 0);
    if (val == 0) {
        len = 1;
    } else if (val == INT64_MIN) {
        len = 19;
    } else {
        len = (int)log10((double)llabs(val)) + 1;
    }
    if (dot_pos != NULL) {
        dot_pos++;
        width = atoi(format + 1);
        min_width = atoi(dot_pos);
    } else {
        width = atoi(format + 1);
        if (width == 0) {
            width = len + sign_width + sign_plus_exist;
        }
    }
    // Fortran standard 13.7.2.1: Iw.0 with value 0 produces w blanks
    if (dot_pos != NULL && min_width == 0 && val == 0) {
        for (int i = 0; i < width; i++) {
            *result = append_to_string(*result, " ");
        }
        return;
    }
    // Account for min_width (m) in overflow check: the effective digit
    // count is max(m, digit_count), and sign must also fit within w.
    int effective_len = (dot_pos != NULL && min_width > len) ? min_width : len;
    if (width >= effective_len + sign_width + sign_plus_exist || width == 0) {
        if (min_width > len) {
            for (int i = 0; i < (width - min_width - sign_width - sign_plus_exist); i++) {
                *result = append_to_string(*result, " ");
            }
            
            if (val < 0) {
                *result = append_to_string(*result, "-");
            } else if(sign_plus_exist){
                *result = append_to_string(*result, "+");
            }

            for (int i = 0; i < (min_width - len); i++) {
                *result = append_to_string(*result, "0");
            }
        } else {
            for (int i = 0; i < (width - len - sign_width - sign_plus_exist); i++) {
                *result = append_to_string(*result, " ");
            }
            if (val < 0) {
                *result = append_to_string(*result, "-");
            } else if (sign_plus_exist){
                *result = append_to_string(*result, "+");
            }
        }
        char str[20];
        if (val == INT64_MIN) {
            sprintf(str, "9223372036854775808");
        } else {
            sprintf(str, "%lld", llabs(val));
        }
        *result = append_to_string(*result, str);
    } else {
        for (int i = 0; i < width; i++) {
            *result = append_to_string(*result, "*");
        }
    }
}

void handle_integer128(const char* format, lf_int128 val, char** result, bool is_signed_plus) {
    int width = 0, min_width = 0;
    const char* dot_pos = (tolower((unsigned char)format[0]) == 'i') ? strchr(format, '.') : NULL;
    char dec_buf[64];
    lf_i128_to_decimal(dec_buf, sizeof(dec_buf), val);
    bool is_neg = (dec_buf[0] == '-');
    const char* digits = is_neg ? (dec_buf + 1) : dec_buf;
    int len = (int)strlen(digits);
    bool is_zero = lf_i128_is_zero(val);
    int sign_width = is_neg ? 1 : 0;
    bool sign_plus_exist = (is_signed_plus && !is_neg);
    if (dot_pos != NULL) {
        width = atoi(format + 1);
        min_width = atoi(dot_pos + 1);
    } else {
        width = atoi(format + 1);
        if (width == 0) {
            width = len + sign_width + (sign_plus_exist ? 1 : 0);
        }
    }
    if (dot_pos != NULL && min_width == 0 && is_zero) {
        for (int i = 0; i < width; i++) {
            *result = append_to_string(*result, " ");
        }
        return;
    }
    int effective_len = (dot_pos != NULL && min_width > len) ? min_width : len;
    int total_needed = effective_len + sign_width + (sign_plus_exist ? 1 : 0);
    if (width >= total_needed || width == 0) {
        for (int i = 0; i < (width - total_needed); i++) {
            *result = append_to_string(*result, " ");
        }
        if (is_neg) {
            *result = append_to_string(*result, "-");
        } else if (sign_plus_exist) {
            *result = append_to_string(*result, "+");
        }
        if (min_width > len) {
            for (int i = 0; i < (min_width - len); i++) {
                *result = append_to_string(*result, "0");
            }
        }
        *result = append_to_string(*result, digits);
    } else {
        for (int i = 0; i < width; i++) {
            *result = append_to_string(*result, "*");
        }
    }
}


static void handle_logical(char* format, bool val, char** result) {
    int width = atoi(format + 1);
    for (int i = 0; i < width - 1; i++) {
        *result = append_to_string(*result, " ");
    }
    if (val) {
        *result = append_to_string(*result, "T");
    } else {
        *result = append_to_string(*result, "F");
    }
}

static void format_float_fortran(char* result, float val);
static void format_double_fortran(char* result, double val);

// The real edit descriptors take a `fmt_real`, so that a real(10) value
// keeps all of its digits. Their arithmetic and their printf conversions are
// carried out in the precision of the value being formatted: long double for
// a real(10) value (`extended`) and double otherwise. The output of real(4)
// and real(8) values is then the same as with double arithmetic, and it does
// not depend on long double support in printf, which wasi-libc, for example,
// leaves out by default.
//
// `fmt_real` is long double only where that is the x87 extended format, which
// the hardware handles. Elsewhere long double is either double or a binary128
// type whose arithmetic is done in software, on wasm32 and on aarch64 Linux
// by the soft-float routines of lfortran_float128.c. These do not round as
// IEEE does, so that even `floorl` of a real(4) value gives a wrong result
// there. `fmt_real` is then double, and so is a real(10) value.
#if LDBL_MANT_DIG == 64
typedef long double fmt_real;
static const bool fmt_have_extended = true;
static inline fmt_real fmt_floor(fmt_real x) { return floorl(x); }
static inline fmt_real fmt_fabs(fmt_real x) { return fabsl(x); }
static inline fmt_real fmt_frexp(fmt_real x, int* e) { return frexpl(x, e); }
static inline fmt_real fmt_ext_pow10(int n) { return powl(10, n); }
static inline fmt_real fmt_ext_log10(fmt_real x) { return log10l(x); }
static inline int fmt_ext_snprintf_f(char* buf, size_t size, bool alt,
                                     int prec, fmt_real val) {
    return alt ? lf_c_snprintf(buf, size, "%#.*Lf", prec, val)
               : lf_c_snprintf(buf, size, "%.*Lf", prec, val);
}
static inline int fmt_ext_snprintf_e(char* buf, size_t size, int prec,
                                     fmt_real val) {
    return lf_c_snprintf(buf, size, "%.*Le", prec, val);
}
#else
typedef double fmt_real;
static const bool fmt_have_extended = false;
static inline fmt_real fmt_floor(fmt_real x) { return floor(x); }
static inline fmt_real fmt_fabs(fmt_real x) { return fabs(x); }
static inline fmt_real fmt_frexp(fmt_real x, int* e) { return frexp(x, e); }
static inline fmt_real fmt_ext_pow10(int n) { return pow(10, n); }
static inline fmt_real fmt_ext_log10(fmt_real x) { return log10(x); }
static inline int fmt_ext_snprintf_f(char* buf, size_t size, bool alt,
                                     int prec, fmt_real val) {
    return alt ? lf_c_snprintf(buf, size, "%#.*f", prec, val)
               : lf_c_snprintf(buf, size, "%.*f", prec, val);
}
static inline int fmt_ext_snprintf_e(char* buf, size_t size, int prec,
                                     fmt_real val) {
    return lf_c_snprintf(buf, size, "%.*e", prec, val);
}
#endif

static inline fmt_real fmt_pow10(int n, bool extended) {
    return extended ? fmt_ext_pow10(n) : pow(10, n);
}

// 10^k is exact in long double for 0 <= k <= 27 (5^27 < 2^64), but 10^-k is
// not. For a real(10) value, scaling by 10^-k with such a k therefore divides
// by 10^k.
static inline fmt_real fmt_mul_pow10(fmt_real val, int n, bool extended) {
    if (!extended) return (double)val * pow(10, n);
    if (n < 0 && n >= -27) return val / fmt_ext_pow10(-n);
    return val * fmt_ext_pow10(n);
}

static inline int fmt_floor_log10(fmt_real x, bool extended) {
    return extended ? (int)fmt_floor(fmt_ext_log10(x)) : (int)floor(log10((double)x));
}

// snprintf(buf, size, "%.*f", prec, val), or "%#.*f" if `alt`
static int fmt_snprintf_f(char* buf, size_t size, bool alt, int prec,
                          fmt_real val, bool extended) {
    if (extended) {
        return fmt_ext_snprintf_f(buf, size, alt, prec, val);
    }
    return alt ? lf_c_snprintf(buf, size, "%#.*f", prec, (double)val)
               : lf_c_snprintf(buf, size, "%.*f", prec, (double)val);
}

// snprintf(buf, size, "%.*e", prec, val)
static int fmt_snprintf_e(char* buf, size_t size, int prec, fmt_real val,
                          bool extended) {
    return extended ? fmt_ext_snprintf_e(buf, size, prec, val)
                    : lf_c_snprintf(buf, size, "%.*e", prec, (double)val);
}

static bool should_round_up_digits(const char *digits, int round_pos,
                                   char rounding_mode, bool is_negative);

// The exact decimal expansion of the finite `x`: its significant digits,
// without trailing zeros, in a string that the caller frees, and the exponent
// `*sci_exp` with |x| = d.ddd... * 10^sci_exp. Zero gives "0" and 0.
// A binary floating-point value m * 2^-k, m an integer, has at most k digits
// after the decimal point, and printf, which converts exactly, prints all of
// them when asked for as many. The edit descriptors round these digits as
// the rounding mode requires, never an inexact scaled value or digits that
// printf already rounded.
static char* fmt_exact_digits(fmt_real x, bool extended, int* sci_exp) {
    fmt_real a = fmt_fabs(x);
    *sci_exp = 0;
    if (a == 0) {
        char* zero = (char*)internal_malloc(2);
        zero[0] = '0';
        zero[1] = '\0';
        return zero;
    }
    int e;
    // a = m * 2^e with 0.5 <= m < 1, and m * 2^bits is an integer
    fmt_real m = fmt_frexp(a, &e);
    int bits = 0;
    while (m != fmt_floor(m)) {
        m *= 2;
        bits++;
    }
    int fraction_digits = bits > e ? bits - e : 0;
    // a < 2^e has at most e * log10(2) + 1 integer digits
    int integer_digits = e > 0 ? (int)(e * 0.30103) + 1 : 0;
    int prec = fraction_digits + integer_digits + 1;
    size_t size = (size_t)prec + 32;
    char* buf = (char*)internal_malloc(size);
    fmt_snprintf_e(buf, size, prec, a, extended);
    char* e_pos = strchr(buf, 'e');
    *sci_exp = atoi(e_pos + 1);
    int n = 0;
    for (const char* p = buf; p < e_pos; p++) {
        if (isdigit((unsigned char)*p)) buf[n++] = *p;
    }
    while (n > 1 && buf[n - 1] == '0') n--;
    buf[n] = '\0';
    return buf;
}

// The finite `x` rounded to `sig` >= 1 significant digits under
// `rounding_mode`: exactly `sig` digits, in a string that the caller frees,
// and the exponent of the rounded value in `*sci_exp`. A carry moves into
// the exponent: 9.96 rounded to two digits is "10" with the exponent 1.
// Zero gives `sig` zeros and the exponent 0.
static char* fmt_significant_digits(fmt_real x, bool extended, int sig,
                                    char rounding_mode, int* sci_exp) {
    if (!extended && rounding_mode == 'n' && sig >= 1) {
        double a = fabs((double)x);
        if (a == 0.0) {
            char* digits = (char*)internal_malloc((size_t)sig + 1);
            memset(digits, '0', (size_t)sig);
            digits[sig] = '\0';
            *sci_exp = 0;
            return digits;
        }
        char stack_buf[128];
        char* buf = stack_buf;
        int needed = lf_c_snprintf(stack_buf, sizeof(stack_buf), "%.*e", sig - 1, a);
        if (needed < 0) needed = 0;
        if ((size_t)needed >= sizeof(stack_buf)) {
            buf = (char*)internal_malloc((size_t)needed + 1);
            lf_c_snprintf(buf, (size_t)needed + 1, "%.*e", sig - 1, a);
        }
        char* e_pos = strchr(buf, 'e');
        if (e_pos != NULL) {
            *sci_exp = atoi(e_pos + 1);
            char* digits = (char*)internal_malloc((size_t)sig + 1);
            int n = 0;
            for (const char* p = buf; p < e_pos && n < sig; p++) {
                if (*p >= '0' && *p <= '9') digits[n++] = *p;
            }
            while (n < sig) digits[n++] = '0';
            digits[sig] = '\0';
            if (buf != stack_buf) internal_free(buf);
            return digits;
        }
        if (buf != stack_buf) internal_free(buf);
    }
    int exponent;
    char* exact = fmt_exact_digits(x, extended, &exponent);
    int n = (int)strlen(exact);
    bool round_up = should_round_up_digits(exact, sig, rounding_mode, signbit(x));
    char* digits = (char*)internal_malloc((size_t)sig + 1);
    for (int i = 0; i < sig; i++) digits[i] = i < n ? exact[i] : '0';
    digits[sig] = '\0';
    internal_free(exact);
    if (round_up) {
        int i = sig - 1;
        while (i >= 0 && digits[i] == '9') digits[i--] = '0';
        if (i >= 0) {
            digits[i]++;
        } else {
            digits[0] = '1';
            exponent++;
        }
    }
    *sci_exp = exponent;
    return digits;
}

// |x| * 10^scale rounded to `decimals` digits after the decimal point under
// `rounding_mode` (applied to the signed `x`), as "i.f" with at least one
// integer digit and exactly `decimals` fraction digits, in a string that the
// caller frees.
static char* fmt_fixed_digits(fmt_real x, bool extended, int scale,
                              int decimals, char rounding_mode) {
    if (!extended && scale == 0 && rounding_mode == 'n' && decimals >= 0) {
        double a = fabs((double)x);
        char stack_buf[128];
        int needed = lf_c_snprintf(stack_buf, sizeof(stack_buf), "%#.*f", decimals, a);
        if (needed >= 0) {
            char* out = (char*)internal_malloc((size_t)needed + 1);
            if ((size_t)needed < sizeof(stack_buf)) {
                memcpy(out, stack_buf, (size_t)needed + 1);
            } else {
                lf_c_snprintf(out, (size_t)needed + 1, "%#.*f", decimals, a);
            }
            return out;
        }
    }
    int exponent;
    char* exact = fmt_exact_digits(x, extended, &exponent);
    int n = (int)strlen(exact);
    bool zero = exact[0] == '0';
    bool round_up = false;
    if (!zero) {
        exponent += scale;
        // Digit i has the place value 10^(exponent - i), and the last digit
        // shown that of 10^-decimals, so digit `keep` is the rounding digit.
        int keep = exponent + 1 + decimals;
        if (keep >= 0) {
            round_up = should_round_up_digits(exact, keep, rounding_mode, signbit(x));
        } else {
            // |x| is below a tenth of the last place shown
            round_up = (rounding_mode == 'u' && !signbit(x)) ||
                (rounding_mode == 'd' && signbit(x));
        }
    }
    int int_digits = (!zero && exponent >= 0) ? exponent + 1 : 1;
    // buf[0] takes a carry out of the integer digits buf[1..int_digits], and
    // buf[1 + (int_digits - 1) - p] is the digit of the place value 10^p.
    int len = 1 + int_digits + decimals;
    char* buf = (char*)internal_malloc((size_t)len + 1);
    memset(buf, '0', (size_t)len);
    for (int i = 0; i < n && !zero; i++) {
        int pos = int_digits - (exponent - i);
        if (pos >= len) break;
        buf[pos] = exact[i];
    }
    internal_free(exact);
    if (round_up) {
        int i = len - 1;
        while (buf[i] == '9') buf[i--] = '0';
        buf[i]++;
    }
    char* out = (char*)internal_malloc((size_t)len + 2);
    int k = 0;
    for (int i = buf[0] == '0' ? 1 : 0; i <= int_digits; i++) out[k++] = buf[i];
    out[k++] = '.';
    for (int i = int_digits + 1; i < len; i++) out[k++] = buf[i];
    out[k] = '\0';
    internal_free(buf);
    return out;
}

// The mantissa of the E editing of G editing for the nonzero `x`, with the
// scale factor `scale` and `decimals` digits after the decimal point, and
// its exponent in `*exp`. The digits are those of `x` rounded to the
// significant digits shown, so a rounding carry moves into the exponent
// (0.99999 is 0.1000E+01, not 1.0000E+00). Returns false, leaving `buf` and
// `*exp` unchanged, when no significant digit is shown.
static bool fmt_g_e_mantissa(char* buf, size_t size, fmt_real x, int scale,
                             int decimals, bool extended, int* exp,
                             char rounding_mode) {
    int sig = scale > 0 ? scale + decimals : decimals + scale;
    int needed = scale > 0 ? sig + 3 : decimals + 4;
    if (sig < 1 || (size_t)needed > size) {
        return false;
    }
    int exponent;
    char* digits = fmt_significant_digits(x, extended, sig, rounding_mode, &exponent);
    exponent = exponent + 1 - scale;
    int pos = 0;
    if (x < 0) buf[pos++] = '-';
    if (scale > 0) {
        for (int i = 0; i < scale; i++) buf[pos++] = digits[i];
        buf[pos++] = '.';
        for (int i = scale; i < sig; i++) buf[pos++] = digits[i];
    } else {
        buf[pos++] = '0';
        buf[pos++] = '.';
        for (int i = 0; i < -scale; i++) buf[pos++] = '0';
        for (int i = 0; i < sig; i++) buf[pos++] = digits[i];
    }
    buf[pos] = '\0';
    internal_free(digits);
    *exp = exponent;
    return true;
}

// The exponent s with 10^(s-1) <= r < 10^s, where r is the nonzero `x`
// rounded to `digits` significant digits under `rounding_mode`. Rounding can
// carry into the next power of ten: 0.9999999 rounded to 5 digits is 1.0000,
// so s is 1, not 0.
static int fmt_rounded_decimal_exponent(fmt_real x, int digits, bool extended,
                                        char rounding_mode) {
    int exponent;
    internal_free(fmt_significant_digits(x, extended, digits, rounding_mode, &exponent));
    return exponent + 1;
}

typedef enum {
    LEADING_ZERO_PROCESSOR_DEFINED,
    LEADING_ZERO_PRINT,
    LEADING_ZERO_SUPPRESS
} LeadingZeroMode;

static void suppress_leading_zero(char* number) {
    if (*number == '-' || *number == '+') number++;
    // At least one fractional digit must remain (F0.0 still needs "0.").
    if (number[0] == '0' && number[1] == '.' &&
            isdigit((unsigned char)number[2])) {
        memmove(number, number + 1, strlen(number));
    }
}

static void handle_float(FloatFormatType format_type, char* format, fmt_real val, bool extended, int scale, char** result, bool use_sign_plus, char rounding_mode, LeadingZeroMode leading_zero) {
    if (format_type == FLOAT_FORMAT_F64) {
        char* float_str = (char*)internal_malloc(64 * sizeof(char));
        format_double_fortran(float_str, (double)val * pow(10, scale));
        *result = append_to_string(*result,float_str);
        internal_free(float_str);
        return;
    } else if (format_type == FLOAT_FORMAT_F32) {
        char* float_str = (char*)internal_malloc(64 * sizeof(char));
        format_float_fortran(float_str, (float)((double)val * pow(10, scale)));
        *result = append_to_string(*result,float_str);
        internal_free(float_str);
        return;
    }
    // FLOAT_FORMAT_CUSTOM: parse the format string

    if (isnan(val) || isinf(val)) {
        int width = 0;
        char* dot_pos = strchr(format, '.');
        if (dot_pos != NULL) {
            width = atoi(format + 1);
        }
        const char* special_str;
        const char* short_str = NULL;
        if (isnan(val)) {
            special_str = "NaN";
        } else if (val < 0) {
            special_str = "-Infinity";
            short_str = "-Inf";
        } else if (use_sign_plus) {
            special_str = "+Infinity";
            short_str = "+Inf";
        } else {
            special_str = "Infinity";
            short_str = "Inf";
        }
        int special_len = (int)strlen(special_str);
        if (width > 0 && special_len > width && short_str != NULL) {
            special_str = short_str;
            special_len = (int)strlen(special_str);
        }
        if (width == 0 || special_len <= width) {
            if (width > special_len) {
                for (int i = 0; i < width - special_len; i++) {
                    *result = append_to_string(*result, " ");
                }
            }
            *result = append_to_string(*result, special_str);
        } else {
            for (int i = 0; i < width; i++) {
                *result = append_to_string(*result, "*");
            }
        }
        return;
    }

    int width = 0, decimal_digits = 0;
    // signbit() keeps the minus sign of a negative zero
    bool is_negative = signbit(val);

    int sign_width = is_negative ? 1 : 0; // Negative sign
    bool sign_plus_exist = (use_sign_plus && !is_negative); // Positive sign

    // parsing the format
    char* dot_pos = strchr(format, '.');
    if (dot_pos != NULL) {
        decimal_digits = atoi(dot_pos + 1);
        width = atoi(format + 1);
    }

    // |val| * 10^scale rounded to the digits shown, as "i.f"
    char* number = fmt_fixed_digits(val, extended, scale, decimal_digits, rounding_mode);
    char* point = strchr(number, '.');
    *point = '\0';
    char* int_str = number;
    char* dec_str = point + 1;
    int integer_length = (int)strlen(int_str);
    bool integer_part_zero = strcmp(int_str, "0") == 0;

    // Determine total length needed
    int total_length =  sign_width      + 
                        integer_length  +
                        1 /*dot `.`*/   +
                        decimal_digits  +
                        sign_plus_exist ;

    bool drop_leading_zero = false;
    if (integer_part_zero && decimal_digits > 0 &&
            (leading_zero == LEADING_ZERO_SUPPRESS ||
             (leading_zero == LEADING_ZERO_PROCESSOR_DEFINED &&
              (width == 0 || total_length > width)))) {
        drop_leading_zero = true;
        total_length -= 1;
    }
    
    if (width == 0) {
        width = total_length;
    }

    char* formatted_value = (char*)internal_malloc(
        (width > total_length ? width : total_length) + 2);
    formatted_value[0] = '\0';

    int spaces = width - total_length;
    for (int i = 0; i < spaces; i++) {
        strcat(formatted_value, " ");
    }
    if(sign_plus_exist){
        strcat(formatted_value, "+");
    }
    if (is_negative) {
        strcat(formatted_value, "-");
    }
    if (!drop_leading_zero) {
        strcat(formatted_value, int_str);
    }
    strcat(formatted_value, ".");
    if (decimal_digits != 0){
        strcat(formatted_value, dec_str);
    }

    // checking for overflow
    if (strlen(formatted_value) > width) {
        for (int i = 0; i < width; i++) {
            *result = append_to_string(*result, "*");
        }
    } else {
        *result = append_to_string(*result, formatted_value);
    }
    internal_free(formatted_value);
    internal_free(number);
}

static void parse_decimal_or_en_format(char* format, int* width_digits, int* decimal_digits, int* exp_digits) {
    *width_digits = -1;
    *decimal_digits = -1;
    *exp_digits = -1;

    char *width_digits_pos = format;
    while (!isdigit(*width_digits_pos)) {
        width_digits_pos++;
    }
    *width_digits = atoi(width_digits_pos);

    // dot_pos exists, we previously checked for it in `parse_fortran_format`
    char *dot_pos = strchr(format, '.');
    *decimal_digits = atoi(++dot_pos);

    char *exp_pos = strchr(dot_pos, 'e');
    if (exp_pos == NULL) {
        exp_pos = strchr(dot_pos, 'E');
    }
    if(exp_pos != NULL) {
        *exp_digits = atoi(++exp_pos);
    }
}

// The number of decimal digits in the exponent, without its sign
static int fmt_exponent_digits(int exponent) {
    return snprintf(NULL, 0, "%+d", exponent) - 1;
}

/*
`handle_en` - Formats a floating-point number using a Fortran-style "EN" format.

NOTE: The function allocates memory for the formatted result, which is returned via
the `result` parameter. It is the responsibility of the caller to free this memory
using `internal_free(*result)` after it is no longer needed.
*/
static void handle_en(char* format, fmt_real val, bool extended, int scale, char** result, char* c, bool is_signed_plus, char rounding_mode) {
    int width, decimal_digits, exp_digits;
    parse_decimal_or_en_format(format, &width, &decimal_digits, &exp_digits);

    // Default fallback if 0
    bool is_g0_like = (width == 0 && decimal_digits == 0 && exp_digits == 0);
    if (!is_g0_like && decimal_digits <= 0) decimal_digits = 9;
    
    // Store original exp_digits to know if Ee was explicitly specified
    int original_exp_digits = exp_digits;
    if (exp_digits == 0) exp_digits = 2;
    else if (exp_digits == -1) exp_digits = 2;

    bool sign_plus_exist = (is_signed_plus && !signbit(val)); // SP specifier

    fmt_real abs_val = fmt_fabs(val);
    // Without Ee the exponent has at most three digits; only a real(10)
    // value can need more, and then it does not fit the field.
    bool exponent_overflow = false;

    // Handle special values (Infinity, NaN) before any log10 calculations
    if (isnan(val) || isinf(val)) {
        const char* special_str;
        const char* short_str = NULL;
        if (isnan(val)) {
            special_str = "NaN";
        } else if (val < 0) {
            special_str = "-Infinity";
            short_str = "-Inf";
        } else if (sign_plus_exist) {
            special_str = "+Infinity";
            short_str = "+Inf";
        } else {
            special_str = "Infinity";
            short_str = "Inf";
        }
        int special_len = (int)strlen(special_str);
        if (width > 0 && special_len > width && short_str != NULL) {
            special_str = short_str;
            special_len = (int)strlen(special_str);
        }
        if (width == 0 || special_len <= width) {
            if (width > special_len) {
                append_n_chars(result, ' ', width - special_len);
            }
            *result = append_to_string(*result, special_str);
        } else {
            append_n_chars(result, '*', width);
        }
        return;
    }

    // The exponent is a multiple of three, and one to three digits come
    // before the decimal point. A rounding carry can reach the next power
    // of ten, whose digits are all zeros: 999.96 is 1.00E+03 in EN8.2,
    // and 999.5 under RC/RU is 1.E+3 in EN0.0E0.
    int exponent = 0;
    int before = 1;
    char* digits = NULL;
    if (abs_val != 0.0) {
        int sci_exp;
        internal_free(fmt_exact_digits(val, extended, &sci_exp));
        int remainder = sci_exp % 3;
        if (remainder < 0) remainder += 3;
        digits = fmt_significant_digits(val, extended, remainder + 1 + decimal_digits,
            rounding_mode, &sci_exp);
        remainder = sci_exp % 3;
        if (remainder < 0) remainder += 3;
        exponent = sci_exp - remainder;
        before = remainder + 1;
    }

    size_t text_size = (size_t)decimal_digits + exp_digits + 100;
    char val_stack[256], formatted_stack[256];
    char* val_str = get_text_buffer(val_stack, sizeof(val_stack), text_size);
    char* formatted_value = get_text_buffer(formatted_stack, sizeof(formatted_stack), text_size);
    int n = 0;
    int n_digits = digits != NULL ? (int)strlen(digits) : 0;
    if (signbit(val)) val_str[n++] = '-';
    for (int i = 0; i < before + decimal_digits; i++) {
        if (i == before) val_str[n++] = '.';
        val_str[n++] = i < n_digits ? digits[i] : '0';
    }
    if (decimal_digits == 0) val_str[n++] = '.';
    val_str[n] = '\0';
    internal_free(digits);

    if (is_g0_like) {
        snprintf(formatted_value, text_size,
                "%s%s%+d", val_str, c, exponent);  // no padding, plain exponent
    } else {
        // Adjust exp_digits dynamically if no explicit Ee was given
        if (original_exp_digits <= 0) {
            int abs_exp = (exponent < 0 ? -exponent : exponent);
            if (abs_exp >= 1000) {
                exponent_overflow = true;
            } else if (abs_exp >= 100) {
                exp_digits = 3;
            } else if (abs_exp >= 10) {
                exp_digits = 2;
            } else {
                exp_digits = 2;
            }
        }
        if (original_exp_digits > 0 &&
                fmt_exponent_digits(exponent) > original_exp_digits) {
            exponent_overflow = true;
        }
        // Without Ee the exponent letter is dropped before three digits
        bool drop_letter = width > 0 && original_exp_digits < 0 && exp_digits == 3;

        snprintf(formatted_value, text_size,
                "%s%s%+0*d", val_str, drop_letter ? "" : c, exp_digits + 1, exponent);
    }

    free_text_buffer(val_str, val_stack);

    // Width == 0, no padding
    if (width == 0) {
        if (sign_plus_exist) {
            char* temp = internal_malloc(strlen(formatted_value) + 2);
            temp[0] = '+';
            strcpy(temp + 1, formatted_value);
            *result = append_to_string(*result, temp);
            internal_free(temp);
        } else {
            *result = append_to_string(*result, formatted_value);
        }
        free_text_buffer(formatted_value, formatted_stack);
        return;
    }

    // Check for overflow
    int total_len = (int)strlen(formatted_value);
    if (sign_plus_exist) total_len += 1;
    
    if (total_len > width || exponent_overflow) {
        // Overflow: fill with '*'
        char* final_result = internal_malloc(width + 1);
        memset(final_result, '*', width);
        final_result[width] = '\0';
        *result = append_to_string(*result, final_result);
        internal_free(final_result);
        free_text_buffer(formatted_value, formatted_stack);
        return;
    }

    // Allocate and pad properly
    char* final_result = internal_malloc(width + 1);
    int padding = width - (int)strlen(formatted_value) - sign_plus_exist;
    if (padding > 0) {
        memset(final_result, ' ', padding);
        if (sign_plus_exist) final_result[padding] = '+';
        strcpy(final_result + padding + sign_plus_exist, formatted_value);
    } else {
        if (sign_plus_exist) final_result[0] = '+';
        strcpy(final_result + sign_plus_exist, formatted_value);
    }

    *result = append_to_string(*result, final_result);
    internal_free(final_result);
    free_text_buffer(formatted_value, formatted_stack);
}

// Whether the value whose exact digits are `digits` (any '.' is skipped)
// rounds away from zero when the digits from `round_pos` on are dropped:
// RU and RD by the sign, RZ never, RC ('c') to the nearest value with ties
// away from zero, and RN, RP and the default mode ('n') to the nearest value
// with ties to the even digit, as with gfortran.
static bool should_round_up_digits(const char *digits, int round_pos,
                                   char rounding_mode, bool is_negative) {
    int len = (int)strlen(digits);
    if (round_pos < 0 || round_pos >= len) {
        return false;
    }
    bool has_nonzero = false;
    for (int i = round_pos; i < len; i++) {
        if (digits[i] != '0' && digits[i] != '.') {
            has_nonzero = true;
            break;
        }
    }
    if (!has_nonzero) {
        return false;
    }
    if (rounding_mode == 'u') {
        return !is_negative;
    }
    if (rounding_mode == 'd') {
        return is_negative;
    }
    if (rounding_mode == 'z') {
        return false;
    }
    if (digits[round_pos] != '5') {
        return digits[round_pos] > '5';
    }
    for (int i = round_pos + 1; i < len; i++) {
        if (digits[i] != '0' && digits[i] != '.') {
            return true;
        }
    }
    if (rounding_mode == 'c') {
        return true;
    }
    int i = round_pos - 1;
    while (i >= 0 && digits[i] == '.') i--;
    return i >= 0 && (digits[i] - '0') % 2 == 1;
}

/* Fortran E/ES/EN/D/F/G editing of a binary128 value.
 * `fmt_real` is double wherever long double is not x87 (aarch64 included),
 * so these descriptors must not convert through double or long double.
 * Each descriptor asks for the digits it prints plus one guard digit.
 * Sticky is only a remainder after that guard. This places the decimal
 * point, rounds to the edit descriptor, and applies the field width.
 * 4933 integer digits is huge(real128). A narrow field stars first. */
enum { F128_MAX_DIGITS = 16384 };

typedef struct {
    int negative;
    int kind; /* 0 finite, 1 NaN, 2 Inf */
    int zero;
    int sci_exp;
    char *digits;
    /* digits[0..cap-1] hold the requested prefix. digits[cap] is NUL. */
    int cap;
    int nd;
    /* digits[nd..known-1] are exact zeros. A nonzero remainder, if any,
     * starts at index `known`. */
    int known;
    int sticky;
} f128_dec;

static void f128_release(f128_dec *o) {
    internal_free(o->digits);
    o->digits = NULL;
    o->cap = 0;
}

/* `nkeep` includes the guard digit. `o` must be zeroed or a prior load.
 * The caller frees with f128_release. */
static void f128_load(const lf_float128 *v, f128_dec *o, int nkeep) {
    char *digits;
    int extra = 0;
    int sticky = 0;
    int vsign = 0;
    int32_t dec_exp = 0;
    int kind;
    if (nkeep < 1) {
        nkeep = 1;
    }
    if (nkeep > F128_MAX_DIGITS) {
        nkeep = F128_MAX_DIGITS;
    }
    digits = (char*)internal_malloc((size_t)nkeep + 1);
    kind = lf_float128_digits(v->bytes, digits, nkeep, &extra, &sticky,
                              &dec_exp, &vsign);
    internal_free(o->digits);
    memset(o, 0, sizeof(*o));
    o->digits = digits;
    o->cap = nkeep;
    o->negative = _lfortran_f128_signbit(*v);
    if (vsign) {
        o->negative = 1;
    }
    if (kind == 1) {
        o->kind = 1;
        o->digits[0] = '\0';
        return;
    }
    if (kind == 2) {
        o->kind = 2;
        o->digits[0] = '\0';
        return;
    }
    if (kind == 3) {
        o->digits[0] = '0';
        o->digits[1] = '\0';
        o->nd = 1;
        o->known = 1;
        o->zero = 1;
        return;
    }
    o->sci_exp = (int)dec_exp;
    o->known = nkeep;
    o->nd = nkeep;
    /* Digit nkeep is past the guard; it is only a remainder. */
    o->sticky = (extra != 0) || sticky;
    while (o->nd > 1 && o->digits[o->nd - 1] == '0') {
        o->nd--;
    }
    o->digits[o->nd] = '\0';
    if (!o->sticky) {
        o->known = o->nd;
    }
    o->zero = (o->nd == 1 && o->digits[0] == '0');
    if (o->zero) {
        o->digits[0] = '0';
        o->digits[1] = '\0';
        o->nd = 1;
        o->known = 1;
        o->sticky = 0;
        o->sci_exp = 0;
    }
}

/* True when rounding to `keep` significant digits must increment the prefix.
 * A remainder past the stored digits still counts, including when those
 * digits are a short exact prefix that would otherwise be padded with zeros. */
static bool f128_remainder_rounds(const f128_dec *o, int keep, char rounding_mode) {
    if (keep < o->nd) {
        /* A remainder past the stored digits breaks a tie. */
        if (o->sticky && keep == o->nd - 1 && o->digits[keep] == '5' &&
                (rounding_mode == 'n' || rounding_mode == 'c')) {
            return true;
        }
        return should_round_up_digits(o->digits, keep, rounding_mode, o->negative);
    }
    if (!o->sticky) {
        return false;
    }
    if (rounding_mode == 'u') {
        return !o->negative;
    }
    if (rounding_mode == 'd') {
        return o->negative;
    }
    /* Guard digit at `keep` is an implied zero, or was not generated.
     * A sticky bit alone is not half an ulp. */
    return false;
}

/* Round to `keep` significant digits. A carry past the first digit increments
 * sci_exp (999 -> 1000 * 10^(exp-1) becomes 100 * 10^exp). */
static void f128_round_sig(f128_dec *o, int keep, char rounding_mode) {
    if (o->kind != 0 || keep < 1 || o->digits == NULL || keep > o->cap) {
        return;
    }
    if (o->zero) {
        memset(o->digits, '0', (size_t)keep);
        o->digits[keep] = '\0';
        o->nd = keep;
        o->sci_exp = 0;
        return;
    }
    if (f128_remainder_rounds(o, keep, rounding_mode)) {
        int i;
        if (o->nd < keep) {
            memset(o->digits + o->nd, '0', (size_t)(keep - o->nd));
        }
        i = keep - 1;
        while (i >= 0 && o->digits[i] == '9') {
            o->digits[i] = '0';
            i--;
        }
        if (i >= 0) {
            o->digits[i]++;
        } else {
            o->digits[0] = '1';
            memset(o->digits + 1, '0', (size_t)(keep - 1));
            o->sci_exp++;
        }
    } else if (o->nd < keep) {
        memset(o->digits + o->nd, '0', (size_t)(keep - o->nd));
    }
    o->nd = keep;
    o->digits[o->nd] = '\0';
    o->sticky = 0;
    o->known = o->nd;
}

static int f128_exp_overflow(int expv, int exp_digits) {
    int a;
    int digits = 1;
    if (exp_digits < 1) {
        return 0;
    }
    /* Overflow only when |expv| needs more than exp_digits digits. */
    a = expv < 0 ? -expv : expv;
    while (a > 9) {
        a /= 10;
        digits++;
    }
    return digits > exp_digits;
}

/* Caller frees. NULL if the exponent text does not fit.
 * zero_width selects %+02d (Ew.d with w = 0). */
static char *f128_format_exponent(int expv, int expw, int zero_width) {
    int width = expw + 1;
    int cap;
    int wrote;
    char *buf;
    if (zero_width) {
        cap = 16;
        buf = (char*)internal_malloc((size_t)cap);
        wrote = snprintf(buf, (size_t)cap, "%+02d", expv);
    } else {
        if (width < 2) {
            width = 2;
        }
        cap = width + 1;
        buf = (char*)internal_malloc((size_t)cap);
        wrote = snprintf(buf, (size_t)cap, "%+0*d", width, expv);
    }
    if (wrote < 0 || wrote >= cap) {
        internal_free(buf);
        return NULL;
    }
    return buf;
}

static void emit_special(char **result, int width, int negative, int kind, int plus) {
    const char *special;
    const char *short_str = NULL;
    int sl;
    if (kind == 1) {
        special = "NaN";
    } else if (negative) {
        special = "-Infinity";
        short_str = "-Inf";
    } else if (plus) {
        special = "+Infinity";
        short_str = "+Inf";
    } else {
        special = "Infinity";
        short_str = "Inf";
    }
    sl = (int)strlen(special);
    if (width > 0 && sl > width && short_str != NULL) {
        special = short_str;
        sl = (int)strlen(special);
    }
    if (width <= 0 || sl <= width) {
        append_n_chars(result, ' ', width > sl ? width - sl : 0);
        *result = append_to_string(*result, special);
    } else {
        append_n_chars(result, '*', width);
    }
}

/* Left-justify into `width` (width <= 0 means no padding). Processor-defined
 * mode drops one leading zero when that is the only character past the width. */
static void emit_real_field(char **result, int width, char *core, LeadingZeroMode leading_zero) {
    int len;
    if (leading_zero == LEADING_ZERO_SUPPRESS) {
        suppress_leading_zero(core);
    }
    len = (int)strlen(core);
    if (width <= 0) {
        *result = append_to_string(*result, core);
        return;
    }
    if (leading_zero == LEADING_ZERO_PROCESSOR_DEFINED && len == width + 1) {
        suppress_leading_zero(core);
        len = (int)strlen(core);
    }
    if (len > width) {
        append_n_chars(result, '*', width);
        return;
    }
    append_n_chars(result, ' ', width - len);
    *result = append_to_string(*result, core);
}

static void f128_put_sign(char *core, int *n, int negative, int plus) {
    if (negative) {
        core[(*n)++] = '-';
    } else if (plus) {
        core[(*n)++] = '+';
    }
}

/* Significant digits E/ES/D prints, or 0 when the scale is unusable. */
static int f128_ew_sig(int d, int scale) {
    int sig;
    if (d < 0) {
        d = 0;
    }
    if ((d > 0 && (scale <= -d || scale > d + 1)) || (d == 0 && scale != 1)) {
        return 0;
    }
    sig = (scale <= 0) ? (d + scale) : (d + 1);
    if (sig < 1) {
        sig = 1;
    }
    return sig;
}

/* E/ES/D core, no leading blanks. Returns 0 on success.
 * `o` must hold `sig + 1` digits so the guard survives. */
static int f128_ew_core(f128_dec o, int d, int scale, char rounding_mode,
                        int exp_digits, int width, const char *letter, int plus,
                        int is_es, char *core) {
    int sig;
    int expv;
    int expw;
    int n = 0;
    int drop_e = 0;
    int explen;
    int before;
    int after;
    int i;
    char *expbuf;
    (void)is_es;
    if (d < 0) {
        d = 0;
    }
    sig = f128_ew_sig(d, scale);
    if (sig < 1) {
        return -1;
    }
    if (!o.zero) {
        f128_round_sig(&o, sig, rounding_mode);
        expv = o.sci_exp + 1 - scale;
    } else {
        f128_round_sig(&o, sig, rounding_mode);
        expv = 0;
    }
    if (exp_digits > 0) {
        expw = exp_digits;
        if (f128_exp_overflow(expv, expw)) {
            return -1;
        }
    } else {
        int a = expv < 0 ? -expv : expv;
        expw = (a >= 100) ? 3 : 2;
        if (width > 0 && a >= 1000) {
            return -1;
        }
    }
    if (width == 0 && exp_digits <= 0) {
        expbuf = f128_format_exponent(expv, expw, 1);
    } else {
        expbuf = f128_format_exponent(expv, expw, 0);
    }
    if (expbuf == NULL) {
        return -1;
    }
    explen = (int)strlen(expbuf);
    drop_e = (exp_digits <= 0 && width > 0 &&
              (expv <= -100 || expv >= 100) && explen >= 4);
    f128_put_sign(core, &n, o.negative, plus);
    if (scale <= 0) {
        core[n++] = '0';
        core[n++] = '.';
        for (i = 0; i < -scale; i++) {
            core[n++] = '0';
        }
        for (i = 0; i < sig && i < o.nd; i++) {
            core[n++] = o.digits[i];
        }
        for (; i < sig; i++) {
            core[n++] = '0';
        }
    } else {
        before = scale;
        after = d - scale + 1;
        if (after < 0) {
            after = 0;
        }
        for (i = 0; i < before; i++) {
            core[n++] = (i < o.nd) ? o.digits[i] : '0';
        }
        core[n++] = '.';
        for (i = 0; i < after; i++) {
            int idx = before + i;
            core[n++] = (idx < o.nd) ? o.digits[idx] : '0';
        }
    }
    if (!drop_e && letter != NULL && letter[0] != '\0') {
        core[n++] = letter[0];
    }
    memcpy(core + n, expbuf, (size_t)explen);
    n += explen;
    core[n] = '\0';
    internal_free(expbuf);
    return 0;
}

static void handle_f128_decimal(char *format, lf_float128 val, int scale, char **result,
                                const char *letter, int plus, char rounding_mode,
                                LeadingZeroMode leading_zero) {
    f128_dec o = {0};
    int width = 0;
    int d = 0;
    int exp_digits = -1;
    int is_es;
    int sig;
    char *core;
    int cap;
    parse_decimal_or_en_format(format, &width, &d, &exp_digits);
    if (d < 0) {
        d = 0;
    }
    is_es = (tolower((unsigned char)format[1]) == 's');
    if (is_es) {
        scale = 1;
        leading_zero = LEADING_ZERO_PROCESSOR_DEFINED;
    }
    sig = f128_ew_sig(d, scale);
    /* Printed digits plus the guard. An invalid scale still needs a kind. */
    f128_load(&val, &o, sig > 0 ? sig + 1 : 1);
    if (o.kind != 0) {
        emit_special(result, width, o.negative, o.kind, plus);
        f128_release(&o);
        return;
    }
    cap = d + 64;
    if (exp_digits > 0) {
        cap += exp_digits;
    }
    if (cap < 128) {
        cap = 128;
    }
    core = (char*)internal_malloc((size_t)cap);
    if (f128_ew_core(o, d, scale, rounding_mode, exp_digits, width, letter, plus,
                     is_es, core) != 0) {
        internal_free(core);
        f128_release(&o);
        if (width > 0) {
            append_n_chars(result, '*', width);
        } else {
            *result = append_to_string(*result, "*");
        }
        return;
    }
    emit_real_field(result, width, core, leading_zero);
    internal_free(core);
    f128_release(&o);
}

static void handle_f128_en(char *format, lf_float128 val, char **result,
                           const char *letter, int plus, char rounding_mode) {
    f128_dec o = {0};
    int width = 0;
    int d = 0;
    int exp_digits = -1;
    int expv = 0;
    int before;
    int rem;
    int expw;
    int n = 0;
    int i;
    int nkeep;
    int drop_e;
    char *expbuf;
    char *core;
    parse_decimal_or_en_format(format, &width, &d, &exp_digits);
    if (d <= 0) {
        d = 9;
    }
    /* Exponent first: the digits before the point are 1, 2, or 3. */
    f128_load(&val, &o, 1);
    if (o.kind != 0) {
        emit_special(result, width, o.negative, o.kind, plus);
        f128_release(&o);
        return;
    }
    if (!o.zero) {
        rem = o.sci_exp % 3;
        if (rem < 0) {
            rem += 3;
        }
        before = rem + 1;
    } else {
        before = 1;
    }
    nkeep = before + d + 1;
    if (nkeep > o.cap) {
        f128_load(&val, &o, nkeep);
    }
    if (o.kind != 0) {
        emit_special(result, width, o.negative, o.kind, plus);
        f128_release(&o);
        return;
    }
    if (!o.zero) {
        rem = o.sci_exp % 3;
        if (rem < 0) {
            rem += 3;
        }
        expv = o.sci_exp - rem;
        before = o.sci_exp - expv + 1;
        f128_round_sig(&o, before + d, rounding_mode);
        if (!o.zero) {
            rem = o.sci_exp % 3;
            if (rem < 0) {
                rem += 3;
            }
            expv = o.sci_exp - rem;
            before = o.sci_exp - expv + 1;
            if (o.nd < before + d) {
                f128_round_sig(&o, before + d, rounding_mode);
            }
        }
    } else {
        before = 1;
        expv = 0;
        f128_round_sig(&o, before + d, rounding_mode);
    }
    if (exp_digits > 0) {
        expw = exp_digits;
        if (f128_exp_overflow(expv, expw)) {
            f128_release(&o);
            if (width > 0) {
                append_n_chars(result, '*', width);
            } else {
                *result = append_to_string(*result, "*");
            }
            return;
        }
    } else {
        int a = expv < 0 ? -expv : expv;
        expw = (a >= 100) ? 3 : 2;
        if (width > 0 && a >= 1000) {
            f128_release(&o);
            append_n_chars(result, '*', width);
            return;
        }
    }
    if (width == 0 && exp_digits <= 0) {
        expbuf = f128_format_exponent(expv, expw, 1);
    } else {
        expbuf = f128_format_exponent(expv, expw, 0);
    }
    if (expbuf == NULL) {
        f128_release(&o);
        if (width > 0) {
            append_n_chars(result, '*', width);
        } else {
            *result = append_to_string(*result, "*");
        }
        return;
    }
    core = (char*)internal_malloc((size_t)d + (size_t)before + strlen(expbuf) + 8);
    f128_put_sign(core, &n, o.negative, plus);
    for (i = 0; i < before; i++) {
        core[n++] = (i < o.nd) ? o.digits[i] : '0';
    }
    core[n++] = '.';
    for (i = 0; i < d; i++) {
        int idx = before + i;
        core[n++] = (idx < o.nd) ? o.digits[idx] : '0';
    }
    /* Without Ee the exponent letter is dropped before three digits. */
    drop_e = exp_digits < 0 && width > 0 && (expv <= -100 || expv >= 100);
    if (!drop_e && letter != NULL && letter[0] != '\0') {
        core[n++] = letter[0];
    }
    memcpy(core + n, expbuf, strlen(expbuf) + 1);
    emit_real_field(result, width, core, LEADING_ZERO_PROCESSOR_DEFINED);
    internal_free(expbuf);
    internal_free(core);
    f128_release(&o);
}

static void handle_f128_float(char *format, lf_float128 val, int scale, char **result,
                              int plus, char rounding_mode, LeadingZeroMode leading_zero) {
    f128_dec o = {0};
    int width = 0;
    int d = 0;
    int exp_digits = -1;
    int int_digits;
    int round_pos;
    int start;
    int buf_len;
    int carry = 0;
    int n = 0;
    int i;
    int min_len;
    int sticky = 0;
    int nkeep;
    char *buf;
    char *core;
    int omit_zero;
    parse_decimal_or_en_format(format, &width, &d, &exp_digits);
    if (d < 0) {
        d = 0;
    }
    (void)exp_digits;
    /* Exponent only. The integer digits of huge are not generated when the
     * field is too narrow to hold them. */
    f128_load(&val, &o, 1);
    if (o.kind != 0) {
        emit_special(result, width, o.negative, o.kind, plus);
        f128_release(&o);
        return;
    }
    if (!o.zero) {
        o.sci_exp += scale;
    }
    int_digits = (!o.zero && o.sci_exp >= 0) ? o.sci_exp + 1 : 0;
    min_len = (o.negative || plus ? 1 : 0) + (int_digits > 0 ? int_digits : 1) + 1 + d;
    if (width > 0 && int_digits > width) {
        f128_release(&o);
        append_n_chars(result, '*', width);
        return;
    }
    if (width > 0 && min_len > width + (int_digits == 0 ? 1 : 0)) {
        f128_release(&o);
        append_n_chars(result, '*', width);
        return;
    }
    round_pos = int_digits + d;
    start = o.zero ? round_pos + 1 : (int_digits - 1) - o.sci_exp;
    /* Digits that land in the field, plus the guard at round_pos. */
    nkeep = 1;
    if (!o.zero && start <= round_pos) {
        nkeep = round_pos - start + 1;
    }
    if (nkeep > o.cap) {
        int exp_scaled = o.sci_exp;
        f128_load(&val, &o, nkeep);
        if (!o.zero) {
            o.sci_exp = exp_scaled;
        }
    }
    buf_len = round_pos + 2;
    if (buf_len < 2) {
        buf_len = 2;
    }
    buf = (char*)internal_malloc((size_t)buf_len + 1);
    memset(buf, '0', (size_t)buf_len);
    buf[buf_len] = '\0';
    if (!o.zero && start < buf_len) {
        for (i = 0; i < o.nd && start + i < buf_len; i++) {
            buf[start + i] = o.digits[i];
        }
        /* A significant digit past round_pos did not fit in the guard slot. */
        if (i < o.nd && start + i > round_pos) {
            sticky = 1;
        }
    } else if (!o.zero && start > round_pos) {
        sticky = 1;
    }
    /* Remainder past the generated digits, after trailing zeros were stripped. */
    if (!sticky && o.sticky && !o.zero && start <= round_pos &&
            start + o.known >= round_pos) {
        sticky = 1;
    }
    if (sticky && round_pos + 1 >= 0 && round_pos + 1 < buf_len &&
            buf[round_pos + 1] == '0') {
        buf[round_pos + 1] = '1';
    }
    if (round_pos >= 0 && round_pos < buf_len &&
            should_round_up_digits(buf, round_pos, rounding_mode, o.negative)) {
        i = round_pos - 1;
        while (i >= 0 && buf[i] == '9') {
            buf[i] = '0';
            i--;
        }
        if (i >= 0) {
            buf[i]++;
        } else {
            carry = 1;
        }
    }
    if (carry) {
        int_digits += 1;
        memset(buf, '0', (size_t)buf_len);
        buf[0] = '1';
    }
    omit_zero = 0;
    if (int_digits == 0 && d > 0 && width == 0 &&
            leading_zero != LEADING_ZERO_PRINT) {
        omit_zero = 1;
    }
    core = (char*)internal_malloc((size_t)int_digits + (size_t)d + 8);
    f128_put_sign(core, &n, o.negative, plus);
    if (int_digits == 0) {
        if (!omit_zero) {
            core[n++] = '0';
        }
    } else if (!carry) {
        for (i = 0; i < int_digits; i++) {
            core[n++] = buf[i];
        }
    } else {
        core[n++] = '1';
        for (i = 1; i < int_digits; i++) {
            core[n++] = '0';
        }
    }
    core[n++] = '.';
    for (i = 0; i < d; i++) {
        if (carry) {
            core[n++] = '0';
        } else {
            int idx = int_digits + i;
            core[n++] = (idx >= 0 && idx < buf_len) ? buf[idx] : '0';
        }
    }
    core[n] = '\0';
    internal_free(buf);
    emit_real_field(result, width, core, leading_zero);
    internal_free(core);
    f128_release(&o);
}

// The number of blanks after a value that Gw.d, Gw.dE0 or Gw.dEe editing
// writes in the fixed form (F2023 13.7.5.2.3)
static int g_fixed_form_blanks(const char *format) {
    const char *exp_pos = strpbrk(format + 1, "eE");
    int exp_digits = exp_pos ? atoi(exp_pos + 1) : 0;
    return exp_digits > 0 ? exp_digits + 2 : 4;
}

static void handle_f128_g(char *format, lf_float128 val, int scale, char **result,
                          int plus, char rounding_mode, LeadingZeroMode leading_zero) {
    f128_dec o = {0};
    int width = 0;
    int precision = 0;
    int exp_digits = -1;
    int has_dot = 0;
    int s;
    int n_blanks;
    int core_width;
    int nkeep;
    char *core;
    char *field;
    const char *dot;
    const char *ep;
    if (strlen(format) > 1) {
        width = atoi(format + 1);
    }
    dot = strchr(format + 1, '.');
    if (dot != NULL) {
        has_dot = 1;
        precision = atoi(dot + 1);
    }
    ep = strpbrk(format + 1, "eE");
    if (ep != NULL) {
        exp_digits = atoi(ep + 1);
        if (exp_digits < 1) {
            exp_digits = 1;
        }
        if (exp_digits > 8) {
            exp_digits = 8;
        }
    }
    if (precision < 0) {
        precision = 0;
    }
    /* G0 stays the list-directed scientific form. One digit classifies NaN. */
    nkeep = (width == 0 && !has_dot) ? 1 : (precision > 0 ? precision + 1 : 1);
    f128_load(&val, &o, nkeep);
    if (o.kind != 0) {
        emit_special(result, width, o.negative, o.kind, plus);
        f128_release(&o);
        return;
    }
    if (width == 0 && !has_dot) {
        char buf[80];
        f128_release(&o);
        _lfortran_format_float128_fortran(buf, val);
        if (plus && buf[0] != '-') {
            *result = append_to_string(*result, "+");
        }
        if (leading_zero == LEADING_ZERO_SUPPRESS) {
            suppress_leading_zero(buf);
        }
        *result = append_to_string(*result, buf);
        return;
    }
    if (precision > 0) {
        f128_round_sig(&o, precision, rounding_mode);
    }
    s = o.zero ? 1 : (o.sci_exp + 1);
    if (precision > 0 && s >= 0 && s <= precision) {
        int decimals = precision - s;
        int int_digits = s > 0 ? s : 0;
        int n = 0;
        int i;
        if (decimals < 0) {
            decimals = 0;
        }
        core = (char*)internal_malloc((size_t)precision + 8);
        f128_put_sign(core, &n, o.negative, plus);
        if (int_digits == 0) {
            core[n++] = '0';
            core[n++] = '.';
            for (i = 0; i < decimals; i++) {
                core[n++] = (i < o.nd) ? o.digits[i] : '0';
            }
        } else {
            for (i = 0; i < int_digits; i++) {
                core[n++] = (i < o.nd) ? o.digits[i] : '0';
            }
            core[n++] = '.';
            for (i = 0; i < decimals; i++) {
                int idx = int_digits + i;
                core[n++] = (idx < o.nd) ? o.digits[idx] : '0';
            }
        }
        core[n] = '\0';
        n_blanks = width > 0 ? g_fixed_form_blanks(format) : 0;
        core_width = width > 0 ? width - n_blanks : 0;
        if (leading_zero == LEADING_ZERO_SUPPRESS ||
                (leading_zero == LEADING_ZERO_PROCESSOR_DEFINED &&
                 width > 0 && (int)strlen(core) > core_width)) {
            suppress_leading_zero(core);
        }
        if (width > 0 && (core_width <= 0 || (int)strlen(core) > core_width)) {
            internal_free(core);
            f128_release(&o);
            append_n_chars(result, '*', width);
            return;
        }
        field = (char*)internal_malloc((size_t)(width > 0 ? width : (int)strlen(core)) + 1);
        field[0] = '\0';
        if (width > 0) {
            int clen = (int)strlen(core);
            int pad = core_width - clen;
            int p = 0;
            if (pad > 0) {
                memset(field, ' ', (size_t)pad);
                p = pad;
            }
            memcpy(field + p, core, (size_t)clen);
            p += clen;
            memset(field + p, ' ', (size_t)n_blanks);
            field[p + n_blanks] = '\0';
        } else {
            memcpy(field, core, strlen(core) + 1);
        }
        *result = append_to_string(*result, field);
        internal_free(field);
        internal_free(core);
        f128_release(&o);
        return;
    }
    core = (char*)internal_malloc((size_t)(precision > 0 ? precision : 16) + 64);
    /* Exponential G form follows E editing, including the scale factor. */
    {
        f128_dec raw = {0};
        int sig = f128_ew_sig(precision > 0 ? precision : 0, scale);
        f128_load(&val, &raw, sig > 0 ? sig + 1 : 1);
        if (f128_ew_core(raw, precision > 0 ? precision : 0, scale, rounding_mode,
                         exp_digits, width, "E", plus, 0, core) != 0) {
            internal_free(core);
            f128_release(&raw);
            f128_release(&o);
            if (width > 0) {
                append_n_chars(result, '*', width);
            } else {
                *result = append_to_string(*result, "*");
            }
            return;
        }
        f128_release(&raw);
    }
    emit_real_field(result, width, core, leading_zero);
    internal_free(core);
    f128_release(&o);
}

static void handle_decimal(char* format, fmt_real val, bool extended, int scale, char** result, char* c,
                    bool is_signed_plus, char rounding_mode, LeadingZeroMode leading_zero) {
    // Consider an example: write(*, "(es10.2)") 1.123e+10
    // format = "es10.2", val = 11230000128.00, scale = 0, c = "E"

    int width_digits, decimal_digits, exp_digits;
    parse_decimal_or_en_format(format, &width_digits, &decimal_digits, &exp_digits);
    int width = width_digits;

    // Handle special values (Infinity, NaN) before any log10 calculations
    if (isnan(val) || isinf(val)) {
        const char* special_str;
        const char* short_str = NULL;
        if (isnan(val)) {
            special_str = "NaN";
        } else if (val < 0) {
            special_str = "-Infinity";
            short_str = "-Inf";
        } else if (is_signed_plus) {
            special_str = "+Infinity";
            short_str = "+Inf";
        } else {
            special_str = "Infinity";
            short_str = "Inf";
        }
        int special_len = (int)strlen(special_str);
        if (width > 0 && special_len > width && short_str != NULL) {
            special_str = short_str;
            special_len = (int)strlen(special_str);
        }
        if (width == 0 || special_len <= width) {
            if (width > special_len) {
                append_n_chars(result, ' ', width - special_len);
            }
            *result = append_to_string(*result, special_str);
        } else {
            append_n_chars(result, '*', width);
        }
        return;
    }

    int digits = decimal_digits;
    // signbit() keeps the minus sign of a negative zero
    bool is_negative = signbit(val);
    int sign_width = is_negative ? 1 : 0;
    bool sign_plus_exist = (is_signed_plus && !is_negative); // Positive sign
    // sign_width = 0
    // width = 10, digits = 2

    bool is_s_format = false;
    if (tolower(format[1]) == 's') {
        is_s_format = true;
        scale = 1;
    }
    // Room for the field, and for a number that is wider than the field
    size_t text_size = (size_t)width + digits + abs(scale) + 100;
    char val_stack[256], formatted_stack[256];
    char* val_str = get_text_buffer(val_stack, sizeof(val_stack), text_size);
    char* formatted_value = get_text_buffer(formatted_stack, sizeof(formatted_stack), text_size);
    val_str[0] = '\0';
    formatted_value[0] = '\0';
    // Only -d < k < d + 2 leaves a digit to show (F2018 13.7.2.3.3)
    if (scale > digits + 1 || (scale < 0 && scale <= -digits)) {
        goto overflow;
    }
    // The significant digits shown, rounded from the exact value of |val|
    // under the rounding mode, and their decimal exponent. A rounding carry
    // moves into the exponent before it is formatted: 9.96E+99 in ES8.1 is
    // 1.0+100.
    int decimal_exponent = 0;
    int integer_length = 1;
    int exponent_value = 0;
    if (val == 0.0) {
        int n_zeros = digits + scale > 0 ? digits + scale : 0;
        memset(val_str, '0', n_zeros);
        val_str[n_zeros] = '\0';
    } else {
        int sig = scale > 0 ? digits + 1 : digits + scale;
        if (sig < 1) sig = 1;
        char* rounded = fmt_significant_digits(val, extended, sig, rounding_mode,
            &decimal_exponent);
        memcpy(val_str, rounded, (size_t)sig + 1);
        internal_free(rounded);
        if (decimal_exponent >= 0) integer_length = decimal_exponent + 1;
        exponent_value = decimal_exponent + 1 - scale;
    }
    // val_str = "112", decimal_exponent = 10, exponent_value = 11

    int exp = 2;
    if (exp_digits > 0) {
        exp = exp_digits;
    } else if (is_s_format && (exponent_value < 0 ? -exponent_value : exponent_value) >= 10) {
        int abs_exp = (exponent_value < 0 ? -exponent_value : exponent_value);
        exp = (abs_exp == 0) ? 2 : (int)log10(abs_exp) + 1;
    } else if ((exponent_value < 0 ? -exponent_value : exponent_value) >= 100) {
        exp = 3;
    }
    // exp = 2;
    if (width > 0 && fmt_exponent_digits(exponent_value) > exp) {
        goto overflow;
    }

    char exponent[12];
    if (width_digits == 0) {
        sprintf(exponent, "%+02d", exponent_value);
    } else {
        int exp_width = exp + 1;
        if (exp_width > 10) exp_width = 10;

        int len = snprintf(exponent, sizeof(exponent), "%+0*d", exp_width, exponent_value);
        if (len < 0 || len >= sizeof(exponent)) {
            goto overflow;
        }
        // exponent = "+10"
    }

    int exp_length = (int)strlen(exponent);
    // The 'E' is dropped for 3+ digit exponents ONLY when no explicit Ee width is given
    // (i.e., when exp_digits <= 0). When an explicit Ee is specified, 'E' is always kept.
    bool drop_e = (exp_digits <= 0 && (exponent_value < 0 ? -exponent_value : exponent_value) >= 100 && exp_length >= 4 && width_digits != 0);
    int FIXED_CHARS_LENGTH = drop_e ? 2 : 3; // digit, ., [E]

    if (width == 0) {
        // For ES0.0E0 or similar, keep digits = 0 to match gfortran behavior
        if (digits == 0 && (width_digits != 0 || decimal_digits != 0)) {
            digits = 9;
        }
        width = sign_width + digits + FIXED_CHARS_LENGTH + exp_length;
    }
    if (digits > width - FIXED_CHARS_LENGTH +
            (leading_zero == LEADING_ZERO_SUPPRESS ? 1 : 0)) {
        goto overflow;
    }
    int val_str_len = (int)strlen(val_str);
    int zeroes_needed = digits - (val_str_len - integer_length);
    if (zeroes_needed < 0) zeroes_needed = 0;
    size_t max_zeroes = text_size - val_str_len - 1;
    if ((size_t)zeroes_needed > max_zeroes) zeroes_needed = (int)max_zeroes;

    for(int i = 0; i < zeroes_needed; i++) {
        val_str[val_str_len + i] = '0';
    }
    val_str[val_str_len + zeroes_needed] = '\0';

    int spaces = width - (sign_width + digits + FIXED_CHARS_LENGTH + exp_length + sign_plus_exist);
    // spaces = 2
    if (spaces > 0) {
        memset(formatted_value, ' ', spaces);
        formatted_value[spaces] = '\0';
    }

    if (scale > 1) {
        digits -= scale - 1;
    }

    if (sign_width == 1) {
        // adds `-` (negative) sign
        strcat(formatted_value, "-");
    } else if(sign_plus_exist){ // `SP specifier`
        strcat(formatted_value, "+");
    }

    if (scale <= 0) {
        strcat(formatted_value, "0.");
        for (int k = 0; k < (scale < 0 ? -scale : scale); k++) {
            strcat(formatted_value, "0");
        }
        if (digits + scale > 0) {
            strncat(formatted_value, val_str, digits + scale);
        }
    } else {
        char* temp = substring(val_str, 0, scale);
        strcat(formatted_value, temp);
        strcat(formatted_value, ".");
        char* new_str = substring(val_str, scale, (int)strlen(val_str));
        new_str[digits] = '\0';
        strcat(formatted_value, new_str);
        internal_free(new_str);
        internal_free(temp);
    }

    // Without Ee the exponent has at most three digits; only a real(10)
    // value can need more, and then it does not fit the field. A rounding
    // carry can bring the exponent back to three digits, as in 0.1000-999,
    // so the final exponent is checked.
    if (exp_digits <= 0 && width_digits != 0 &&
            (exponent_value < 0 ? -exponent_value : exponent_value) >= 1000) {
        goto overflow;
    }

    // Add 'E' unless dropped for 3+ digit exponents (when no explicit Ee given)
    if (!drop_e) {
        strcat(formatted_value, c);
    }
    // formatted_value = "  1.12E" or "  1.12" (if E dropped)
    strcat(formatted_value, exponent);
    // formatted_value = "  1.12E+10" or "  1.12+100" (if E dropped)

    if (leading_zero != LEADING_ZERO_PROCESSOR_DEFINED) {
        char* number = formatted_value;
        while (*number == ' ') number++;
        memmove(formatted_value, number, strlen(number) + 1);
        if (leading_zero == LEADING_ZERO_SUPPRESS) suppress_leading_zero(formatted_value);
        int length = (int)strlen(formatted_value);
        if (width_digits == 0) width = length;
        if (length > width) goto overflow;
        append_n_chars(result, ' ', width - length);
        *result = append_to_string(*result, formatted_value);
        goto done;
    }

    if (strlen(formatted_value) > width) {
        size_t formatted_len = strlen(formatted_value);
        if (formatted_len - width == 1) {
            if (formatted_value[0] == '0' && formatted_value[1] == '.') {
                memmove(formatted_value, formatted_value + 1, formatted_len);
                *result = append_to_string(*result, formatted_value);
                goto done;
            }
            if ((formatted_value[0] == '-' || formatted_value[0] == '+') &&
                formatted_value[1] == '0' && formatted_value[2] == '.') {
                memmove(formatted_value + 1, formatted_value + 2, formatted_len - 1);
                *result = append_to_string(*result, formatted_value);
                goto done;
            }
        }
        goto overflow;
    } else {
        *result = append_to_string(*result, formatted_value);
        goto done;
        // result = "  1.12E+10"
    }

    overflow:
    append_n_chars(result, '*', width);

    done:
    free_text_buffer(val_str, val_stack);
    free_text_buffer(formatted_value, formatted_stack);
}

/*
Ignore blank space characters within format specification, except
within character string edit descriptor

E.g.; "('Number : ', I 2, 5 X, A)" becomes '('Number : ', I2, 5X, A)'
*/
static char* remove_spaces_except_quotes(const fchar* format, const int64_t len, int* cleaned_format_len) {
    char* cleaned_format = internal_malloc(len + 1);

    int j = 0;
    // don't remove blank spaces from within character
    // string editor descriptor
    bool in_quotes = false;
    char current_quote = '\0';
    bool skipped_space = false;

    for (int i = 0; i < len; i++) {
        char c = format[i];
        if (c == '"' || c == '\'') {
            if (in_quotes && current_quote == c && (i + 1) < len && format[i + 1] == c) {
                cleaned_format[j++] = c;
                cleaned_format[j++] = c;
                i++;
                continue;
            }
            if (i == 0 || format[i - 1] != '\\') {
                // toggle in_quotes and set current_quote on entering or exiting quotes
                if (!in_quotes) {
                    if (skipped_space && j > 0 && cleaned_format[j - 1] == c) {
                        // Preserve a separator between two adjacent string edit
                        // descriptors so `'a' 'b'` does not collapse into `'a''b'`.
                        cleaned_format[j++] = ' ';
                    }
                    in_quotes = true;
                    current_quote = c;
                } else if (current_quote == c) {
                    in_quotes = false;
                    current_quote = '\0';
                }
            }
        }

        // Handle Hollerith constants: digits followed by 'h'/'H'
        // Copy the next n characters verbatim (preserving spaces)
        if (!in_quotes && isdigit(c)) {
            int digit_start = i;
            int hollerith_len = 0;
            int k = i;
            while (k < len && isdigit(format[k])) {
                hollerith_len = hollerith_len * 10 + (format[k] - '0');
                k++;
            }
            if (k < len && (format[k] == 'h' || format[k] == 'H')) {
                // Copy digits and 'h'/'H'
                for (int m = digit_start; m <= k; m++) {
                    cleaned_format[j++] = format[m];
                }
                // Copy next hollerith_len characters verbatim
                k++;
                for (int m = 0; m < hollerith_len && k < len; m++, k++) {
                    cleaned_format[j++] = format[k];
                }
                i = k - 1; // -1 because the for loop will i++
                skipped_space = false;
                continue;
            }
        }

        if (!isspace(c) || in_quotes) {
            cleaned_format[j++] = c; // copy non-space characters or any character within quotes
            skipped_space = false;
        } else {
            skipped_space = true;
        }
    }

    cleaned_format[j] = '\0';
    *cleaned_format_len = j;
    return cleaned_format;
}

static char* unescape_quoted_literal(const char* value, int64_t value_len, char quote_char, int64_t* out_len) {
    char* result = (char*)internal_malloc(value_len + 1);
    int64_t j = 0;
    for (int64_t i = 0; i < value_len; i++) {
        if (value[i] == quote_char && (i + 1) < value_len && value[i + 1] == quote_char) {
            result[j++] = quote_char;
            i++;
        } else {
            result[j++] = value[i];
        }
    }
    result[j] = '\0';
    *out_len = j;
    return result;
}

static int find_matching_parentheses(const fchar* format, const int64_t format_len, int index, bool *unbalanced){
    int parenCount = 0;
    bool in_quotes = false;
    char current_quote = '\0';
    *unbalanced = false;
    while (index < format_len) {
        if (format[index] == '"' || format[index] == '\'') {
            if (in_quotes && current_quote == format[index] && (index + 1) < format_len
                    && format[index + 1] == format[index]) {
                index += 2;
                continue;
            }

            if (!in_quotes) {
                in_quotes = true;
                current_quote = format[index];
            } else if (current_quote == format[index]) {
                in_quotes = false;
                current_quote = '\0';
            }
        }

        if (!in_quotes) {
            if (format[index] == '(') {
                parenCount++;
            } else if (format[index] == ')'){
                parenCount--;
            }
        }
        index++;
        if (parenCount == 0)
            break;
    }
    if (parenCount != 0) {
        *unbalanced = true;
        return -1;
    }
    return index;
}

/**
 * Check if a character is a data or control descriptor that requires comma separation
 */
static bool is_descriptor_requiring_comma(char c) {
    c = tolower(c);
    return (c == 'a' || c == 'i' || c == 'f' || c == 'e' || c == 'd' || 
            c == 'g' || c == 'l' || c == 'b' || c == 'o' || c == 'z' ||
            c == 't' || c == 's' || c == 'r');
}

// The index just past the DT edit descriptor that starts at `index`: `DT`,
// then an optional character literal and an optional v-list, such as
// `dt'list'(3,-2)`.
static int dt_descriptor_end(const char* cformat, int64_t format_len, int index) {
    index += 2;
    if (index < format_len && (cformat[index] == '\'' || cformat[index] == '"')) {
        char quote = cformat[index++];
        while (index < format_len) {
            if (cformat[index] == quote) {
                if ((index + 1) < format_len && cformat[index + 1] == quote) {
                    index += 2;
                    continue;
                }
                break;
            }
            index++;
        }
        if (index < format_len) index++; // The closing quote.
    }
    if (index < format_len && cformat[index] == '(') {
        int end = index + 1;
        while (end < format_len && (isdigit(cformat[end]) || cformat[end] == ','
                || cformat[end] == '-' || cformat[end] == '+')) {
            end++;
        }
        if (end < format_len && cformat[end] == ')') {
            index = end + 1;
        }
    }
    return index;
}

/**
 * parse fortran format string by extracting individual 'format specifiers'
 * (e.g. 'i', 't', '*' etc.) into an array of strings
 *
 * `fchar* format`: the fortran string we need to split into format specifiers (it should be null-independant)
 * `int* count`  : store count of format specifiers (passed by reference from caller)
 * `item_start`  :
 *
 * e.g. "(I5, F5.2, T10)" is split separately into "I5", "F5.2", "T10" as
 * format specifiers
*/
static char* dup_format_error(const char* msg) {
    size_t n = strlen(msg);
    char* copy = (char*)internal_malloc(n + 1);
    memcpy(copy, msg, n + 1);
    return copy;
}

// The length of the scale factor `[sign]digits P` at the start of `format`, or
// 0 when there is none.
static int scale_factor_length(const char* format) {
    int i = (format[0] == '-' || format[0] == '+') ? 1 : 0;
    int digits_start = i;
    while (isdigit((unsigned char)format[i])) i++;
    return (i > digits_start && tolower((unsigned char)format[i]) == 'p') ? i + 1 : 0;
}

static char** parse_fortran_format(const fchar* format, const int64_t format_len, int64_t *count, int64_t *item_start, char **parse_error) {
    const char* cformat = (const char*)format;
    char** format_values_2 = (char**)internal_malloc((*count + 1) * sizeof(char*));
    int64_t format_values_count = *count;
    int index = 0 , start = 0;
    bool last_was_descriptor = false;
    bool comma_seen = false;
    if (parse_error) *parse_error = NULL;

    while (index < format_len) {
        char** ptr = (char**)internal_realloc(format_values_2, (format_values_count + 1) * sizeof(char*));
        if (ptr == NULL) {
            perror("Memory allocation failed.\n");
            internal_free(format_values_2);
        } else {
            format_values_2 = ptr;
        }
        switch (tolower(cformat[index])) {
            case ' ' :
                break;
            case ',' :
                comma_seen = true;
                break;
            case '/' :
            case ':' :
            case '$' :
                format_values_2[format_values_count++] = substring(cformat, index, index+1);
                last_was_descriptor = false;
                comma_seen = false;
                break;
            case '*' :
                format_values_2[format_values_count++] = substring(cformat, index, index+1);
                break;
            case '"' :
                start = index++;
                while (index < format_len) {
                    if (cformat[index] == '"') {
                        if ((index + 1) < format_len && cformat[index + 1] == '"') {
                            index += 2;
                            continue;
                        }
                        break;
                    }
                    index++;
                }
                format_values_2[format_values_count++] = substring(cformat, start, index+1);
                last_was_descriptor = false;
                comma_seen = false;
                break;
            case '\'' :
                start = index++;
                while (index < format_len) {
                    if (cformat[index] == '\'') {
                        if ((index + 1) < format_len && cformat[index + 1] == '\'') {
                            index += 2;
                            continue;
                        }
                        break;
                    }
                    index++;
                }
                format_values_2[format_values_count++] = substring(cformat, start, index+1);
                last_was_descriptor = false;
                comma_seen = false;
                break;
            case 'a' :
                if (last_was_descriptor && !comma_seen) {
                    if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                    goto parse_fail;
                }
                start = index++;
                while (isdigit(cformat[index])) {
                    index++;
                }
                format_values_2[format_values_count++] = substring(cformat, start, index);
                index--;
                last_was_descriptor = true;
                comma_seen = false;
                break;
            case 'e' :
                if (last_was_descriptor && !comma_seen) {
                    if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                    goto parse_fail;
                }
                start = index++;
                bool edot = false;
                if (tolower(cformat[index]) == 'n') index++;
                if (tolower(cformat[index]) == 's') index++;
                while (isdigit(cformat[index])) index++;
                if (cformat[index] == '.') {
                    edot = true;
                    index++;
                } else {
                    if (parse_error) *parse_error = dup_format_error("Error: Period required in format specifier");
                    goto parse_fail;
                }
                while (isdigit(cformat[index])) index++;
                if (edot && (tolower(cformat[index]) == 'e' || tolower(cformat[index]) == 'n')) {
                    index++;
                    while (isdigit(cformat[index])) index++;
                }
                format_values_2[format_values_count++] = substring(cformat, start, index);
                index--;
                last_was_descriptor = true;
                comma_seen = false;
                break;
            case 'b' :
                start = index++;
                if (tolower(cformat[index]) == 'n' || tolower(cformat[index]) == 'z') {
                    if (last_was_descriptor && !comma_seen) {
                        if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                        goto parse_fail;
                    }
                    format_values_2[format_values_count++] = substring(cformat, start, index+1);
                    last_was_descriptor = true;
                    comma_seen = false;
                } else {
                    if (last_was_descriptor && !comma_seen) {
                        if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                        goto parse_fail;
                    }
                    bool dot = false;
                    while (isdigit(cformat[index])) index++;
                    if (cformat[index] == '.') {
                        dot = true;
                        index++;
                    }
                    while (isdigit(cformat[index])) index++;
                    if (dot && tolower(cformat[index]) == 'e') {
                        index++;
                        while (isdigit(cformat[index])) index++;
                    }
                    format_values_2[format_values_count++] = substring(cformat, start, index);
                    index--;
                    last_was_descriptor = true;
                    comma_seen = false;
                }
                break;
            case 'd' :
                start = index++;
                // 'DT' (derived type, with its character literal and
                // v-list), 'DC' and 'DP' (decimal edit mode) are letter
                // descriptors; everything else is 'D[w[.d]]'.
                if (tolower(cformat[index]) == 't') {
                    if (last_was_descriptor && !comma_seen) {
                        if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                        goto parse_fail;
                    }
                    index = dt_descriptor_end(cformat, format_len, start);
                    format_values_2[format_values_count++] = substring(cformat, start, index);
                    index--;
                    last_was_descriptor = true;
                    comma_seen = false;
                } else if (tolower(cformat[index]) == 'c' ||
                    tolower(cformat[index]) == 'p') {
                    if (last_was_descriptor && !comma_seen) {
                        if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                        goto parse_fail;
                    }
                    format_values_2[format_values_count++] = substring(cformat, start, index+1);
                    last_was_descriptor = true;
                    comma_seen = false;
                } else {
                    if (last_was_descriptor && !comma_seen) {
                        if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                        goto parse_fail;
                    }
                    bool dot = false;
                    if(tolower(cformat[index]) == 's') index++;
                    while (isdigit(cformat[index])) index++;
                    if (cformat[index] == '.') {
                        dot = true;
                        index++;
                    }
                    while (isdigit(cformat[index])) index++;
                    if (dot && tolower(cformat[index]) == 'e') {
                        index++;
                        while (isdigit(cformat[index])) index++;
                    }
                    format_values_2[format_values_count++] = substring(cformat, start, index);
                    index--;
                    last_was_descriptor = true;
                    comma_seen = false;
                }
                break;
            case 'l' :
                if (tolower(cformat[index + 1]) == 'z') {
                    if (last_was_descriptor && !comma_seen) {
                        if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                        goto parse_fail;
                    }
                    start = index;
                    index += 2;
                    if (tolower(cformat[index]) == 'p' ||
                            tolower(cformat[index]) == 's') index++;
                    format_values_2[format_values_count++] = substring(cformat, start, index);
                    index--;
                    last_was_descriptor = true;
                    comma_seen = false;
                    break;
                }
                // fall through
            case 'i' :
            case 'f' :
            case 'g' :
            case 'o' :
            case 'z' :
                if (last_was_descriptor && !comma_seen) {
                    if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                    goto parse_fail;
                }
                start = index++;
                bool dot = false;
                if(tolower(cformat[index]) == 's') index++;
                while (isdigit(cformat[index])) index++;
                if (cformat[index] == '.') {
                    dot = true;
                    index++;
                }
                while (isdigit(cformat[index])) index++;
                if (dot && tolower(cformat[index]) == 'e') {
                    index++;
                    while (isdigit(cformat[index])) index++;
                }
                format_values_2[format_values_count++] = substring(cformat, start, index);
                index--;
                last_was_descriptor = true;
                comma_seen = false;
                break;
            case 's': 
                if (last_was_descriptor && !comma_seen) {
                    if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                    goto parse_fail;
                }
                start = index++;
                if( cformat[index] == ','          || // 'S'  (default sign)
                    tolower(cformat[index]) == 'p' || // 'SP' (sign plus)
                    tolower(cformat[index]) == 's'    // 'SS' (sign suppress)
                    ){
                    if(cformat[index] == ',') --index; // Don't consume
                    format_values_2[format_values_count++] = substring(cformat, start, index+1);
                } else {
                    if (parse_error) *parse_error = dup_format_error("Error: Invalid format specifier. After 's' specifier");
                    goto parse_fail;
                }
                last_was_descriptor = true;
                comma_seen = false;
                break;
            case '(' : {
                bool unbalanced = false;
                start = index;
                index = find_matching_parentheses(format, format_len, index, &unbalanced);
                if (unbalanced) {
                    if (parse_error) *parse_error = dup_format_error("Error: Unbalanced parenthesis in format string");
                    goto parse_fail;
                }
                *item_start = format_values_count;
                format_values_2[format_values_count++] = substring(cformat, start, index);
                index--;
                break;
            }
            case 't' :
                // handle 'T', 'TL' & 'TR' editing see section 13.8.1.2 in 24-007.pdf
                if (last_was_descriptor && !comma_seen) {
                    if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                    goto parse_fail;
                }
                start = index++;
                if (tolower(cformat[index]) == 'l' || tolower(cformat[index]) == 'r') {
                     index++;  // move past 'L' or 'R'
                }
                // raise error when "T/TL/TR" is specified itself or with
                // non-positive width
                if (!isdigit(cformat[index])) {
                    if (parse_error) {
                        char *msg = (char*)internal_malloc(128);
                        snprintf(msg, 128, "Error: Positive width required with '%c%c' descriptor in format string",
                            cformat[start], cformat[start + 1]);
                        *parse_error = msg;
                    }
                    goto parse_fail;
                }
                while (isdigit(cformat[index])) {
                    index++;
                }
                format_values_2[format_values_count++] = substring(cformat, start, index);
                index--;
                last_was_descriptor = true;
                comma_seen = false;
                break;
            case 'x' :
                if (last_was_descriptor && !comma_seen) {
                    if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                    goto parse_fail;
                }
                format_values_2[format_values_count++] = substring(cformat, index, index+1);
                last_was_descriptor = true;
                comma_seen = false;
                break;
            case 'r':  // Rounding mode: RU, RD, RN, RZ
                if (last_was_descriptor && !comma_seen) {
                    if (parse_error) *parse_error = dup_format_error("Error: Missing comma between descriptors in format string");
                    goto parse_fail;
                }
                start = index++;
                if (tolower(cformat[index]) == 'u' || tolower(cformat[index]) == 'd' ||
                    tolower(cformat[index]) == 'n' || tolower(cformat[index]) == 'z' ||
                    tolower(cformat[index]) == 'c' || tolower(cformat[index]) == 'p') {
                    format_values_2[format_values_count++] = substring(cformat, start, index+1);
                    last_was_descriptor = true;
                    comma_seen = false;
                } else {
                    if (parse_error) *parse_error = dup_format_error("Error: Invalid rounding mode after 'R'");
                    goto parse_fail;
                }
                break;
            default :
                if (scale_factor_length(cformat + index) > 0) {
                    start = index;
                    index += scale_factor_length(cformat + index) - 1;
                    format_values_2[format_values_count++] = substring(cformat, start, index + 1);
                } else if (isdigit(cformat[index])) {
                    int num_start = index;
                    while (isdigit(cformat[index])) index++;
                    char* repeat_str = substring(cformat, num_start, index);
                    int64_t repeat = strtoll(repeat_str, NULL, 10);
                    internal_free(repeat_str);
                    if (tolower(cformat[index]) == 'h') {
                        index++;
                        if ((index + repeat) > format_len) {
                            if (parse_error) *parse_error = dup_format_error("Error: Hollerith descriptor exceeds format string length");
                            goto parse_fail;
                        }
                        format_values_2[format_values_count++] = substring(cformat, num_start, (int)(index + repeat));
                        index += (int)repeat - 1;
                    } else if (cformat[index] == '/') {
                        if (repeat == 1) {
                            format_values_2[format_values_count++] = substring(cformat, index, index + 1);
                        } else if (repeat > 1) {
                            format_values_2[format_values_count++] = substring(cformat, num_start, index + 1);
                        }
                    } else if (cformat[index] == '(') {
                        bool unbalanced = false;
                        int paren_start = index;
                        index = find_matching_parentheses(format, format_len, index, &unbalanced);
                        if (unbalanced) {
                            if (parse_error) *parse_error = dup_format_error("Error: Unbalanced parenthesis in format string");
                            goto parse_fail;
                        }
                        *item_start = format_values_count;
                        if (repeat == 1) {
                            format_values_2[format_values_count++] = substring(cformat, paren_start, index);
                        } else if (repeat > 1) {
                            format_values_2[format_values_count++] = substring(cformat, num_start, index);
                        }
                        index--;
                    } else if (tolower(cformat[index]) == 'd' &&
                               tolower(cformat[index + 1]) == 't') {
                        int dt_start = index;
                        index = dt_descriptor_end(cformat, format_len, dt_start);
                        if (repeat == 1) {
                            format_values_2[format_values_count++] = substring(cformat, dt_start, index);
                        } else if (repeat > 1) {
                            format_values_2[format_values_count++] = substring(cformat, num_start, index);
                        }
                        index--;
                    } else {
                        int desc_start = index;
                        while (isalpha(cformat[index])) index++;
                        if (isdigit(cformat[index])) {
                            while (isdigit(cformat[index])) index++;
                            if (cformat[index] == '.') index++;
                            while (isdigit(cformat[index])) index++;
                            if (cformat[index] == 'e' || cformat[index] == 'E') index++;
                            while (isdigit(cformat[index])) index++;
                        }
                        if (repeat == 1) {
                            format_values_2[format_values_count++] = substring(cformat, desc_start, index);
                        } else if (repeat > 1) {
                            format_values_2[format_values_count++] = substring(cformat, num_start, index);
                        }
                        index--;
                    }
                } else if (cformat[index] != ' ') {
                    if (parse_error) {
                        char *msg = (char*)internal_malloc(128);
                        snprintf(msg, 128, "Unsupported or unrecognized `%c` in format string", cformat[index]);
                        *parse_error = msg;
                    }
                    goto parse_fail;
                }
        }
        index++;
    }
    *count = format_values_count;
    return format_values_2;

parse_fail:
    for (int64_t i = 0; i < format_values_count; i++) {
        internal_free(format_values_2[i]);
    }
    internal_free(format_values_2);
    *count = 0;
    return NULL;
}

typedef enum primitive_types{
    INTEGER_64_TYPE = 0,
    INTEGER_32_TYPE = 1,
    INTEGER_16_TYPE = 2,
    INTEGER_8_TYPE = 3,
    FLOAT_64_TYPE = 4,
    FLOAT_32_TYPE = 5,
    CHAR_PTR_TYPE = 6,
    LOGICAL_8_TYPE = 7,
    CPTR_VOID_PTR_TYPE = 8,
    NONE_TYPE = 9,
    STRING_DESCRIPTOR_TYPE = 10,
    UNSIGNED_INTEGER_64_TYPE = 11,
    UNSIGNED_INTEGER_32_TYPE = 12,
    UNSIGNED_INTEGER_16_TYPE = 13,
    UNSIGNED_INTEGER_8_TYPE = 14,
    LOGICAL_32_TYPE = 15,
    LOGICAL_16_TYPE = 16,
    LOGICAL_64_TYPE = 17,
    FLOAT_128_TYPE = 18,
    FLOAT_80_TYPE = 19,
    // A derived-type item written by a defined output procedure.
    DTIO_TYPE = 20,
    INTEGER_128_TYPE = 21,
} Primitive_Types;

typedef struct lfortran_string_descriptor {
    char *data;
    int64_t length;
} LFortranStringDescriptor;

static inline bool is_logical_type(Primitive_Types t) {
    return t == LOGICAL_8_TYPE || t == LOGICAL_16_TYPE ||
           t == LOGICAL_32_TYPE || t == LOGICAL_64_TYPE;
}

static inline bool is_integer_type(Primitive_Types t) {
    return t == INTEGER_8_TYPE || t == INTEGER_16_TYPE ||
           t == INTEGER_32_TYPE || t == INTEGER_64_TYPE ||
           t == INTEGER_128_TYPE ||
           t == UNSIGNED_INTEGER_8_TYPE || t == UNSIGNED_INTEGER_16_TYPE ||
           t == UNSIGNED_INTEGER_32_TYPE || t == UNSIGNED_INTEGER_64_TYPE;
}

static inline bool logical_value_from_ptr(void *arg, Primitive_Types t) {
    switch (t) {
        case LOGICAL_8_TYPE:  return *(int8_t*)arg != 0;
        case LOGICAL_16_TYPE: return *(int16_t*)arg != 0;
        case LOGICAL_32_TYPE: return *(int32_t*)arg != 0;
        case LOGICAL_64_TYPE: return *(int64_t*)arg != 0;
        default: return *(int8_t*)arg != 0;
    }
}

// A real(10) item is stored in the LLVM type that the compiler uses for kind
// 10 (`LLVMUtils::getFPType`), which is not always the C long double. On
// Apple arm64 it is a 16-byte binary128, while the C long double is a double;
// the value is then read with the binary128 routines and has the precision of
// a double. On macOS x86-64 it is a double, while the C long double is the
// x87 extended type. Elsewhere the C long double is read, which is the x87
// extended type of the generated code on x86-64 Linux (other targets:
// https://github.com/lfortran/lfortran/issues/13935).
#if defined(__APPLE__) && defined(__aarch64__)
enum { REAL10_SIZE = 16 };
typedef lf_float128 real10_storage_t;
static inline long double load_real10(const void *p) {
    lf_float128 v;
    memcpy(&v, p, sizeof(v));
    return _lfortran_f128_to_double(v);
}
static inline void store_real10_storage(void *p, long double v) {
    lf_float128 q = _lfortran_f128_from_double((double)v);
    memcpy(p, &q, sizeof(q));
}
#elif defined(__APPLE__)
enum { REAL10_SIZE = sizeof(double) };
typedef double real10_storage_t;
static inline long double load_real10(const void *p) {
    double v;
    memcpy(&v, p, sizeof(v));
    return v;
}
static inline void store_real10_storage(void *p, long double v) {
    double d = (double)v;
    memcpy(p, &d, sizeof(d));
}
#else
enum { REAL10_SIZE = sizeof(long double) };
typedef long double real10_storage_t;
static inline long double load_real10(const void *p) {
    long double v;
    memcpy(&v, p, sizeof(v));
    return v;
}
static inline void store_real10_storage(void *p, long double v) {
    memcpy(p, &v, sizeof(v));
}
#endif

// Allocation of one real(10) element, which is LLVMUtils::getFPType(10):
// an 8-byte double on Apple x86-64, and a 16-byte slot elsewhere (binary128
// on Apple arm64, x87 on every other host). This is not REAL10_SIZE: on
// MSVC that load size is sizeof(long double) == 8 while the slot is 16.
#if defined(__APPLE__) && !defined(__aarch64__)
enum { REAL10_ELEM_SIZE = sizeof(double) };
#else
enum { REAL10_ELEM_SIZE = 16 };
#endif

// Little-endian 16-byte x87 image of a double (10-byte payload, zero pad).
// getFPType(10) is that slot where C long double is not a 16-byte x87 value.
#if !defined(__APPLE__) && LDBL_MANT_DIG != 64
static void store_x87_image(void *dst, double v) {
    uint64_t bits;
    uint8_t out[16];
    uint64_t mant;
    uint32_t exp80;
    unsigned sign;
    unsigned exp;
    uint64_t frac;
    int i;
    memcpy(&bits, &v, sizeof(bits));
    sign = (unsigned)(bits >> 63);
    exp = (unsigned)((bits >> 52) & 0x7ffu);
    frac = bits & 0xfffffffffffffull;
    memset(out, 0, sizeof(out));
    if (exp == 0) {
        if (frac == 0) {
            mant = 0;
            exp80 = 0;
        } else {
            uint64_t m = frac;
            int s = 0;
            while ((m & ((uint64_t)1 << 63)) == 0) {
                m <<= 1;
                s++;
            }
            mant = m;
            exp80 = (uint32_t)(15372 - s);
        }
    } else if (exp == 0x7ffu) {
        exp80 = 0x7fffu;
        mant = ((uint64_t)1 << 63) | (frac << 11);
    } else {
        exp80 = (uint32_t)(exp + 15360u);
        mant = ((uint64_t)1 << 63) | (frac << 11);
    }
    if (sign) exp80 |= 0x8000u;
    for (i = 0; i < 8; i++) out[i] = (uint8_t)(mant >> (8 * i));
    out[8] = (uint8_t)(exp80 & 0xffu);
    out[9] = (uint8_t)((exp80 >> 8) & 0xffu);
    memcpy(dst, out, 16);
}
#endif

// Write `v` into a getFPType(10) object. Returns 0 if that image cannot be
// written, so the caller does not report a successful read.
static inline int store_real10(void *dst, long double v) {
#if defined(__APPLE__) && defined(__aarch64__)
    lf_float128 q = _lfortran_f128_from_double((double)v);
    memcpy(dst, &q, sizeof(q));
    return 1;
#elif defined(__APPLE__)
    double d = (double)v;
    memcpy(dst, &d, sizeof(d));
    return 1;
#elif LDBL_MANT_DIG == 64
    if (sizeof(long double) != 16) return 0;
    memcpy(dst, &v, 16);
    return 1;
#else
    store_x87_image(dst, (double)v);
    return 1;
#endif
}


static char primitive_enum_to_format_specifier(Primitive_Types primitive_enum){
    switch(primitive_enum){
        case INTEGER_8_TYPE:
        case INTEGER_16_TYPE:
        case INTEGER_32_TYPE:
        case INTEGER_64_TYPE:
        case INTEGER_128_TYPE:
        case UNSIGNED_INTEGER_8_TYPE:
        case UNSIGNED_INTEGER_16_TYPE:
        case UNSIGNED_INTEGER_32_TYPE:
        case UNSIGNED_INTEGER_64_TYPE:
            return 'i';
            break;
        case FLOAT_32_TYPE:
        case FLOAT_64_TYPE:
        case FLOAT_80_TYPE:
        case FLOAT_128_TYPE:
            return 'f';
            break;
        case CHAR_PTR_TYPE:
        case STRING_DESCRIPTOR_TYPE:
            return 'a';
            break;
        case LOGICAL_8_TYPE:
        case LOGICAL_16_TYPE:
        case LOGICAL_32_TYPE:
        case LOGICAL_64_TYPE:
            return 'l';
            break;
        case CPTR_VOID_PTR_TYPE:
            return 'P'; // Not actual fortran specifier.
            break;
        default:
            fprintf(stderr,"Compiler Error : Unidentified Type %d\n", primitive_enum);
            error_exit();
    }

}

static bool is_format_match(char format_value, Primitive_Types current_arg_type){
    char current_arg_correct_format = primitive_enum_to_format_specifier(current_arg_type);

    char lowered_format_value = tolower(format_value);
    if (lowered_format_value == 'g') return true;
    if (lowered_format_value == 'z') {
        return current_arg_correct_format == 'i' ||
               current_arg_correct_format == 'f';
    }
    if (lowered_format_value == 'o') {
        return current_arg_correct_format == 'i';
    }
    if(lowered_format_value == 'd' || lowered_format_value == 'e'){
        lowered_format_value = 'f';
    }
    // Special conditions that are allowed by gfortran.
    bool special_conditions = (lowered_format_value == 'l' && current_arg_correct_format == 'a') ||
                               (lowered_format_value == 'a' && (current_arg_correct_format == 'l' ||
                                                                current_arg_correct_format == 'i' ||
                                                                current_arg_correct_format == 'f')) ||
                               (lowered_format_value == 'b' && (current_arg_correct_format == 'i' || current_arg_correct_format == 'f'));

    if(lowered_format_value != current_arg_correct_format && !special_conditions){
        return false;
    } else {
        return true;
    }
}

static void handle_hexadecimal(const char* format, Primitive_Types type,
        void* arg_ptr, char** result) {
    int width = 0;
    int min_digits = 1;
    if (strlen(format) > 1) {
        width = atoi(format + 1);
    }
    const char *dot = strchr(format + 1, '.');
    if (dot != NULL) {
        int parsed = atoi(dot + 1);
        if (parsed > 0) {
            min_digits = parsed;
        }
    }

    int byte_count = 0;
    uint64_t raw = 0;
    char *hex_full = NULL;
    switch (type) {
        case INTEGER_8_TYPE:
            byte_count = 1;
            raw = (uint64_t)(uint8_t)(*(int8_t*)arg_ptr);
            break;
        case INTEGER_16_TYPE:
            byte_count = 2;
            raw = (uint64_t)(uint16_t)(*(int16_t*)arg_ptr);
            break;
        case INTEGER_32_TYPE:
            byte_count = 4;
            raw = (uint64_t)(uint32_t)(*(int32_t*)arg_ptr);
            break;
        case INTEGER_64_TYPE:
            byte_count = 8;
            raw = (uint64_t)(*(int64_t*)arg_ptr);
            break;
        case UNSIGNED_INTEGER_8_TYPE:
            byte_count = 1;
            raw = (uint64_t)(*(uint8_t*)arg_ptr);
            break;
        case UNSIGNED_INTEGER_16_TYPE:
            byte_count = 2;
            raw = (uint64_t)(*(uint16_t*)arg_ptr);
            break;
        case UNSIGNED_INTEGER_32_TYPE:
            byte_count = 4;
            raw = (uint64_t)(*(uint32_t*)arg_ptr);
            break;
        case UNSIGNED_INTEGER_64_TYPE:
            byte_count = 8;
            raw = (uint64_t)(*(uint64_t*)arg_ptr);
            break;
        case FLOAT_32_TYPE: {
            byte_count = sizeof(float);
            uint32_t tmp = 0;
            memcpy(&tmp, arg_ptr, sizeof(float));
            raw = (uint64_t)tmp;
            break;
        }
        case FLOAT_64_TYPE: {
            byte_count = sizeof(double);
            uint64_t tmp = 0;
            memcpy(&tmp, arg_ptr, sizeof(double));
            raw = tmp;
            break;
        }
        case INTEGER_128_TYPE:
        case FLOAT_128_TYPE: {
            /* 128-bit value does not fit in raw: build the digits from its 16 bytes,
             * most significant byte first */
            byte_count = 16;
            unsigned char bytes128[16];
            memcpy(bytes128, arg_ptr, 16);
            hex_full = (char*)internal_malloc((2 * byte_count + 1) * sizeof(char));
            for (int i = 0; i < byte_count; i++) {
                snprintf(hex_full + 2 * i, 3, "%02X",
                    bytes128[byte_count - 1 - i]);
            }
            break;
        }
        default:
            fprintf(stderr, "Unsupported type for Z edit descriptor\n");
            error_exit();
    }

    int total_digits = byte_count * 2;
    if (total_digits <= 0) {
        total_digits = 1;
    }

    if (hex_full == NULL) {
        hex_full = (char*)internal_malloc((total_digits + 1) * sizeof(char));
        snprintf(hex_full, total_digits + 1, "%0*llX", total_digits,
            (unsigned long long)raw);
    }

    int start_idx = 0;
    while (start_idx < total_digits - 1 && hex_full[start_idx] == '0') {
        start_idx++;
    }

    int digits_len = total_digits - start_idx;
    if (digits_len <= 0) digits_len = 1;
    if (min_digits < 1) min_digits = 1;

    int output_len = digits_len > min_digits ? digits_len : min_digits;
    char *formatted = (char*)internal_malloc((output_len + 1) * sizeof(char));
    int leading_zeros = output_len - digits_len;
    for (int i = 0; i < leading_zeros; i++) {
        formatted[i] = '0';
    }
    memcpy(formatted + leading_zeros, hex_full + start_idx, digits_len);
    formatted[output_len] = '\0';

    if (width > 0 && width < output_len) {
        for (int i = 0; i < width; i++) {
            *result = append_to_string(*result, "*");
        }
        internal_free(hex_full);
        internal_free(formatted);
        return;
    }

    if (width > output_len) {
        int padding = width - output_len;
        char *spaces = (char*)internal_malloc((padding + 1) * sizeof(char));
        memset(spaces, ' ', padding);
        spaces[padding] = '\0';
        *result = append_to_string(*result, spaces);
        internal_free(spaces);
    }

    *result = append_to_string(*result, formatted);
    internal_free(hex_full);
    internal_free(formatted);
}

// The field of Bw.m editing: the digits with leading zeros up to m digits, right
// justified in w columns, or w asterisks if they do not fit; w = 0 is the least
// width needed. The caller frees the result, which has no terminating null.
static char* binary_field(const char* digits, int n_digits, int width, int min_digits,
        int* field_len) {
    int number_len = min_digits > n_digits ? min_digits : n_digits;
    *field_len = width > 0 ? width : number_len;
    char* field = (char*)internal_malloc((size_t)*field_len);
    if (number_len > *field_len) {
        memset(field, '*', (size_t)*field_len);
    } else {
        int blanks = *field_len - number_len;
        memset(field, ' ', (size_t)blanks);
        memset(field + blanks, '0', (size_t)(number_len - n_digits));
        memcpy(field + *field_len - n_digits, digits, (size_t)n_digits);
    }
    return field;
}

static void handle_octal(const char* format, Primitive_Types type,
        void* arg_ptr, char** result) {
    int width = 0;
    int min_digits = 1;
    if (strlen(format) > 1) {
        width = atoi(format + 1);
    }
    const char *dot = strchr(format + 1, '.');
    if (dot != NULL) {
        int parsed = atoi(dot + 1);
        if (parsed > 0) {
            min_digits = parsed;
        }
    }

    int bit_count = 0;
    uint64_t raw = 0;
    char *oct_full = NULL;
    switch (type) {
        case INTEGER_8_TYPE:
            bit_count = 8;
            raw = (uint64_t)(uint8_t)(*(int8_t*)arg_ptr);
            break;
        case INTEGER_16_TYPE:
            bit_count = 16;
            raw = (uint64_t)(uint16_t)(*(int16_t*)arg_ptr);
            break;
        case INTEGER_32_TYPE:
            bit_count = 32;
            raw = (uint64_t)(uint32_t)(*(int32_t*)arg_ptr);
            break;
        case INTEGER_64_TYPE:
            bit_count = 64;
            raw = (uint64_t)(*(int64_t*)arg_ptr);
            break;
        case INTEGER_128_TYPE: {
            lf_int128 v128;
            memcpy(v128.bytes, arg_ptr, 16);
            char oct_buf[48];
            int oct_len = lf_i128_to_oct(oct_buf, sizeof(oct_buf), v128);
            oct_full = (char*)internal_malloc((size_t)(oct_len + 1));
            memcpy(oct_full, oct_buf, (size_t)(oct_len + 1));
            bit_count = 128;
            break;
        }
        case UNSIGNED_INTEGER_8_TYPE:
            bit_count = 8;
            raw = (uint64_t)(*(uint8_t*)arg_ptr);
            break;
        case UNSIGNED_INTEGER_16_TYPE:
            bit_count = 16;
            raw = (uint64_t)(*(uint16_t*)arg_ptr);
            break;
        case UNSIGNED_INTEGER_32_TYPE:
            bit_count = 32;
            raw = (uint64_t)(*(uint32_t*)arg_ptr);
            break;
        case UNSIGNED_INTEGER_64_TYPE:
            bit_count = 64;
            raw = (uint64_t)(*(uint64_t*)arg_ptr);
            break;
        default:
            fprintf(stderr, "Unsupported type for O edit descriptor\n");
            error_exit();
    }

    int total_digits = 0;
    if (oct_full == NULL) {
        total_digits = (bit_count + 2) / 3;
        if (total_digits <= 0) {
            total_digits = 1;
        }
        oct_full = (char*)internal_malloc((total_digits + 1) * sizeof(char));
        snprintf(oct_full, total_digits + 1, "%0*llo", total_digits,
            (unsigned long long)raw);
    } else {
        total_digits = (int)strlen(oct_full);
    }

    int start_idx = 0;
    while (start_idx < total_digits - 1 && oct_full[start_idx] == '0') {
        start_idx++;
    }

    int digits_len = total_digits - start_idx;
    if (digits_len <= 0) digits_len = 1;
    if (min_digits < 1) min_digits = 1;

    int output_len = digits_len > min_digits ? digits_len : min_digits;
    char *formatted = (char*)internal_malloc((output_len + 1) * sizeof(char));
    int leading_zeros = output_len - digits_len;
    for (int i = 0; i < leading_zeros; i++) {
        formatted[i] = '0';
    }
    memcpy(formatted + leading_zeros, oct_full + start_idx, digits_len);
    formatted[output_len] = '\0';

    if (width > 0 && width < output_len) {
        for (int i = 0; i < width; i++) {
            *result = append_to_string(*result, "*");
        }
        internal_free(oct_full);
        internal_free(formatted);
        return;
    }

    if (width > output_len) {
        int padding = width - output_len;
        char *spaces = (char*)internal_malloc((padding + 1) * sizeof(char));
        memset(spaces, ' ', padding);
        spaces[padding] = '\0';
        *result = append_to_string(*result, spaces);
        internal_free(spaces);
    }

    *result = append_to_string(*result, formatted);
    internal_free(oct_full);
    internal_free(formatted);
}

typedef struct stack {
    int64_t* p;
    int32_t stack_size;
    int32_t top_index;
} Stack;  

static Stack* create_stack(){
    Stack* s = (Stack*)internal_malloc(sizeof(Stack));
    s->stack_size = 10; // intial value
    s->p = (int64_t*)internal_malloc(s->stack_size * sizeof(int64_t));
    s->top_index = -1;
    return s;
}

static void push_stack(Stack* x, int64_t val){
    if(x->top_index == x->stack_size - 1){ // Check if extending is needed.
        x->stack_size *= 2;
        x->p = (int64_t*)internal_realloc(x->p, x->stack_size * sizeof(int64_t));
    }
    x->p[++x->top_index] = val;
}

static void pop_stack(Stack* x){
    if(x->top_index == -1){
        fprintf(stderr,"Compiler Internal Error.\n");
        error_exit();
    }
    --x->top_index;
}

static inline int64_t get_stack_top(struct stack* s){
    return s->p[s->top_index];
}

static inline bool stack_empty(Stack* s){
    return s->top_index == -1;
}
static void free_stack(Stack* x){
    internal_free(x->p);
    internal_free(x);
}



typedef struct serialization_info{
    const char* serialization_string;
    int32_t current_stop; // current stop index in the serialization_string.
    Stack* array_sizes_stack; // Holds the sizes of the arrays (while nesting).
    Stack* array_serialiation_start_index; // Holds the index of '[' char in serialization
    // For each array in `array_serialiation_start_index`: 0, or, for an array
    // that a descriptor inside a struct describes (`A<rank>-<bytes>[...]`), the
    // address just past the descriptor, where the walk of the struct continues.
    Stack* array_descriptor_end;
    int64_t next_array_descriptor_end; // Its value for the array about to start
    Primitive_Types current_element_type;
    struct current_arg_info{
        va_list* args;
        void* current_arg; // holds pointer to the arg being printed (Scalar or Vector) 
        bool is_complex;
        int64_t current_string_len; // Holds string length 'If Exist'
        int32_t current_string_kind; // Bytes per character of the string arg
    } current_arg_info;
    struct runtime_sizes_lengths{ // Passed array sizes or string legnths.
        int64_t* ptr;
        int32_t current_index;
    } array_sizes, string_lengths;
    bool just_peeked; // Flag to indicate if we just peeked the next element.
    // Bytes of alignment padding the compiler asked us to skip once the
    // element in progress has been consumed (the `P<n>` marker).
    int64_t pending_padding;
    // For a `DTIO_TYPE` element (`D<k>-<bytes>`): the index of its defined
    // output procedure and the size of the item in bytes.
    int32_t current_dtio_index;
    int64_t current_dtio_bytes;
    char* temp_char_pp; // Dummy container (Should be removed)
    // True when `current_element_type` is an element of a consecutive-memory
    // character array (i.e. `array_sizes_stack` had a positive array count on
    // top when this element was parsed). Recorded when parsing the element
    // because `move_to_next_element` mutates `array_sizes_stack` for the next
    // element before calling `move_containing_ptr_next` to advance past this one.
    bool current_is_string_array_elem;
} Serialization_Info;



// Transforms serialized size (array-size, string-size)
static int64_t transform_string_size_into_int(struct serialization_info* s_info){
    int64_t array_size = 0;
    while(isdigit(s_info->serialization_string[s_info->current_stop])){
        array_size = array_size * 10 + (s_info->serialization_string[s_info->current_stop++] - '0');
    }
    return array_size;
}

// Reads the `-K<kind>` part that follows the string physical type. The kind is
// the number of bytes one character occupies: 1 for ASCII/default, 4 for
// ISO 10646 (UCS-4).
static void set_string_kind(Serialization_Info* s_info){
    if(s_info->serialization_string[s_info->current_stop] != '-' ||
       s_info->serialization_string[s_info->current_stop + 1] != 'K') {
        fprintf(stderr, "RunTime - compiler internal error"
            " : Missing character kind in string serialization --> %s\n",
                s_info->serialization_string);
        error_exit();
    }
    s_info->current_stop += 2;
    s_info->current_arg_info.current_string_kind =
        (int32_t)transform_string_size_into_int(s_info);
}

// Sets `current_string_length` either from the serialization string or passed run-time length
static void set_string_length(Serialization_Info* s_info){
    if(s_info->serialization_string[s_info->current_stop] == '-'){
        s_info->current_stop++;
        s_info->current_arg_info.current_string_len = 
            transform_string_size_into_int(s_info);
    } else {
        // Empty arrays have no descriptor to inspect.
        if (!stack_empty(s_info->array_sizes_stack) &&
            get_stack_top(s_info->array_sizes_stack) == 0) return;
        if (s_info->current_is_string_array_elem) return; // Character array has a shared element length.
            ASSERT_MSG(s_info->current_element_type != CHAR_PTR_TYPE,
                    "ICE:%s\n","Not supported -- Can't deduce length for CCHAR");
            s_info->current_arg_info.current_string_len = 
                *(int64_t*)((char*)s_info->current_arg_info.current_arg +
                    offsetof(LFortranStringDescriptor, length)); // Get string len.
    }
}
// Deserialize to know the physical type of string
static Primitive_Types get_string_primitive_type(Serialization_Info* s_info){
    if(s_info->serialization_string[s_info->current_stop++] != '-') {
        fprintf(stderr, "RunTime - compiler internal error"
            " : Unidentified Print Types Serialization for strings --> %s\n",
                s_info->serialization_string);
        error_exit();
    }
    char physical_type = s_info->serialization_string[s_info->current_stop++];
    if(physical_type == 'D'){
        bool DESC = 
            s_info->serialization_string[s_info->current_stop++] == 'E' &&
            s_info->serialization_string[s_info->current_stop++] == 'S' && 
            s_info->serialization_string[s_info->current_stop++] == 'C';
        if(!DESC){fprintf(stderr, "%s", "ERROR: string serializatino\n");error_exit();}
        return STRING_DESCRIPTOR_TYPE;
    } else if (physical_type == 'C'){
        bool CCHAR = 
            s_info->serialization_string[s_info->current_stop++] == 'C' &&
            s_info->serialization_string[s_info->current_stop++] == 'H' && 
            s_info->serialization_string[s_info->current_stop++] == 'A' &&
            s_info->serialization_string[s_info->current_stop++] == 'R';
        if(!CCHAR){fprintf(stderr, "%s", "ERROR: string serializatino\n");error_exit();}
        return CHAR_PTR_TYPE;
    } else {
        fprintf(stderr, "RunTime - compiler internal error"
            " : Unidentified Print Types Serialization for strings --> %s\n",
                s_info->serialization_string);
        error_exit();
    }  
}
// A Fortran Type (struct) has an array member of strings ==>`([s])`
static bool array_of_string_special_case(Serialization_Info* s_info){ // {string_descriptor*}
    bool in_struct;
    {   
        if(!stack_empty(s_info->array_sizes_stack)){
            int64_t tmp = get_stack_top(s_info->array_sizes_stack);
            pop_stack(s_info->array_sizes_stack);
            in_struct = !stack_empty(s_info->array_sizes_stack) && (get_stack_top(s_info->array_sizes_stack) < 0) /*means a struct*/;
            push_stack(s_info->array_sizes_stack, tmp); // Push back the size of the array.
        } else {
            in_struct = false;
        }
    }
    if(in_struct && (get_stack_top(s_info->array_sizes_stack) > 0) &&
        get_stack_top(s_info->array_descriptor_end) == 0 &&
        (s_info->current_element_type == CHAR_PTR_TYPE ||
        s_info->current_element_type == STRING_DESCRIPTOR_TYPE)){ 
        return true;
    } else {
        return false;
    }
}


// Moves a containing pointer (struct, array) to the next the element
static void move_containing_ptr_next(Serialization_Info* s_info){
    // Ordering of types is crucial (Matched with enum `Primitive_Types`)
    // These sizes are what `SerializeType` in libasr/codegen/asr_to_llvm.cpp
    // models as a member's `walked_size` when it computes the `P<n>` padding
    // markers, so the two must be changed together.
    static const int primitive_type_sizes[] = 
        {sizeof(int64_t), sizeof(int32_t), sizeof(int16_t),
        sizeof(int8_t) , sizeof(double), sizeof(float), 
        sizeof(char*), sizeof(int8_t), sizeof(void*), 0 /*Important to be zero*/,
        sizeof(LFortranStringDescriptor)/*String Descriptor*/,
        sizeof(uint64_t), sizeof(uint32_t), sizeof(uint16_t), sizeof(uint8_t),
        sizeof(int32_t)/*LOGICAL_32*/, sizeof(int16_t)/*LOGICAL_16*/,
        sizeof(int64_t)/*LOGICAL_64*/,
        16/*FLOAT_128: 16 bytes = 128 bits*/,
        REAL10_SIZE/*FLOAT_80*/,
        0/*DTIO: the size is serialized with each element*/,
        16/*INTEGER_128: 16 bytes = 128 bits*/ };
    if (s_info->current_is_string_array_elem) { // Array of strings (Consecutive memory)
        char* arr_str_ptr = *(char**)s_info->current_arg_info.current_arg;
        // The length counts characters of `kind` bytes each.
        s_info->temp_char_pp =  arr_str_ptr + s_info->current_arg_info.current_string_len
            * s_info->current_arg_info.current_string_kind;
        s_info->current_arg_info.current_arg = (void*)&s_info->temp_char_pp;
    } else {
        int64_t element_size = (s_info->current_element_type == DTIO_TYPE) ?
            s_info->current_dtio_bytes :
            primitive_type_sizes[s_info->current_element_type];
        s_info->current_arg_info.current_arg = 
            (void*)
            ((char*)s_info->current_arg_info.current_arg +
                element_size +
                s_info->pending_padding); // char* cast needed for windows MinGW.
    }
    s_info->pending_padding = 0;
}

/* Sets primitive type for the current argument
 by parsing through the serialization string. */
static void set_current_PrimitiveType(Serialization_Info* s_info){
    Primitive_Types *PrimitiveType = &s_info->current_element_type;
    switch (s_info->serialization_string[s_info->current_stop++])
    {
    case 'I':
        switch (s_info->serialization_string[s_info->current_stop++])
        {
        case '8':
            *PrimitiveType = INTEGER_64_TYPE;
            break;
        case '4':
            *PrimitiveType = INTEGER_32_TYPE;
            break;
        case '2':
            *PrimitiveType = INTEGER_16_TYPE;
            break;
        case '1':
            if (s_info->serialization_string[s_info->current_stop] == '6') {
                s_info->current_stop++;
                *PrimitiveType = INTEGER_128_TYPE;
            } else {
                *PrimitiveType = INTEGER_8_TYPE;
            }
            break;
        default:
            fprintf(stderr, "RunTime - compiler internal error"
                " : Unidentified Print Types Serialization --> %s\n",
                    s_info->serialization_string);
            error_exit();
            break;
        }
        break;
    case 'U':
        switch (s_info->serialization_string[s_info->current_stop++])
        {
        case '8':
            *PrimitiveType = UNSIGNED_INTEGER_64_TYPE;
            break;
        case '4':
            *PrimitiveType = UNSIGNED_INTEGER_32_TYPE;
            break;
        case '2':
            *PrimitiveType = UNSIGNED_INTEGER_16_TYPE;
            break;
        case '1':
            *PrimitiveType = UNSIGNED_INTEGER_8_TYPE;
            break;
        default:
            fprintf(stderr, "RunTime - compiler internal error"
                " : Unidentified Print Types Serialization --> %s\n",
                    s_info->serialization_string);
            error_exit();
            break;
        }
        break;
    case 'R':
        switch (s_info->serialization_string[s_info->current_stop++])
        {
        case '1':
            /* Must be R16 or R10 -- consume the second digit ('6' or '0') */
            if (s_info->serialization_string[s_info->current_stop] == '6') {
                s_info->current_stop++;
                *PrimitiveType = FLOAT_128_TYPE;
            } else if (s_info->serialization_string[s_info->current_stop] == '0') {
                s_info->current_stop++;
                *PrimitiveType = FLOAT_80_TYPE;
            } else {
                fprintf(stderr, "RunTime - compiler internal error"
                    " : Unidentified Print Types Serialization --> %s\n",
                        s_info->serialization_string);
                error_exit();
            }
            break;
        case '8':
            *PrimitiveType = FLOAT_64_TYPE;
            break;
        case '4':
            *PrimitiveType = FLOAT_32_TYPE;
            break;
        default:
            fprintf(stderr, "RunTime - compiler"
            "internal error : Unidentified Print Types Serialization --> %s\n",
                    s_info->serialization_string);
            error_exit();
            break;
        }
        break;
    case 'L': {
        // Parse bit width: L8, L16, L32, L64
        int bits = 0;
        while (s_info->serialization_string[s_info->current_stop] >= '0' &&
               s_info->serialization_string[s_info->current_stop] <= '9') {
            bits = bits * 10 + (s_info->serialization_string[s_info->current_stop] - '0');
            s_info->current_stop++;
        }
        switch (bits) {
            case 8:  *PrimitiveType = LOGICAL_8_TYPE; break;
            case 16: *PrimitiveType = LOGICAL_16_TYPE; break;
            case 32: *PrimitiveType = LOGICAL_32_TYPE; break;
            case 64: *PrimitiveType = LOGICAL_64_TYPE; break;
            default: *PrimitiveType = LOGICAL_32_TYPE; break;
        }
        break;
    }
    case 'S':{
        Primitive_Types str_phys_type = get_string_primitive_type(s_info);
        set_string_kind(s_info);
        set_string_length(s_info);
        *PrimitiveType = str_phys_type;
        break;
    }
    case 'D':{
        // `D<k>-<bytes>`: a derived-type item written by defined output
        // procedure `k`.
        s_info->current_dtio_index = (int32_t)transform_string_size_into_int(s_info);
        ASSERT_MSG(s_info->serialization_string[s_info->current_stop++] == '-',
            "%s\n", s_info->serialization_string);
        s_info->current_dtio_bytes = transform_string_size_into_int(s_info);
        *PrimitiveType = DTIO_TYPE;
        break;
    }
    case 'C':
        ASSERT_MSG(s_info->serialization_string[s_info->current_stop++] == 'P' &&
            s_info->serialization_string[s_info->current_stop++] == 't' &&
            s_info->serialization_string[s_info->current_stop++] == 'r',
            "%s\n",s_info->serialization_string);
        *PrimitiveType = CPTR_VOID_PTR_TYPE;
        break;
    default:
        fprintf(stderr, "RunTime - compiler internal error"
            " : Unidentified Print Types Serialization --> %s\n",
                s_info->serialization_string);
        error_exit();
        break;
    }
    s_info->current_is_string_array_elem =
        !stack_empty(s_info->array_sizes_stack) &&
        get_stack_top(s_info->array_sizes_stack) > 0 &&
        (*PrimitiveType == CHAR_PTR_TYPE || *PrimitiveType == STRING_DESCRIPTOR_TYPE);
}

/* Starts the walk of an array that is a component of a struct and is stored as
 an array descriptor --> `(I4,A1-64[R4])`. `current_stop` is just past the `A`.
 The elements of the array are contiguous. */
static void enter_array_descriptor(Serialization_Info* s_info, bool zero_size){
    int64_t rank = transform_string_size_into_int(s_info);
    ASSERT_MSG(s_info->serialization_string[s_info->current_stop++] == '-',
        "%s\n", s_info->serialization_string);
    int64_t bytes = transform_string_size_into_int(s_info);
    if(zero_size){ // There is no descriptor to look at
        push_stack(s_info->array_sizes_stack, 0);
        return;
    }
    move_containing_ptr_next(s_info);
    char* descriptor = (char*)s_info->current_arg_info.current_arg;
    // The descriptor starts with the address of the data and ends with the
    // lower bound, the extent and the stride of each dimension.
    void* data = *(void**)descriptor;
    int64_t* dims = (int64_t*)(descriptor + bytes) - 3 * rank;
    int64_t size = (data == NULL) ? 0 : 1;
    for(int64_t i = 0; i < rank; i++){
        size *= dims[3 * i + 1];
    }
    push_stack(s_info->array_sizes_stack, size);
    s_info->next_array_descriptor_end = (int64_t)(intptr_t)(descriptor + bytes);
    s_info->current_arg_info.current_arg = data;
    s_info->current_element_type = NONE_TYPE;
    s_info->current_is_string_array_elem = false;
}

/*
    Fetches the type of next element that will get printed + 
    sets the `current_arg` to the desired pointer.
    Return `false` if no elements remaining.
*/
static bool move_to_next_element(struct serialization_info* s_info, bool peek){
    // Handle `peek` flag logic
    if(s_info->just_peeked && peek ||
        (s_info->just_peeked && !peek)){ // already `s_info` is set with current element.
        s_info->just_peeked = peek;
        return s_info->current_element_type != NONE_TYPE;
    } else{ // Get next.
        s_info->just_peeked = peek;
    }

    while(true){
        char cur = s_info->serialization_string[s_info->current_stop];
        // Zero-size array OR inside zero-size array --> e.g. (0[(I8,4[S])])
        bool zero_size = (!stack_empty(s_info->array_sizes_stack) &&
                            (get_stack_top(s_info->array_sizes_stack) == 0)); 
        if(isdigit(cur)){ // ArraySize --> `50[I4]`
            int64_t array_size = transform_string_size_into_int(s_info);
            ASSERT_MSG(s_info->serialization_string[s_info->current_stop] == '[',
                "RunTime - Compiler Internal error "
                ": Wrong serialization for print statement --> %s\n",
                s_info->serialization_string);
            zero_size ? push_stack(s_info->array_sizes_stack, 0):
                        push_stack(s_info->array_sizes_stack, array_size);
        } else if (cur == 'A'){ // Array in a struct, described by a descriptor
            ++s_info->current_stop;
            enter_array_descriptor(s_info, zero_size);
        } else if (cur == '['){ //ArrayStart
            if(stack_empty(s_info->array_sizes_stack)){// Runtime-NonStringSerialized arraysize.
                push_stack(s_info->array_sizes_stack,
                    s_info->array_sizes.ptr[s_info->array_sizes.current_index++]); 
            }
            // Remeber where the array starts to handle this nested case --> `10[(10[I4]))]`
            ++s_info->current_stop;
            push_stack(s_info->array_serialiation_start_index, s_info->current_stop);
            push_stack(s_info->array_descriptor_end, s_info->next_array_descriptor_end);
            s_info->next_array_descriptor_end = 0;
        } else if (cur == ']'){ // ArrayEnd
            if(!zero_size &&  (get_stack_top(s_info->array_sizes_stack) - 1 == 0) || 
                (zero_size &&  (get_stack_top(s_info->array_sizes_stack) - 1 == -1))){ // Move to the next element.
                pop_stack(s_info->array_sizes_stack);
                pop_stack(s_info->array_serialiation_start_index);
                int64_t descriptor_end = get_stack_top(s_info->array_descriptor_end);
                pop_stack(s_info->array_descriptor_end);
                if(descriptor_end != 0){ // Continue after the descriptor
                    s_info->current_arg_info.current_arg = (void*)(intptr_t)descriptor_end;
                    s_info->current_element_type = NONE_TYPE;
                    s_info->current_is_string_array_elem = false;
                    s_info->pending_padding = 0;
                }
                ++s_info->current_stop;
            } else { // Decrement Size + Move to the begining of the array.
                ASSERT_MSG(!zero_size,
                    "%s\n", "Zero-size vector shouldn't go back to the begining.");
                int64_t arr_size_decremented = get_stack_top(s_info->array_sizes_stack) - 1;
                pop_stack(s_info->array_sizes_stack);
                push_stack(s_info->array_sizes_stack, arr_size_decremented);
                s_info->current_stop = (int32_t)get_stack_top(s_info->array_serialiation_start_index);
            }
        } else if (cur == '(' || cur == '{') { // StructStart, complexStart
            s_info->current_arg_info.is_complex = (cur == '{');
            // Keep empty arrays empty while walking a contained struct.
            push_stack(s_info->array_sizes_stack, zero_size ? 0 : -1000000); // dummy size. needed to know when to move from arg* to another.
            ++s_info->current_stop;
        } else if (cur == ')' || cur == '}') { // StructEnd, ComplexEnd
            s_info->current_arg_info.is_complex = false;
            pop_stack(s_info->array_sizes_stack);
            ++s_info->current_stop;
        } else if (cur == 'P'){ // Alignment padding inside a struct --> `(R8,I4,P4)`
            ++s_info->current_stop;
            int64_t padding = transform_string_size_into_int(s_info);
            if(!zero_size){
                s_info->pending_padding += padding;
            }
        } else if (cur == ','){ // Separator between scalars or in compound type --> `I4,R8`, (I4,R8)`.
            ++s_info->current_stop;
            // Only move from passed arg to another in the `va_list` when we don't have struct or array in process.
            if(stack_empty(s_info->array_sizes_stack)){ 
                ASSERT(stack_empty(s_info->array_serialiation_start_index));
                s_info->current_arg_info.current_arg = va_arg(*s_info->current_arg_info.args, void*);
                s_info->current_element_type = NONE_TYPE; // Important to set type to none when moving from whole argument to another
                s_info->current_is_string_array_elem = false;
                s_info->pending_padding = 0; // Trailing padding of the previous argument.
            } 
        } else if(cur == '\0'){ // End of Serialization.
            ASSERT( stack_empty(s_info->array_sizes_stack) && 
                    stack_empty(s_info->array_serialiation_start_index));
            s_info->current_arg_info.current_arg = NULL;
            s_info->current_element_type = NONE_TYPE;
            s_info->current_is_string_array_elem = false;
            s_info->pending_padding = 0;
            return false;
        } else { // Type
            if(zero_size) {
                set_current_PrimitiveType(s_info);/*Keep deserializing*/
                continue;
            }
            move_containing_ptr_next(s_info); // Moves containing pointer to the next element
            set_current_PrimitiveType(s_info);
            return true;
        }
    }
}

static void format_float_fortran(char* result, float val) {
    if (isnan(val)) {
        sprintf(result, "NaN");
        return;
    }
    if (isinf(val)) {
        sprintf(result, "%sInfinity", (val < 0) ? "-" : "");
        return;
    }
    float abs_val = fabsf(val);
    
    if (abs_val == 0.0f) {
        sprintf(result, signbit(val) ? "-0.00000000" : "0.00000000");
        return;
    }
    if (abs_val < 0.1f || abs_val >= 1.0e8f) {
        lf_c_sprintf(result, "%.8E", val);
        return;
    }

    int magnitude = (int)floor(log10f(abs_val)) + 1;
    int decimal_places = 9 - magnitude;
    if (decimal_places < 0) decimal_places = 0;
    
    char format_str[32];
    sprintf(format_str, "%%.%df", decimal_places);
    lf_c_sprintf(result, format_str, val);
}

static void format_double_fortran(char* result, double val) {
    if (isnan(val)) {
        sprintf(result, "NaN");
        return;
    }
    if (isinf(val)) {
        sprintf(result, "%sInfinity", (val < 0) ? "-" : "");
        return;
    }
    double abs_val = fabs(val);
    
    if (abs_val == 0.0) {
        sprintf(result, signbit(val) ? "-0.0000000000000000" : "0.0000000000000000");
        return;
    }

    if (abs_val < 0.1 || abs_val >= 1.0e16) {
        lf_c_sprintf(result, "%.16E", val);
        char* e_pos = strchr(result, 'E');
        if (e_pos != NULL) {
            char sign = e_pos[1];
            int exp_val = atoi(e_pos + 2);
            sprintf(e_pos, "E%c%03d", sign, (exp_val < 0 ? -exp_val : exp_val));
        }
        return;
    }
    
    int magnitude = (int)floor(log10(abs_val)) + 1;
    int decimal_places = 17 - magnitude;
    if (decimal_places < 0) decimal_places = 0;
    
    char format_str[32];
    sprintf(format_str, "%%.%df", decimal_places);
    lf_c_sprintf(result, format_str, val);
}

static void format_long_double_fortran(char* result, long double val) {
    if (isnan(val)) {
        sprintf(result, "NaN");
        return;
    }
    if (isinf(val)) {
        sprintf(result, "%sInfinity", (val < 0) ? "-" : "");
        return;
    }
    long double abs_val = fabsl(val);
    
    if (abs_val == 0.0L) {
        sprintf(result, signbit(val) ? "-0.000000000000000000000" : "0.000000000000000000000");
        return;
    }

    if (abs_val < 0.1L || abs_val >= 1.0e20L) {
        lf_c_sprintf(result, "%.20LE", val);
        char* e_pos = strchr(result, 'E');
        if (e_pos != NULL) {
            char sign = e_pos[1];
            int exp_val = atoi(e_pos + 2);
            sprintf(e_pos, "E%c%03d", sign, (exp_val < 0 ? -exp_val : exp_val));
        }
        return;
    }
    
    int magnitude = (int)floorl(log10l(abs_val)) + 1;
    int decimal_places = 21 - magnitude;
    if (decimal_places < 0) decimal_places = 0;
    
    char format_str[32];
    sprintf(format_str, "%%.%dLf", decimal_places);
    lf_c_sprintf(result, format_str, val);
}

// Pad a formatted real number to a fixed-width field matching Fortran
// list-directed G descriptor output (e.g., G16.8E2 for real*4).
// For F-format (no exponent): right-justify in (total_width - e_trail),
// then append e_trail trailing blanks.
// For E-format (contains 'E'): right-justify in total_width.
static void pad_complex_field(char* result, int total_width) {
    int len = (int)strlen(result);
    if (len < total_width) {
        memmove(result + total_width - len, result, len);
        memset(result, ' ', total_width - len);
    }
    result[total_width > len ? total_width : len] = '\0';
}

static void pad_real_field(char* result, int total_width, int e_trail) {
    int len = (int)strlen(result);
    bool is_e = (strchr(result, 'E') != NULL || strchr(result, 'e') != NULL);
    if (is_e) {
        if (len < total_width) {
            memmove(result + total_width - len, result, len);
            memset(result, ' ', total_width - len);
        }
        result[total_width > len ? total_width : len] = '\0';
    } else {
        int f_width = total_width - e_trail;
        if (len < f_width) {
            memmove(result + f_width - len, result, len);
            memset(result, ' ', f_width - len);
            len = f_width;
        }
        memset(result + len, ' ', e_trail);
        result[len + e_trail] = '\0';
    }
}

// In COMMA decimal edit mode the decimal symbol of a numeric output field is a
// comma instead of a decimal point (F2018 13.6). Only the digits produced by a
// numeric edit descriptor are affected, never literal format text.
static void apply_decimal_edit_mode(char* buf, int decimal_mode) {
    if (decimal_mode != 1 || buf == NULL) return;
    for (int64_t i = 0; buf[i] != '\0'; i++) {
        if (buf[i] == '.') buf[i] = ',';
    }
}

// Returns the length of the string that is printed inside result
//
// Used for list-directed (`print *, ...` / `write(*,*) ...`) output. Each
// value is emitted with Flang-style minimal width: no fixed Gw.d field
// padding, no leading whitespace. Items are separated by a single space in
// `default_formatting`, which also writes the leading blank of the record
// when asked to.
static int64_t print_into_string(Serialization_Info* s_info,  char* result, int decimal_mode){
    void* arg = s_info->current_arg_info.current_arg;
    switch (s_info->current_element_type){
        case INTEGER_128_TYPE: {
            lf_int128 v128;
            memcpy(v128.bytes, arg, 16);
            lf_i128_to_decimal(result, 60, v128);
            break;
        }
        case INTEGER_64_TYPE:
            sprintf(result, "%"PRId64, *(int64_t*)arg);
            break;
        case INTEGER_32_TYPE:
            sprintf(result, "%"PRId32, *(int32_t*)arg);
            break;
        case INTEGER_16_TYPE:
            sprintf(result, "%hi", *(int16_t*)arg);
            break;
        case INTEGER_8_TYPE:
            sprintf(result, "%hhi", *(int8_t*)arg);
            break;
        case UNSIGNED_INTEGER_64_TYPE:
            sprintf(result, "%"PRIu64, *(uint64_t*)arg);
            break;
        case UNSIGNED_INTEGER_32_TYPE:
            sprintf(result, "%"PRIu32, *(uint32_t*)arg);
            break;
        case UNSIGNED_INTEGER_16_TYPE:
            sprintf(result, "%hu", *(uint16_t*)arg);
            break;
        case UNSIGNED_INTEGER_8_TYPE:
            sprintf(result, "%hhu", *(uint8_t*)arg);
            break;
        case FLOAT_64_TYPE:
            if(s_info->current_arg_info.is_complex){
                double real = *(double*)arg;
                move_to_next_element(s_info, false);
                double imag = *(double*)s_info->current_arg_info.current_arg;
                char real_str[64], imag_str[64];
                format_double_fortran(real_str, real);
                format_double_fortran(imag_str, imag);
                apply_decimal_edit_mode(real_str, decimal_mode);
                apply_decimal_edit_mode(imag_str, decimal_mode);
                sprintf(result, "(%s%c%s)", real_str,
                    decimal_mode == 1 ? ';' : ',', imag_str);
            } else {
                format_double_fortran(result, *(double*)arg);
                apply_decimal_edit_mode(result, decimal_mode);
            }
            break;
        case FLOAT_32_TYPE:
            if(s_info->current_arg_info.is_complex){
                float real = *(float*)arg;
                move_to_next_element(s_info, false);
                float imag = *(float*)s_info->current_arg_info.current_arg;
                char real_str[64], imag_str[64];
                format_float_fortran(real_str, real);
                format_float_fortran(imag_str, imag);
                apply_decimal_edit_mode(real_str, decimal_mode);
                apply_decimal_edit_mode(imag_str, decimal_mode);
                sprintf(result, "(%s%c%s)", real_str,
                    decimal_mode == 1 ? ';' : ',', imag_str);
            } else {
                format_float_fortran(result, *(float*)arg);
                apply_decimal_edit_mode(result, decimal_mode);
            }
            break;
        case LOGICAL_8_TYPE:
        case LOGICAL_16_TYPE:
        case LOGICAL_32_TYPE:
        case LOGICAL_64_TYPE:
            sprintf(result, "%c", logical_value_from_ptr(arg, s_info->current_element_type) ? 'T' : 'F');
            break;
        case CHAR_PTR_TYPE:
        case STRING_DESCRIPTOR_TYPE:{
            if(array_of_string_special_case(s_info)){fprintf(stderr,"ERROR : implement this\n");error_exit();}
            char* char_ptr = *(char**)arg;
                if(char_ptr == NULL){
                    sprintf(result, "%s", " ");
                } else if(s_info->current_arg_info.current_string_kind > 1){
                    // A kind > 1 value is code units in memory; write it out
                    // as UTF-8.
                    int64_t encoded_len;
                    char* encoded = _lfortran_unicode_to_utf8(char_ptr,
                        s_info->current_arg_info.current_string_len,
                        s_info->current_arg_info.current_string_kind, &encoded_len);
                    memcpy(result, encoded, encoded_len);
                    *(result + encoded_len) = '\0';
                    internal_free(encoded);
                    return encoded_len;
                } else {
                    memcpy(result,
                        char_ptr,
                        s_info->current_arg_info.current_string_len);
                    *(result + s_info->current_arg_info.current_string_len) = '\0';
                    return s_info->current_arg_info.current_string_len;
                }
                break;
        }
        case CPTR_VOID_PTR_TYPE:
            sprintf(result, "%p",*(void**)arg);
            break;
        case FLOAT_128_TYPE: {
            lf_float128 val128;
            memcpy(&val128, arg, 16);
            if (s_info->current_arg_info.is_complex) {
                char real_str[256], imag_str[256];
                _lfortran_format_float128_fortran(real_str, val128);
                move_to_next_element(s_info, false);
                lf_float128 imag128;
                memcpy(&imag128, s_info->current_arg_info.current_arg, 16);
                _lfortran_format_float128_fortran(imag_str, imag128);
                apply_decimal_edit_mode(real_str, decimal_mode);
                apply_decimal_edit_mode(imag_str, decimal_mode);
                sprintf(result, "(%s%c%s)", real_str,
                    decimal_mode == 1 ? ';' : ',', imag_str);
            } else {
                _lfortran_format_float128_fortran(result, val128);
                apply_decimal_edit_mode(result, decimal_mode);
            }
            break;
        }
        case FLOAT_80_TYPE: {
            if (s_info->current_arg_info.is_complex) {
                char real_str[256], imag_str[256];
                format_long_double_fortran(real_str, load_real10(arg));
                move_to_next_element(s_info, false);
                format_long_double_fortran(imag_str,
                    load_real10(s_info->current_arg_info.current_arg));
                apply_decimal_edit_mode(real_str, decimal_mode);
                apply_decimal_edit_mode(imag_str, decimal_mode);
                sprintf(result, "(%s%c%s)", real_str,
                    decimal_mode == 1 ? ';' : ',', imag_str);
            } else {
                format_long_double_fortran(result, load_real10(arg));
                apply_decimal_edit_mode(result, decimal_mode);
            }
            break;
        }
        default :
            fprintf(stderr, "Unknown type");
            error_exit();
    }

    return strlen(result);
}

static bool strip_outer_parenthesis(const char* str, int len, char* output) {
    if (len < 2 || str[0] != '(') {
        return false;
    }
    {
        int nest = 0;
        int i;
        // Locate the ')' matching the outermost '('. Any characters past that
        // closing ')' are silently ignored (matches behavior of other compilers
        // such as flang/gfortran for `print "(a)xx"` etc.).
        for (i = 0; i < len; i++) {
            if (str[i] == '\'' || str[i] == '"') {
                // Parentheses inside a character string edit descriptor do not
                // nest. A doubled quote ends one string and starts the next.
                char quote = str[i];
                i++;
                while (i < len && str[i] != quote) {
                    i++;
                }
            } else if (isdigit((unsigned char)str[i])) {
                // The same holds for the characters of a Hollerith constant.
                // A count that reaches `len` runs past the end of the format;
                // stop accumulating there, so that it cannot overflow.
                int64_t hollerith_len = 0;
                while (i < len && isdigit((unsigned char)str[i])) {
                    if (hollerith_len < len) {
                        hollerith_len = hollerith_len * 10 + (str[i] - '0');
                    }
                    i++;
                }
                if (i < len && (str[i] == 'h' || str[i] == 'H')) {
                    if (hollerith_len >= len - i) {
                        i = len;
                    } else {
                        i += (int)hollerith_len;
                    }
                } else {
                    i--;
                }
            } else if (str[i] == '(') {
                nest++;
            } else if (str[i] == ')') {
                nest--;
                if (nest == 0) {
                    break;
                }
            }
        }

        if (nest == 0) {
            // Copy the string without outer parentheses (and drop any trailing
            // characters beyond the matching ')').
            memmove(output, output + 1, len);
            output[i - 1] = '\0';
            return true;
        }
        return false;
    }
}

static char* dtio_call(lfortran_allocator_t* al, char** result,
        int64_t* cursor, int64_t* extent, int64_t* content_end,
        int32_t dtio_unit, int32_t n_dtio, lfortran_dtio_write_fn* dtio_procs,
        int32_t k, void* dtv, const char* iotype, int64_t iotype_len,
        int32_t n_v, int32_t* v_list, bool* failed);

// With `leading_blank`, a blank is written before the first item, so that
// output with no items stays empty. A derived-type item with defined output
// is separated like a non-character item, and its procedure is called with
// iotype "LISTDIRECTED" and an empty v_list to write it. If the procedure
// returns a nonzero iostat, the items after it are not written: the result
// is the record so far, and the error is recorded for the statement that
// writes it (see `dtio_take_error`).
static void default_formatting(lfortran_allocator_t* al, char** result, int64_t *result_size_ptr, struct serialization_info* s_info, int decimal_mode, bool leading_blank,
        int32_t dtio_unit, int32_t n_dtio, lfortran_dtio_write_fn *dtio_procs){
    int64_t result_capacity = 100;
    int64_t result_size = 0;
    int64_t items_start = 0;
    const int default_spacing_len = 1;
    const char* default_spacing = " ";
    ASSERT(default_spacing_len == strlen(default_spacing));
    *result = ALLOCATOR_REALLOC(al, *result, result_capacity + 1 /*Null Character*/ );
    bool prev_is_char = false;
    bool prev_is_logical = false;
    bool prev_is_integer = false;
    // Whether a derived-type item with defined output was written; it is
    // separated from the next item even if its procedure wrote nothing.
    bool dtio_item_written = false;

    while(move_to_next_element(s_info, false)){
        bool curr_is_char = (s_info->current_element_type == CHAR_PTR_TYPE ||
                             s_info->current_element_type == STRING_DESCRIPTOR_TYPE);
        bool curr_is_logical = is_logical_type(s_info->current_element_type);
        bool curr_is_integer = is_integer_type(s_info->current_element_type);
        int64_t size_to_allocate;
        if(curr_is_char &&
            *(char**)s_info->current_arg_info.current_arg != NULL){
            // A kind > 1 character can take up to 4 bytes once encoded as UTF-8.
            size_to_allocate = (s_info->current_arg_info.current_string_len
                                    * (s_info->current_arg_info.current_string_kind > 1 ? 4 : 1)
                                 + default_spacing_len + 1) * sizeof(char);
        } else if ((s_info->current_element_type == FLOAT_128_TYPE ||
                s_info->current_element_type == FLOAT_80_TYPE) &&
                s_info->current_arg_info.is_complex) {
            // Two binary128 values, each at most 45 characters (sign, 36
            // significant digits, decimal point, exponent such as E-4932),
            // plus the parentheses, the comma and a space, all within 2 * 60 + 8.
            size_to_allocate = (2 * 60 + 8 + default_spacing_len) * sizeof(char);
        } else {
            // The widest numeric item is a binary128 value of at most 45
            // characters, so 60 always suffices.
            size_to_allocate = (60 + default_spacing_len) * sizeof(char);
        }
        int64_t old_capacity = result_capacity;
        while(result_capacity <= size_to_allocate + result_size){ // Check if string extension is needed.
            if(result_size + size_to_allocate > result_capacity*2){
                result_capacity = size_to_allocate + result_size ;
            } else {
                result_capacity *=2;
            }
        }
        if(result_capacity != old_capacity){*result = (char*)ALLOCATOR_REALLOC(al, *result, result_capacity + 1);}
        if(leading_blank && result_size == 0){
            // The separator space reserved in `size_to_allocate` is not
            // needed before the first item and holds the blank instead.
            (*result)[result_size] = ' ';
            result_size += 1;
            items_start = 1;
        }
        if((result_size > items_start || dtio_item_written) && !(prev_is_char && curr_is_char)){
            if (prev_is_logical || curr_is_logical) {
                (*result)[result_size] = ' ';
                result_size += 1;
            } else if (prev_is_integer && curr_is_integer) {
                (*result)[result_size] = ' ';
                result_size += 1;
            } else {
                strcpy((*result)+result_size, default_spacing);
                result_size += default_spacing_len;
            }
        }
        if (s_info->current_element_type == DTIO_TYPE) {
            int64_t extent = result_size;
            int64_t content_end = result_size;
            int32_t empty_v_list[1] = {0};
            bool failed = false;
            char* error = dtio_call(al, result, &result_size, &extent,
                &content_end, dtio_unit, n_dtio, dtio_procs,
                s_info->current_dtio_index, s_info->current_arg_info.current_arg,
                "LISTDIRECTED", 12, 0, empty_v_list, &failed);
            // The next item follows the child's output, or the position
            // where the child ended if that is after it. The child output
            // may have reallocated the buffer to its exact size.
            result_size = extent;
            result_capacity = result_size;
            dtio_item_written = true;
            if (failed) {
                (*result_size_ptr) = result_size;
                return;
            }
            if (error != NULL) {
                ALLOCATOR_DEALLOC(al, *result);
                int64_t error_len = (int64_t)strlen(error) + 32;
                *result = (char*)ALLOCATOR_ALLOC(al, error_len * sizeof(char));
                snprintf(*result, error_len, " Runtime Error : %s\n", error);
                internal_free(error);
                // Special indication for error --> "\b" to be handled by `lfortran_print` or `lfortran_file_write`
                (*result)[0] = '\b';
                (*result_size_ptr) = strlen(*result);
                return;
            }
        } else {
            int64_t printed_arg_size = print_into_string(s_info,  (*result) + result_size, decimal_mode);
            result_size += printed_arg_size;
        }
        prev_is_char = curr_is_char;
        prev_is_logical = curr_is_logical;
        prev_is_integer = curr_is_integer;
    }

    (*result_size_ptr) = result_size;
}
static void free_serialization_info(Serialization_Info* s_info){
    internal_free(s_info->array_sizes.ptr);
    internal_free(s_info->string_lengths.ptr);
    free_stack(s_info->array_sizes_stack);
    free_stack(s_info->array_serialiation_start_index);
    free_stack(s_info->array_descriptor_end);
    va_end(*s_info->current_arg_info.args);
}

static inline int64_t get_current_record_start(int64_t result_len, const char* result) {
    int64_t i = result_len - 1;
    while (i >= 0 && result[i] != '\n') {
        i--;
    }
    return i + 1;
}

static inline int64_t get_current_record_column(int64_t result_len, const char* result) {
    return result_len - get_current_record_start(result_len, result) + 1;
}

static inline char* write_to_result_at_pos(lfortran_allocator_t* al,
        char* dest, int64_t* used_len, int64_t pos,
        const char* src, int64_t src_len) {
    int64_t new_end = pos + src_len;
    int64_t cap_len = (*used_len > new_end) ? *used_len : new_end;
    dest = (char*)ALLOCATOR_REALLOC(al, dest, (cap_len + 1) * sizeof(char));
    if (pos > *used_len) {
        memset(dest + *used_len, ' ', pos - *used_len);
    }
    memcpy(dest + pos, src, src_len);
    if (new_end > *used_len) {
        *used_len = new_end;
    }
    dest[*used_len] = '\0';
    return dest;
}

// Writes `count` characters of `kind` bytes each as A or G editing does. With
// a positive `width`, the field has that many characters: a shorter value is
// right-justified, and of a longer one the first characters are written. A
// value of kind > 1 becomes UTF-8, but widths still count characters.
static char* write_character_field(lfortran_allocator_t* al, char* dest,
        int64_t* used_len, int64_t* pos, const char* data, int64_t count,
        int32_t kind, int64_t width) {
    if (width > count) {
        char* blanks = (char*)internal_malloc((size_t)(width - count));
        memset(blanks, ' ', (size_t)(width - count));
        dest = write_to_result_at_pos(al, dest, used_len, *pos, blanks, width - count);
        *pos += width - count;
        internal_free(blanks);
    } else if (width > 0) {
        count = width;
    }
    int64_t n_bytes = count;
    char* encoded = NULL;
    if (kind > 1) {
        encoded = _lfortran_unicode_to_utf8(data, count, kind, &n_bytes);
        data = encoded;
    }
    dest = write_to_result_at_pos(al, dest, used_len, *pos, data, n_bytes);
    *pos += n_bytes;
    internal_free(encoded);
    return dest;
}

/*
    Defined output (DTIO) capture.

    When the formatter reaches a DT edit descriptor it calls the defined
    output procedure of the item (child data transfer). The child writes to
    the unit it was passed; everything it writes there is captured into the
    record the parent formatter is building, at the parent's cursor and with
    the same overwrite semantics as any other edit descriptor. A child never
    ends the parent record: its record terminator is dropped, and a `/` in it
    starts a new record in the parent buffer. The parent statement then
    writes the record, and ends it, as usual.

    The frames form a stack, so a child may itself write derived-type items
    with defined output (nested child data transfer). A write to a unit goes
    to the innermost frame of that unit. An internal file has no unit: its
    child is given a pseudo-unit from a range near INT32_MIN.

    Where the parent continues. The output of a child statement is its
    record up to the last character written, but the statement can end at
    another position: before that end after TL or T, after it after TR or X.
    As in gfortran, a statement ends at its final position but not before
    the end of its last field, so a trailing T or TL that no field follows
    does not move back: a child `(a,tl2)` 'abc' followed by the parent's
    `a` 'Z' gives `abcZ`. The capture writes the whole output at the
    parent's cursor and then moves the parent's cursor to the position
    where the child ended, so the parent's T, TL, TR and next field
    continue from there. The child's output after that position stays in
    the record (`(dt)` alone keeps it).
    As in gfortran, the parent's fields after a child blank-fill the
    positions skipped since the child ended, and since the end of each of
    their own fields, until the record ends (`fill_from` in the formatter):
    a child `(a,tl2,a)` 'abc', 'X' followed by the parent's `tr1,a` 'Z'
    gives `aX Z`.

    The formatter does not know which unit its result is written to (a
    child statement passes it no unit). So the formatter of every statement
    that runs inside a defined output procedure reports where its output
    ended in the innermost frame (`formatted_len`, `formatted_cursor`), and
    the next formatted writer takes the report: the capture uses it if it
    describes an output of the captured length, and otherwise (list-directed
    output, or a write that is not captured) the child ended at the end of
    its output. Each formatter call and each writer clears the report.

    The stack is a global like the unit table, so it is not thread safe.
*/
typedef struct dtio_capture_frame {
    int32_t unit;
    lfortran_allocator_t* al;
    char** result;          // The parent record buffer,
    int64_t* cursor;        // its current position,
    int64_t* extent;        // its end,
    int64_t* content_end;   // and the end of its non-blank content.
    // The length of the output that a statement of the child procedure has
    // just formatted, or -1, and the position where that output ended.
    int64_t formatted_len;
    int64_t formatted_cursor;
} DTIO_Capture_Frame;

static DTIO_Capture_Frame* dtio_capture_stack = NULL;
static int32_t dtio_capture_depth = 0;
static int32_t dtio_capture_capacity = 0;

#ifdef LFORTRAN_INTERNAL_ALLOC_CHECK
// The serial number of the first internal allocation of the outermost
// formatted output statement, set when that statement starts formatting.
static uint64_t dtio_statement_alloc_serial = 0;

// While a defined output procedure runs, returns the serial number from which
// the internal allocations belong to the output statements in progress (the
// outermost parent and its nested children), else UINT64_MAX. The allocation
// check does not report them when the procedure ends the program.
static uint64_t dtio_in_flight_alloc_serial(void) {
    return dtio_capture_depth > 0 ? dtio_statement_alloc_serial : UINT64_MAX;
}
#endif

/*
    Errors of defined output procedures.

    When a child returns a nonzero iostat, the formatter does not write the
    remaining items: its result is the record built so far, and the child's
    iostat and iomsg are recorded here. The statement that writes that record
    takes the error (`dtio_take_error`) before writing. Without iostat=, that
    is error termination with the child's iomsg. With iostat=, the partial
    record is written, the statement's iostat gets the child's value and the
    child's iomsg is kept for `_lfortran_io_take_iomsg`, which the statement
    calls next when it has iomsg=.
*/
enum { DTIO_IOMSG_LEN = 256 };
static int32_t dtio_error_iostat = 0;
static char dtio_error_iomsg[DTIO_IOMSG_LEN];
static int64_t dtio_error_iomsg_len = 0;
static bool dtio_error_iomsg_pending = false;

static void dtio_set_error(int32_t iostat, const char* iomsg, int64_t iomsg_len) {
    while (iomsg_len > 0 && iomsg[iomsg_len - 1] == ' ') iomsg_len--;
    if (iomsg_len > DTIO_IOMSG_LEN) iomsg_len = DTIO_IOMSG_LEN;
    memcpy(dtio_error_iomsg, iomsg, (size_t)iomsg_len);
    dtio_error_iomsg_len = iomsg_len;
    dtio_error_iostat = iostat;
}

// Takes the error recorded while formatting the record that a statement with
// `iostat` (NULL without iostat=) writes, and returns its iostat value, or 0.
static int32_t dtio_take_error(int32_t* iostat) {
    dtio_error_iomsg_pending = false;
    if (dtio_error_iostat == 0) return 0;
    int32_t value = dtio_error_iostat;
    dtio_error_iostat = 0;
    if (iostat == NULL) {
        fflush(stdout);
        if (dtio_error_iomsg_len > 0) {
            fprintf(stderr, "Runtime Error : %.*s\n",
                (int)dtio_error_iomsg_len, dtio_error_iomsg);
        } else {
            fprintf(stderr, "Runtime Error : defined output procedure "
                "returned iostat=%d\n", (int)value);
        }
        error_exit();
    }
    dtio_error_iomsg_pending = dtio_error_iomsg_len > 0;
    return value;
}

// Copies the iomsg of the defined output procedure whose error the last
// formatted WRITE took into that statement's iomsg= variable. A blank child
// iomsg leaves it unchanged.
LFORTRAN_API void _lfortran_io_take_iomsg(char* iomsg, int64_t iomsg_len) {
    if (!dtio_error_iomsg_pending) return;
    dtio_error_iomsg_pending = false;
    if (iomsg == NULL || iomsg_len <= 0) return;
    int64_t len = dtio_error_iomsg_len < iomsg_len ? dtio_error_iomsg_len : iomsg_len;
    memcpy(iomsg, dtio_error_iomsg, (size_t)len);
    memset(iomsg + len, ' ', (size_t)(iomsg_len - len));
}

static DTIO_Capture_Frame* dtio_find_capture_frame(int32_t unit_num) {
    for (int32_t i = dtio_capture_depth - 1; i >= 0; i--) {
        if (dtio_capture_stack[i].unit == unit_num) {
            return &dtio_capture_stack[i];
        }
    }
    return NULL;
}

// Thread-local storage, for the report below and the arena.
#if defined(COMPILE_TO_WASM) || defined(__EMSCRIPTEN__)
#  define LFORTRAN_ARENA_TLS
#elif defined(_MSC_VER)
#  define LFORTRAN_ARENA_TLS __declspec(thread)
#else
#  define LFORTRAN_ARENA_TLS _Thread_local
#endif

// What the most recent `_lcompilers_string_format_fortran` call tells the
// immediately following output call, which consumes it:
// - the trailing blank positions left by positional edit descriptors (nX, TR,
//   T), so non-advancing WRITEs preserve the cursor position without emitting
//   trailing blanks on advancing records (F2018 13.8.1.1);
// - whether the format reached a `$` edit descriptor (an extension), which
//   suppresses the end of the record;
// - where the format ended a record (a slash edit descriptor or format
//   reversion), which a newline character in the data does not do.
static LFORTRAN_ARENA_TLS const char* last_formatted_ptr = NULL;
static LFORTRAN_ARENA_TLS int64_t last_formatted_len = -1;
static LFORTRAN_ARENA_TLS int64_t last_formatted_trailing_spaces = 0;
static LFORTRAN_ARENA_TLS bool last_formatted_keeps_record_open = false;
static LFORTRAN_ARENA_TLS RecordEnds last_formatted_record_ends = {0};

static void add_record_end(RecordEnds* ends, int64_t pos) {
    if (ends->n == ends->capacity) {
        ends->capacity = ends->capacity > 0 ? 2 * ends->capacity : 8;
        ends->pos = (int64_t*)internal_realloc(ends->pos,
            (size_t)ends->capacity * sizeof(int64_t));
    }
    ends->pos[ends->n++] = pos;
}

static void free_record_ends(RecordEnds* ends) {
    internal_free(ends->pos);
    *ends = (RecordEnds){0};
}

// Reports that the formatter of a statement running inside a defined output
// procedure produced an output `len` characters long that ended at
// position `cursor`. With `len` -1, clears the report.
static void dtio_report_formatted(int64_t len, int64_t cursor) {
    if (dtio_capture_depth == 0) return;
    DTIO_Capture_Frame* frame = &dtio_capture_stack[dtio_capture_depth - 1];
    frame->formatted_len = len;
    frame->formatted_cursor = cursor;
}

// Takes over `record_ends`.
static void report_formatted_output(const char* ptr, int64_t len, int64_t end_cursor,
        bool keeps_record_open, RecordEnds record_ends) {
    last_formatted_ptr = ptr;
    last_formatted_len = len;
    last_formatted_trailing_spaces = (end_cursor > len) ? (end_cursor - len) : 0;
    last_formatted_keeps_record_open = keeps_record_open;
    free_record_ends(&last_formatted_record_ends);
    last_formatted_record_ends = record_ends;
    dtio_report_formatted(len, end_cursor);
}

static void reset_formatted_output_report(void) {
    last_formatted_ptr = NULL;
    last_formatted_len = -1;
    last_formatted_trailing_spaces = 0;
    last_formatted_keeps_record_open = false;
    free_record_ends(&last_formatted_record_ends);
}

static void clear_formatted_output_report(void) {
    reset_formatted_output_report();
    dtio_report_formatted(-1, 0);
}

// Takes the report of `report_formatted_output` for the output `ptr`, `len`
// characters long. Returns its trailing blank positions. If `record_ends` is
// not NULL and there is a report, returns the ends of the records, which the
// caller has to free, in `*record_ends`.
static int64_t take_formatted_output_report(const char* ptr, int64_t len,
        bool* keeps_record_open, RecordEnds* record_ends) {
    int64_t spaces = 0;
    *keeps_record_open = false;
    if (last_formatted_ptr == ptr && last_formatted_len == len) {
        spaces = last_formatted_trailing_spaces;
        *keeps_record_open = last_formatted_keeps_record_open;
        if (record_ends) {
            *record_ends = last_formatted_record_ends;
            last_formatted_record_ends = (RecordEnds){0};
        }
    }
    reset_formatted_output_report();
    return spaces;
}

// Takes the report of `dtio_report_formatted` for an output `str_len`
// characters long, and returns the position where that output ended.
static int64_t dtio_take_formatted_cursor(int64_t str_len) {
    if (dtio_capture_depth == 0) return str_len;
    DTIO_Capture_Frame* frame = &dtio_capture_stack[dtio_capture_depth - 1];
    int64_t cursor = frame->formatted_len == str_len ? frame->formatted_cursor : str_len;
    frame->formatted_len = -1;
    return cursor;
}

// Captures the formatted output `str` that a defined output procedure writes
// to `unit_num`. Returns false if no parent statement captures that unit.
static bool dtio_capture_formatted(int32_t unit_num, int32_t* iostat,
        const char* str, int64_t str_len) {
    if (dtio_capture_depth == 0) return false;
    int64_t end_cursor = dtio_take_formatted_cursor(str_len);
    reset_formatted_output_report();
    DTIO_Capture_Frame* frame = dtio_find_capture_frame(unit_num);
    if (frame == NULL) return false;
    if (str_len > 0 && str[0] == '\b') {
        if (iostat == NULL) {
            fprintf(stderr, "%.*s", (int)(str_len - 1), str + 1);
            error_exit();
        }
        *iostat = 11;
        return true;
    }
    int64_t start = *frame->cursor;
    *frame->result = write_to_result_at_pos(frame->al, *frame->result,
        frame->extent, start, str, str_len);
    if (start + str_len > *frame->content_end) {
        *frame->content_end = start + str_len;
    }
    *frame->cursor = start + end_cursor;
    if (*frame->cursor > *frame->extent) {
        // The child moved past its output: those positions are blank, as
        // after TR in the parent.
        *frame->result = write_to_result_at_pos(frame->al, *frame->result,
            frame->extent, *frame->cursor, "", 0);
    }
    if (iostat != NULL) *iostat = 0;
    return true;
}

// Calls defined output procedure `k` for the derived-type item `dtv` with
// `iotype` and `v_list`, and captures what it writes into the parent record
// (`result`, at `cursor`). If the procedure returns a nonzero iostat, records
// the error (`dtio_set_error`) and sets `*failed`. Returns NULL, or the message
// of an error of the call itself, to be freed by the caller.
static char* dtio_call(lfortran_allocator_t* al, char** result,
        int64_t* cursor, int64_t* extent, int64_t* content_end,
        int32_t dtio_unit, int32_t n_dtio, lfortran_dtio_write_fn* dtio_procs,
        int32_t k, void* dtv, const char* iotype, int64_t iotype_len,
        int32_t n_v, int32_t* v_list, bool* failed) {
    if (k < 0 || k >= n_dtio || dtio_procs == NULL || dtio_procs[k] == NULL) {
        char* msg = (char*)internal_malloc(80);
        snprintf(msg, 80, "no defined output procedure for a derived-type item");
        return msg;
    }
    if (dtio_capture_depth == dtio_capture_capacity) {
        dtio_capture_capacity = dtio_capture_capacity == 0 ? 4 : 2 * dtio_capture_capacity;
        dtio_capture_stack = (DTIO_Capture_Frame*)internal_realloc(dtio_capture_stack,
            dtio_capture_capacity * sizeof(DTIO_Capture_Frame));
    }
    int32_t unit = (dtio_unit == INT32_MIN) ? INT32_MIN + 1 + dtio_capture_depth : dtio_unit;
    DTIO_Capture_Frame frame = {unit, al, result, cursor, extent, content_end, -1, 0};
    dtio_capture_stack[dtio_capture_depth++] = frame;

    int32_t iostat = 0;
    char iomsg[256];
    memset(iomsg, ' ', sizeof(iomsg));
    /* The procedure runs inside this I/O statement. A poll in it must
       not abandon the statement; the next poll after it returns will. */
    _lfortran_interrupt_defer_enter();
    dtio_procs[k](dtv, &unit, iotype, &n_v, v_list, &iostat, iomsg,
        iotype_len, (int64_t)sizeof(iomsg));
    _lfortran_interrupt_defer_leave();

    dtio_capture_depth--;
    if (dtio_capture_depth == 0) {
        internal_free(dtio_capture_stack);
        dtio_capture_stack = NULL;
        dtio_capture_capacity = 0;
    }
    if (iostat != 0) {
        dtio_set_error(iostat, iomsg, (int64_t)sizeof(iomsg));
        *failed = true;
    }
    return NULL;
}

// Calls defined output procedure `k` for the derived-type item `dtv`, as the
// DT edit descriptor `descriptor` (`DT`, an optional character literal and an
// optional v-list) requests, and captures what it writes into the parent
// record. Returns as `dtio_call`.
static char* dtio_invoke(lfortran_allocator_t* al, char** result,
        int64_t* cursor, int64_t* extent, int64_t* content_end,
        int32_t dtio_unit, int32_t n_dtio, lfortran_dtio_write_fn* dtio_procs,
        int32_t k, void* dtv, const char* descriptor, bool* failed) {
    // iotype: "DT" followed by the character literal, if any.
    int64_t descriptor_len = (int64_t)strlen(descriptor);
    int64_t pos = 2;
    char* literal = NULL;
    int64_t literal_len = 0;
    if (pos < descriptor_len && (descriptor[pos] == '\'' || descriptor[pos] == '"')) {
        char quote = descriptor[pos];
        int64_t start = pos + 1;
        pos = start;
        while (pos < descriptor_len) {
            if (descriptor[pos] == quote) {
                if (pos + 1 < descriptor_len && descriptor[pos + 1] == quote) {
                    pos += 2;
                    continue;
                }
                break;
            }
            pos++;
        }
        literal = unescape_quoted_literal(descriptor + start, pos - start, quote, &literal_len);
        if (pos < descriptor_len) pos++;
    }
    char* iotype = (char*)internal_malloc(literal_len + 3);
    iotype[0] = 'D';
    iotype[1] = 'T';
    if (literal != NULL) {
        memcpy(iotype + 2, literal, literal_len);
        internal_free(literal);
    }
    iotype[literal_len + 2] = '\0';
    // v_list: the signed integers in parentheses, if any.
    int32_t n_v = 0;
    int32_t* v_list = (int32_t*)internal_malloc(sizeof(int32_t) * (descriptor_len + 1));
    if (pos < descriptor_len && descriptor[pos] == '(') {
        const char* p = descriptor + pos + 1;
        while (*p != '\0' && *p != ')') {
            char* next = NULL;
            long value = strtol(p, &next, 10);
            if (next == p) break;
            v_list[n_v++] = (int32_t)value;
            p = next;
            if (*p == ',') p++;
        }
    }

    char* error = dtio_call(al, result, cursor, extent, content_end,
        dtio_unit, n_dtio, dtio_procs, k, dtv, iotype, literal_len + 2,
        n_v, v_list, failed);
    internal_free(iotype);
    internal_free(v_list);
    return error;
}

// Before a field is written at `pos` of the record `result` (`extent`
// characters): sets `*field_written`, so that the end of the field is
// recorded, and after a defined output child blank-fills the positions from
// `*fill_from` to `pos` (see "Where the parent continues" above). Fills
// nothing if `*fill_from` is -1 (no child in this record).
static inline void dtio_fill_before_field(char* result, int64_t extent,
        int64_t* fill_from, bool* field_written, int64_t pos) {
    *field_written = true;
    if (*fill_from < 0) return;
    int64_t end = pos < extent ? pos : extent;
    if (end > *fill_from) {
        memset(result + *fill_from, ' ', (size_t)(end - *fill_from));
    }
}


// Fast-path formatter for common single-record Fortran WRITE formats
// (e.g. `(T2,A2,1X,3F20.10)`, `(3F20.10)`, `(A,I6,F12.6)`) with default
// rounding/decimal/sign modes and no DTIO. Uses only stack buffers and falls
// back to the general formatter (returning NULL) on any unsupported feature.
static char* try_fast_format_fortran(
    lfortran_allocator_t* al, const char* format, int64_t format_len,
    const char* ser, int64_t *result_size,
    int32_t array_sizes_cnt, int32_t string_lengths_cnt,
    int decimal_mode, int sign_mode, int round_mode,
    int32_t n_dtio, va_list args_in)
{
    if (!format || format_len < 2 || n_dtio != 0) return NULL;
    if (decimal_mode != 0 || sign_mode != 0 || (round_mode != 0 && round_mode != 4)) return NULL;
    if (array_sizes_cnt < 0 || array_sizes_cnt > 16 ||
        string_lengths_cnt < 0 || string_lengths_cnt > 16) return NULL;
    // Check unit 6 sign_mode
    int32_t unit_6_sign_mode = 0;
    get_file_pointer_from_unit(6, NULL, NULL, NULL, NULL, NULL, NULL, NULL,
        &unit_6_sign_mode, NULL, NULL, NULL, NULL);
    if (unit_6_sign_mode == 1) {
        return NULL;
    }

    // Strip leading/trailing whitespace and outer parentheses
    int64_t f_start = 0, f_end = format_len;
    while (f_start < f_end && (format[f_start] == ' ' || format[f_start] == '\t')) f_start++;
    while (f_end > f_start && (format[f_end - 1] == ' ' || format[f_end - 1] == '\t')) f_end--;
    if (f_end - f_start < 2 || format[f_start] != '(' || format[f_end - 1] != ')') return NULL;
    f_start++;
    f_end--;

    va_list args;
    va_copy(args, args_in);

    int64_t arr_sizes[16];
    for (int32_t i = 0; i < array_sizes_cnt; i++) {
        arr_sizes[i] = va_arg(args, int64_t);
    }
    int64_t str_lens[16];
    for (int32_t i = 0; i < string_lengths_cnt; i++) {
        str_lens[i] = va_arg(args, int64_t);
    }

    // Lightweight item reader over `ser`
    const char *sp = ser;
    int32_t arr_idx = 0;
    bool in_arr = false;
    int64_t arr_rem = 0;
    char arr_elem_kind = 0; // 'I', 'R'
    int arr_elem_bytes = 0;
    const char *arr_ptr = NULL;

    // Peek/read next scalar item:
    //   out_kind: 'I' (int64 in out_i), 'R' (double in out_r), 'S' (ptr in out_s, len in out_slen), 0 (EOF), '!' (unsupported)
    #define FAST_READ_ITEM(out_kind, out_i, out_r, out_s, out_slen) do { \
        (out_kind) = 0; \
        while (true) { \
            if (in_arr) { \
                if (arr_rem > 0) { \
                    (out_kind) = arr_elem_kind; \
                    if (arr_elem_kind == 'I') { \
                        if (arr_elem_bytes == 4) { int32_t tmp_i4; memcpy(&tmp_i4, arr_ptr, 4); (out_i) = tmp_i4; } \
                        else { int64_t tmp_i8; memcpy(&tmp_i8, arr_ptr, 8); (out_i) = tmp_i8; } \
                    } else { \
                        if (arr_elem_bytes == 4) { float tmp_r4; memcpy(&tmp_r4, arr_ptr, 4); (out_r) = (double)tmp_r4; } \
                        else { double tmp_r8; memcpy(&tmp_r8, arr_ptr, 8); (out_r) = tmp_r8; } \
                    } \
                    arr_ptr += arr_elem_bytes; \
                    arr_rem--; \
                    if (arr_rem == 0) in_arr = false; \
                    break; \
                } \
                in_arr = false; \
            } \
            while (*sp == ',' || *sp == ' ') sp++; \
            if (*sp == '\0') { (out_kind) = 0; break; } \
            if (*sp == '[') { \
                sp++; \
                if (arr_idx >= array_sizes_cnt) { (out_kind) = '!'; break; } \
                int64_t cnt = arr_sizes[arr_idx++]; \
                if ((*sp == 'I' || *sp == 'R') && (sp[1] == '4' || sp[1] == '8') && sp[2] == ']') { \
                    arr_elem_kind = sp[0]; \
                    arr_elem_bytes = sp[1] - '0'; \
                    sp += 3; \
                    arr_ptr = (const char*)va_arg(args, void*); \
                    if (cnt > 0 && !arr_ptr) { (out_kind) = '!'; break; } \
                    if (cnt <= 0) continue; \
                    in_arr = true; \
                    arr_rem = cnt; \
                    continue; \
                } \
                (out_kind) = '!'; break; \
            } else if (*sp == 'I' && (sp[1] == '4' || sp[1] == '8') && (sp[2] == '\0' || sp[2] == ',')) { \
                int bytes = sp[1] - '0'; sp += 2; \
                void *p = va_arg(args, void*); \
                if (!p) { (out_kind) = '!'; break; } \
                (out_kind) = 'I'; \
                (out_i) = (bytes == 4) ? (int64_t)(*(const int32_t*)p) : (*(const int64_t*)p); \
                break; \
            } else if (*sp == 'R' && (sp[1] == '4' || sp[1] == '8') && (sp[2] == '\0' || sp[2] == ',')) { \
                int bytes = sp[1] - '0'; sp += 2; \
                void *p = va_arg(args, void*); \
                if (!p) { (out_kind) = '!'; break; } \
                (out_kind) = 'R'; \
                (out_r) = (bytes == 4) ? (double)(*(const float*)p) : (*(const double*)p); \
                break; \
            } else if (strncmp(sp, "S-DESC-K1", 9) == 0 && (sp[9] == '\0' || sp[9] == ',' || sp[9] == '-')) { \
                sp += 9; \
                int64_t slen__ = -1; \
                if (*sp == '-') { \
                    sp++; slen__ = 0; \
                    while (*sp >= '0' && *sp <= '9') { slen__ = slen__ * 10 + (*sp - '0'); sp++; } \
                } \
                void *p__ = va_arg(args, void*); \
                if (!p__) { (out_kind) = '!'; break; } \
                const LFortranStringDescriptor *sd__ = (const LFortranStringDescriptor*)p__; \
                (out_kind) = 'S'; \
                (out_s) = sd__->data ? sd__->data : ""; \
                (out_slen) = (slen__ >= 0) ? slen__ : sd__->length; \
                break; \
            } else if (strncmp(sp, "S-CCHAR-K1-", 11) == 0) { \
                sp += 11; \
                int64_t slen__ = 0; \
                while (*sp >= '0' && *sp <= '9') { slen__ = slen__ * 10 + (*sp - '0'); sp++; } \
                void *p__ = va_arg(args, void*); \
                if (!p__) { (out_kind) = '!'; break; } \
                const char *cp__ = *(const char * const *)p__; \
                (out_kind) = 'S'; \
                (out_s) = cp__ ? cp__ : ""; \
                (out_slen) = slen__; \
                break; \
            } else { \
                (out_kind) = '!'; break; \
            } \
        } \
    } while (0)

    #define FAST_BUF_CAP 2048
    char out[FAST_BUF_CAP];
    int64_t cur = 0;
    int64_t extent = 0;
    int64_t content_end = 0;
    int64_t last_field_end = 0;

    #define FAST_WRITE_BYTES(src_ptr, nbytes) do { \
        int64_t nb__ = (nbytes); \
        if (cur + nb__ >= FAST_BUF_CAP) { va_end(args); return NULL; } \
        if (cur > extent) { memset(out + extent, ' ', (size_t)(cur - extent)); } \
        if (nb__ > 0) memcpy(out + cur, (src_ptr), (size_t)nb__); \
        cur += nb__; \
        if (cur > extent) extent = cur; \
        if (cur > content_end) content_end = cur; \
        last_field_end = cur; \
    } while (0)

    #define FAST_WRITE_CH(ch, count) do { \
        int64_t nc__ = (count); \
        if (cur + nc__ >= FAST_BUF_CAP) { va_end(args); return NULL; } \
        if (cur > extent) { memset(out + extent, ' ', (size_t)(cur - extent)); } \
        if (nc__ > 0) memset(out + cur, (ch), (size_t)nc__); \
        cur += nc__; \
        if (cur > extent) extent = cur; \
        if (cur > content_end) content_end = cur; \
        last_field_end = cur; \
    } while (0)

    bool has_pending = false;
    char p_kind = 0;
    int64_t p_i = 0;
    double p_r = 0.0;
    const char *p_s = NULL;
    int64_t p_slen = 0;

    int64_t fp = f_start;
    bool need_comma = false;
    while (fp < f_end) {
        while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
        if (fp >= f_end) break;
        if (need_comma) {
            if (format[fp] != ',') { va_end(args); return NULL; }
            fp++;
            while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
            if (fp >= f_end) { va_end(args); return NULL; }
        }
        need_comma = true;

        // Quoted string literal
        if (format[fp] == '\'' || format[fp] == '"') {
            char q = format[fp++];
            int64_t lit_start = fp;
            while (fp < f_end) {
                if (format[fp] == q) {
                    if (fp + 1 < f_end && format[fp + 1] == q) {
                        // Escaped quote: write chunk including one quote
                        FAST_WRITE_BYTES(format + lit_start, fp - lit_start + 1);
                        fp += 2;
                        lit_start = fp;
                        continue;
                    }
                    break;
                }
                fp++;
            }
            if (fp >= f_end) { va_end(args); return NULL; }
            FAST_WRITE_BYTES(format + lit_start, fp - lit_start);
            fp++;
            continue;
        }

        // Optional repeat count
        int rep = 0;
        bool has_rep = false;
        while (fp < f_end && format[fp] >= '0' && format[fp] <= '9') {
            rep = rep * 10 + (format[fp++] - '0');
            has_rep = true;
            if (rep > 1000) { va_end(args); return NULL; }
        }
        while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
        if (fp >= f_end) { va_end(args); return NULL; }

        char desc = (char)toupper((unsigned char)format[fp]);
        if (desc == '(' || desc == ')' || desc == '/' || desc == ':') {
            va_end(args);
            return NULL;
        }

        if (desc == 'X') {
            fp++;
            int n = has_rep ? rep : 1;
            if (cur + n >= FAST_BUF_CAP) { va_end(args); return NULL; }
            cur += n;
            continue;
        }

        if (desc == 'T') {
            if (has_rep) { va_end(args); return NULL; }
            fp++;
            while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
            if (fp >= f_end || format[fp] < '0' || format[fp] > '9') {
                va_end(args);
                return NULL; // TL/TR or invalid
            }
            int pos = 0;
            while (fp < f_end && format[fp] >= '0' && format[fp] <= '9') {
                pos = pos * 10 + (format[fp++] - '0');
            }
            if (pos < 1 || pos >= FAST_BUF_CAP) { va_end(args); return NULL; }
            cur = pos - 1;
            continue;
        }

        int count = has_rep ? rep : 1;
        if (desc == 'A') {
            fp++;
            int w = 0;
            bool has_w = false;
            while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
            while (fp < f_end && format[fp] >= '0' && format[fp] <= '9') {
                w = w * 10 + (format[fp++] - '0');
                has_w = true;
            }
            for (int r = 0; r < count; r++) {
                char k; int64_t iv = 0; double rv = 0.0; const char *sv = NULL; int64_t slen = 0;
                if (has_pending) { k = p_kind; iv = p_i; rv = p_r; sv = p_s; slen = p_slen; has_pending = false; }
                else { FAST_READ_ITEM(k, iv, rv, sv, slen); }
                if (k == 0) goto fast_done;
                if (k != 'S') { va_end(args); return NULL; }
                if (!has_w) {
                    FAST_WRITE_BYTES(sv, slen);
                } else if (w > slen) {
                    FAST_WRITE_CH(' ', w - slen);
                    FAST_WRITE_BYTES(sv, slen);
                } else {
                    FAST_WRITE_BYTES(sv, w);
                }
            }
            continue;
        }

        if (desc == 'F') {
            fp++;
            int w = 0, d = 0;
            bool has_w = false, has_d = false;
            while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
            while (fp < f_end && format[fp] >= '0' && format[fp] <= '9') {
                w = w * 10 + (format[fp++] - '0');
                has_w = true;
            }
            while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
            if (fp < f_end && format[fp] == '.') {
                fp++;
                while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
                while (fp < f_end && format[fp] >= '0' && format[fp] <= '9') {
                    d = d * 10 + (format[fp++] - '0');
                    has_d = true;
                }
            }
            if (!has_w || !has_d || w <= 0 || w > 128 || d > 64) {
                va_end(args);
                return NULL;
            }
            for (int r = 0; r < count; r++) {
                char k; int64_t iv = 0; double rv = 0.0; const char *sv = NULL; int64_t slen = 0;
                if (has_pending) { k = p_kind; iv = p_i; rv = p_r; sv = p_s; slen = p_slen; has_pending = false; }
                else { FAST_READ_ITEM(k, iv, rv, sv, slen); }
                if (k == 0) goto fast_done;
                if (k != 'R' || !isfinite(rv)) { va_end(args); return NULL; }
                char num_buf[192];
                int n = lf_c_snprintf(num_buf, sizeof(num_buf), "%#.*f", d, rv);
                if (n < 0 || n >= (int)sizeof(num_buf)) { va_end(args); return NULL; }
                if (n > w) {
                    // Check if dropping leading '0' in "0.xxx" / "-0.xxx" fits in w
                    if (d > 0 && n == w + 1 && num_buf[0] == '0' && num_buf[1] == '.') {
                        FAST_WRITE_BYTES(num_buf + 1, w);
                    } else if (d > 0 && n == w + 1 && num_buf[0] == '-' && num_buf[1] == '0' && num_buf[2] == '.') {
                        FAST_WRITE_CH('-', 1);
                        FAST_WRITE_BYTES(num_buf + 2, w - 1);
                    } else {
                        FAST_WRITE_CH('*', w);
                    }
                } else {
                    if (w > n) FAST_WRITE_CH(' ', w - n);
                    FAST_WRITE_BYTES(num_buf, n);
                }
            }
            continue;
        }

        if (desc == 'E') {
            fp++;
            bool is_es = false;
            if (fp < f_end && (format[fp] == 'S' || format[fp] == 's')) {
                is_es = true;
                fp++;
            } else if (fp < f_end && (format[fp] == 'N' || format[fp] == 'n')) {
                va_end(args);
                return NULL;
            }
            int w = 0, d = 0, e_dig = 2;
            bool has_w = false, has_d = false, has_e = false;
            while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
            while (fp < f_end && format[fp] >= '0' && format[fp] <= '9') {
                w = w * 10 + (format[fp++] - '0');
                has_w = true;
            }
            while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
            if (fp < f_end && format[fp] == '.') {
                fp++;
                while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
                while (fp < f_end && format[fp] >= '0' && format[fp] <= '9') {
                    d = d * 10 + (format[fp++] - '0');
                    has_d = true;
                }
            }
            while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
            if (fp < f_end && (format[fp] == 'E' || format[fp] == 'e')) {
                fp++;
                e_dig = 0;
                while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
                while (fp < f_end && format[fp] >= '0' && format[fp] <= '9') {
                    e_dig = e_dig * 10 + (format[fp++] - '0');
                    has_e = true;
                }
                if (!has_e || e_dig < 1 || e_dig > 4) { va_end(args); return NULL; }
            }
            if (!has_w || !has_d || w <= 0 || w > 128 || d > 64 || (!is_es && d == 0)) {
                va_end(args);
                return NULL;
            }
            for (int r = 0; r < count; r++) {
                char k; int64_t iv = 0; double rv = 0.0; const char *sv = NULL; int64_t slen = 0;
                if (has_pending) { k = p_kind; iv = p_i; rv = p_r; sv = p_s; slen = p_slen; has_pending = false; }
                else { FAST_READ_ITEM(k, iv, rv, sv, slen); }
                if (k == 0) goto fast_done;
                if (k != 'R' || !isfinite(rv)) { va_end(args); return NULL; }
                char ebuf[192];
                int prec = is_es ? d : (d - 1);
                int en = lf_c_snprintf(ebuf, sizeof(ebuf), "%#.*e", prec, rv);
                if (en < 0 || en >= (int)sizeof(ebuf)) { va_end(args); return NULL; }
                char *ep = strchr(ebuf, 'e');
                if (!ep) ep = strchr(ebuf, 'E');
                if (!ep) { va_end(args); return NULL; }
                int exp_val = atoi(ep + 1);
                bool neg = (ebuf[0] == '-');
                const char *digs = neg ? (ebuf + 1) : ebuf;
                int mant_len = (int)(ep - digs);
                char mant[160];
                int mlen = 0;
                if (is_es) {
                    if (neg) mant[mlen++] = '-';
                    memcpy(mant + mlen, digs, (size_t)mant_len);
                    mlen += mant_len;
                } else {
                    if (rv == 0.0) exp_val = 0;
                    else exp_val += 1;
                    if (neg) mant[mlen++] = '-';
                    mant[mlen++] = '0';
                    mant[mlen++] = '.';
                    mant[mlen++] = digs[0];
                    if (mant_len > 2) {
                        memcpy(mant + mlen, digs + 2, (size_t)(mant_len - 2));
                        mlen += (mant_len - 2);
                    }
                }
                char exp_str[16];
                int elen = 0;
                int aexp = exp_val < 0 ? -exp_val : exp_val;
                char esign = exp_val < 0 ? '-' : '+';
                bool exp_overflow = false;
                if (!has_e) {
                    if (aexp < 100) {
                        exp_str[elen++] = 'E';
                        exp_str[elen++] = esign;
                        exp_str[elen++] = (char)('0' + (aexp / 10));
                        exp_str[elen++] = (char)('0' + (aexp % 10));
                    } else if (aexp < 1000) {
                        exp_str[elen++] = esign;
                        exp_str[elen++] = (char)('0' + (aexp / 100));
                        exp_str[elen++] = (char)('0' + ((aexp / 10) % 10));
                        exp_str[elen++] = (char)('0' + (aexp % 10));
                    } else {
                        exp_overflow = true;
                    }
                } else {
                    char edigs[12];
                    int nd = 0;
                    int tmp_e = aexp;
                    if (tmp_e == 0) { edigs[nd++] = '0'; }
                    else { while (tmp_e > 0) { edigs[nd++] = (char)('0' + (tmp_e % 10)); tmp_e /= 10; } }
                    if (nd > e_dig) {
                        exp_overflow = true;
                    } else {
                        exp_str[elen++] = 'E';
                        exp_str[elen++] = esign;
                        for (int z = 0; z < e_dig - nd; z++) exp_str[elen++] = '0';
                        for (int z = nd - 1; z >= 0; z--) exp_str[elen++] = edigs[z];
                    }
                }
                int total = mlen + elen;
                if (exp_overflow) {
                    FAST_WRITE_CH('*', w);
                } else if (total > w) {
                    if (!is_es && total == w + 1 && !neg && mant[0] == '0' && mant[1] == '.') {
                        FAST_WRITE_BYTES(mant + 1, mlen - 1);
                        FAST_WRITE_BYTES(exp_str, elen);
                    } else if (!is_es && total == w + 1 && neg && mant[1] == '0' && mant[2] == '.') {
                        FAST_WRITE_CH('-', 1);
                        FAST_WRITE_BYTES(mant + 2, mlen - 2);
                        FAST_WRITE_BYTES(exp_str, elen);
                    } else {
                        FAST_WRITE_CH('*', w);
                    }
                } else {
                    if (w > total) FAST_WRITE_CH(' ', w - total);
                    FAST_WRITE_BYTES(mant, mlen);
                    FAST_WRITE_BYTES(exp_str, elen);
                }
            }
            continue;
        }

        if (desc == 'I') {
            fp++;
            int w = 0, m = -1;
            bool has_w = false;
            while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
            while (fp < f_end && format[fp] >= '0' && format[fp] <= '9') {
                w = w * 10 + (format[fp++] - '0');
                has_w = true;
            }
            while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
            if (fp < f_end && format[fp] == '.') {
                fp++;
                m = 0;
                while (fp < f_end && (format[fp] == ' ' || format[fp] == '\t')) fp++;
                while (fp < f_end && format[fp] >= '0' && format[fp] <= '9') {
                    m = m * 10 + (format[fp++] - '0');
                }
            }
            if (!has_w || w <= 0 || w > 128 || m > 128) {
                va_end(args);
                return NULL;
            }
            for (int r = 0; r < count; r++) {
                char k; int64_t iv = 0; double rv = 0.0; const char *sv = NULL; int64_t slen = 0;
                if (has_pending) { k = p_kind; iv = p_i; rv = p_r; sv = p_s; slen = p_slen; has_pending = false; }
                else { FAST_READ_ITEM(k, iv, rv, sv, slen); }
                if (k == 0) goto fast_done;
                if (k != 'I') { va_end(args); return NULL; }
                char dig_buf[32];
                bool neg = (iv < 0);
                uint64_t uval = neg ? (uint64_t)(-(iv + 1)) + 1ULL : (uint64_t)iv;
                int dlen = 0;
                if (uval == 0) {
                    if (m != 0) dig_buf[dlen++] = '0';
                } else {
                    char rev[32];
                    int rl = 0;
                    while (uval > 0) { rev[rl++] = (char)('0' + (uval % 10)); uval /= 10; }
                    for (int j = rl - 1; j >= 0; j--) dig_buf[dlen++] = rev[j];
                }
                int zpad = (m > dlen) ? (m - dlen) : 0;
                int total = (neg ? 1 : 0) + zpad + dlen;
                if (total > w) {
                    FAST_WRITE_CH('*', w);
                } else {
                    if (w > total) FAST_WRITE_CH(' ', w - total);
                    if (neg) FAST_WRITE_CH('-', 1);
                    if (zpad > 0) FAST_WRITE_CH('0', zpad);
                    FAST_WRITE_BYTES(dig_buf, dlen);
                }
            }
            continue;
        }

        // Unsupported descriptor: fall back to general formatter
        va_end(args);
        return NULL;
    }

    // Check if there are unread data items (format reversion needed)
    if (!has_pending) {
        FAST_READ_ITEM(p_kind, p_i, p_r, p_s, p_slen);
        if (p_kind != 0) {
            va_end(args);
            return NULL;
        }
    }

fast_done:
    va_end(args);
    #undef FAST_READ_ITEM
    #undef FAST_WRITE_BYTES
    #undef FAST_WRITE_CH
    #undef FAST_BUF_CAP
    int64_t end_cursor = cur > last_field_end ? cur : last_field_end;
    int64_t final_len = content_end;
    char* res = (char*)ALLOCATOR_ALLOC(al, (size_t)final_len + 1);
    if (final_len > 0) memcpy(res, out, (size_t)final_len);
    res[final_len] = '\0';
    *result_size = final_len;
    report_formatted_output(res, final_len, end_cursor, false,
        (RecordEnds){.known = true});
    return res;
}

LFORTRAN_API char* _lcompilers_string_format_fortran(lfortran_allocator_t* al, const char* format, int64_t format_len, const char* serialization_string,
    int64_t *result_size, int32_t array_sizes_cnt, int32_t string_lengths_cnt, int decimal_mode, int sign_mode, int round_mode, int32_t leading_blank,
    int32_t dtio_unit, int32_t n_dtio, lfortran_dtio_write_fn *dtio_procs, ...)
{
#ifdef LFORTRAN_INTERNAL_ALLOC_CHECK
    if (dtio_capture_depth == 0) {
        dtio_statement_alloc_serial = internal_alloc_next_serial();
    }
#endif
    clear_formatted_output_report();
    va_list args;
    va_start(args, dtio_procs);
    if (format != NULL && n_dtio == 0) {
        char* fast_res = try_fast_format_fortran(al, format, format_len,
            serialization_string, result_size, array_sizes_cnt,
            string_lengths_cnt, decimal_mode, sign_mode, round_mode,
            n_dtio, args);
        if (fast_res != NULL) {
            va_end(args);
            return fast_res;
        }
    }
    char* result = (char*)ALLOCATOR_ALLOC(al, sizeof(char));
    result[0] = '\0';
    (*result_size) = 0;
    int64_t result_len = 0;     // Current cursor position
    int64_t result_extent = 0;  // Max written position
    // A defined output procedure may end records of its own
    RecordEnds record_ends = {.known = n_dtio == 0};

    // Setup s_info
    struct serialization_info s_info;
    s_info.serialization_string = serialization_string;
    s_info.array_serialiation_start_index = create_stack();
    s_info.array_descriptor_end = create_stack();
    s_info.next_array_descriptor_end = 0;
    s_info.array_sizes_stack = create_stack();
    s_info.current_stop = 0;
    s_info.current_arg_info.args = &args;
    s_info.current_element_type = NONE_TYPE;
    s_info.current_is_string_array_elem = false;
    s_info.current_arg_info.is_complex = false;
    s_info.current_arg_info.current_string_kind = 1;
    s_info.array_sizes.current_index = 0;
    s_info.string_lengths.current_index = 0;
    s_info.just_peeked = false;
    s_info.pending_padding = 0;
    s_info.current_dtio_index = -1;
    s_info.current_dtio_bytes = 0;

    int64_t* array_sizes = (int64_t*) internal_malloc(array_sizes_cnt * sizeof(int64_t));
    for(int i=0; i<array_sizes_cnt; i++){
        array_sizes[i] = va_arg(args, int64_t);
    }
    s_info.array_sizes.ptr = array_sizes;

    int64_t* string_lengths = (int64_t*) internal_malloc(string_lengths_cnt * sizeof(int64_t));
    for(int i=0; i<string_lengths_cnt; i++){
        string_lengths[i] = va_arg(args, int64_t);
    }
    s_info.string_lengths.ptr = string_lengths;

    s_info.current_arg_info.current_arg = va_arg(args, void*);

    if(!s_info.current_arg_info.current_arg && 
        s_info.serialization_string[s_info.current_stop] !='\0')
    {fprintf(stderr,"Internal Error : default formatting error\n");error_exit();}

    if(format == NULL){
        default_formatting(al, &result, result_size, &s_info, decimal_mode, leading_blank != 0,
            dtio_unit, n_dtio, dtio_procs);
        free_serialization_info(&s_info);
        return result;
    }

    int64_t format_values_count = 0,item_start_idx=0;
    char** format_values;
    char* modified_input_string;
    int len = 0;
    char* cleaned_format = remove_spaces_except_quotes((const fchar*)format, format_len, &len);
    if (!cleaned_format) {
        free_serialization_info(&s_info);
        return NULL;
    }
    modified_input_string = (char*)internal_malloc((len+1) * sizeof(char));
    strncpy(modified_input_string, cleaned_format, len);
    modified_input_string[len] = '\0';
    bool has_outer_parens = strip_outer_parenthesis(cleaned_format, len, modified_input_string);
    internal_free(cleaned_format);
    if (!has_outer_parens) {
        ALLOCATOR_DEALLOC(al, result);
        const char *msg = "Error: Invalid or unbalanced parentheses in format string\n";
        int64_t err_len = (int64_t)strlen(msg) + 2;
        result = (char*)ALLOCATOR_ALLOC(al, err_len * sizeof(char));
        snprintf(result, err_len, " %s", msg);
        result[0] = '\b';
        (*result_size) = (int64_t)strlen(result);
        internal_free(modified_input_string);
        va_end(args);
        free_serialization_info(&s_info);
        return result;
    }
    char *parse_error = NULL;
    format_values = parse_fortran_format((const fchar*)modified_input_string, strlen(modified_input_string), &format_values_count, &item_start_idx, &parse_error);
    if (parse_error != NULL) {
        ALLOCATOR_DEALLOC(al, result);
        int64_t err_len = (int64_t)strlen(parse_error) + 4;
        result = (char*)ALLOCATOR_ALLOC(al, err_len * sizeof(char));
        snprintf(result, err_len, " %s\n", parse_error);
        internal_free(parse_error);
        result[0] = '\b';
        (*result_size) = (int64_t)strlen(result);
        internal_free(modified_input_string);
        va_end(args);
        free_serialization_info(&s_info);
        return result;
    }
    /*
    is_SP_specifier = false  --> 'S' OR 'SS'
    is_SP_specifier = true  --> 'SP'
    */
    // Initialize is_SP_specifier based on unit 6's sign mode
    // Unit 6 is stdout, which is what PRINT uses
    int32_t unit_6_sign_mode;
    int32_t unit_6_pad_mode;
    get_file_pointer_from_unit(6, NULL, NULL, NULL, NULL, NULL, NULL, NULL, &unit_6_sign_mode, NULL, NULL, NULL, &unit_6_pad_mode);
    bool is_SP_specifier = (sign_mode == 1 || unit_6_sign_mode == 1);  // 1 = sign='plus'
    int64_t item_start = 0;
    bool array = false;
    bool BreakWhileLoop= false;
    // Initialize rounding mode from the unit's round specifier
    // 0=processor_defined, 1=up, 2=down, 3=zero, 4=nearest, 5=compatible
    char rounding_mode;
    switch (round_mode) {
        case 1: rounding_mode = 'u'; break;  // UP
        case 2: rounding_mode = 'd'; break;  // DOWN
        case 3: rounding_mode = 'z'; break;  // ZERO
        case 4: rounding_mode = 'n'; break;  // NEAREST
        case 5: rounding_mode = 'c'; break;  // COMPATIBLE
        default: rounding_mode = 'n'; break; // PROCESSOR_DEFINED -> nearest
    }
    int scale = 0;
    LeadingZeroMode leading_zero = LEADING_ZERO_PROCESSOR_DEFINED;
    // Track the end of actual content per record (for trailing blank trimming).
    // X edit descriptors advance position but don't produce content, so trailing
    // blanks from X should be trimmed from the output record.
    int64_t content_end = 0;  // end of real content in current record
    // After a defined output child in the current record: the position from
    // which the next field blank-fills, else -1 (see `dtio_fill_before_field`).
    int64_t fill_from = -1;
    // The end of the last field written in the current record.
    int64_t last_field_end = 0;
    bool field_written = false;
    // Whether the format reached a `$` edit descriptor.
    bool keeps_record_open = false;
    while (1) {
        bool consumed_data_item_in_cycle = false;
        bool is_array = false;
        bool array_looping = false;
        // Whether a colon or a data edit descriptor without an item ended
        // the format.
        bool format_ended = false;
        for (int64_t i = item_start; i < format_values_count; i++) {
            char* value;
            if (field_written) {
                // The previous format item wrote a field ending here.
                last_field_end = result_len;
                if (fill_from >= 0 && result_len > fill_from) fill_from = result_len;
                field_written = false;
            }
            if(format_values[i] == NULL) continue;
            value = format_values[i];
            int64_t value_len = strlen(value);
            if (value_len == 0) continue;
            if (isdigit((unsigned char)value[0])) {
                char* p = value;
                while (isdigit((unsigned char)*p)) p++;
                if (tolower((unsigned char)*p) != 'p' &&
                    tolower((unsigned char)*p) != 'h' &&
                    *p != '\0') {
                    int64_t rep = strtoll(value, NULL, 10);
                    if (rep <= 0) {
                        internal_free(format_values[i]);
                        format_values[i] = NULL;
                        continue;
                    }
                    int64_t insert_count = (rep > 1) ? 2 : 1;
                    char** ptr = (char**)internal_realloc(format_values,
                        (format_values_count + insert_count + 1) * sizeof(char*));
                    if (ptr == NULL) {
                        perror("Memory allocation failed.\n");
                        internal_free(format_values);
                    } else {
                        format_values = ptr;
                    }
                    for (int64_t k = format_values_count - 1; k >= i + 1; k--) {
                        format_values[k + insert_count] = format_values[k];
                    }
                    size_t item_len = strlen(p);
                    char* one_copy = (char*)internal_malloc(item_len + 1);
                    memcpy(one_copy, p, item_len + 1);
                    format_values[i + 1] = one_copy;
                    if (rep > 1) {
                        if (rep - 1 == 1) {
                            char* rem_copy = (char*)internal_malloc(item_len + 1);
                            memcpy(rem_copy, p, item_len + 1);
                            format_values[i + 2] = rem_copy;
                        } else {
                            char rep_buf[32];
                            int rep_len = snprintf(rep_buf, sizeof(rep_buf), "%lld", (long long)(rep - 1));
                            char* rem_copy = (char*)internal_malloc((size_t)rep_len + item_len + 1);
                            memcpy(rem_copy, rep_buf, (size_t)rep_len);
                            memcpy(rem_copy + rep_len, p, item_len + 1);
                            format_values[i + 2] = rem_copy;
                        }
                    }
                    format_values_count += insert_count;
                    internal_free(format_values[i]);
                    format_values[i] = NULL;
                    if (i < item_start_idx) {
                        item_start_idx += insert_count;
                    }
                    continue;
                }
            }
            if (value_len >= 2 && value[0] == '(' && value[value_len - 1] == ')') {
                value[value_len - 1] = '\0';
                int64_t new_fmt_val_count = 0;
                value += 1;
                // The reversion point of the nested group is relative to the
                // nested list and must not overwrite the outer one.
                int64_t nested_item_start = 0;
                char *nested_parse_error = NULL;
                char** new_fmt_val = parse_fortran_format((const fchar*)value, value_len - 2, &new_fmt_val_count, &nested_item_start, &nested_parse_error);
                if (nested_parse_error != NULL) {
                    ALLOCATOR_DEALLOC(al, result);
                    int64_t err_len = (int64_t)strlen(nested_parse_error) + 4;
                    result = (char*)ALLOCATOR_ALLOC(al, err_len * sizeof(char));
                    snprintf(result, err_len, " %s\n", nested_parse_error);
                    internal_free(nested_parse_error);
                    result[0] = '\b';
                    result_len = (int64_t)strlen(result);
                    result_extent = result_len;
                    content_end = result_len;
                    BreakWhileLoop = true;
                    break;
                }
                char** ptr = (char**)internal_realloc(format_values, (format_values_count + new_fmt_val_count + 1) * sizeof(char*));
                if (ptr == NULL) {
                    perror("Memory allocation failed.\n");
                    internal_free(format_values);
                } else {
                    format_values = ptr;
                }
                for (int64_t k = format_values_count - 1; k >= i+1; k--) {
                    format_values[k + new_fmt_val_count] = format_values[k];
                }
                for (int64_t k = 0; k < new_fmt_val_count; k++) {
                    format_values[i + 1 + k] = new_fmt_val[k];
                }
                format_values_count = format_values_count + new_fmt_val_count;
                internal_free(format_values[i]);
                format_values[i] = NULL;
                if (i < item_start_idx) {
                    item_start_idx += new_fmt_val_count;
                }
                internal_free(new_fmt_val);
                continue;
            }

            if (value[0] == ':') {
                if (!move_to_next_element(&s_info, true)) {
                    format_ended = true;
                    break;
                }
                continue;
            } else if (value[0] == '$') {
                keeps_record_open = true;
            } else if (value[0] == '/') {
                // Trim trailing blanks from the current record before newline.
                // Also ensure we don't lose content when cursor is behind high-water mark (after TL).
                if (result_len > content_end) {
                    result_len = content_end;
                } else if (result_len < content_end) {
                    result_len = content_end;
                }
                result[result_len] = '\0';
                add_record_end(&record_ends, result_len);
                result = write_to_result_at_pos(al, result, &result_extent, result_len, "\n", 1);
                result_len += 1;
                content_end = result_len;  // reset for next record
                fill_from = -1;
                last_field_end = result_len;
            } else if (value[0] == '*') {
                array = true;
            } else if (scale_factor_length(value) > 0) {
                scale = atoi(value);
            } else if ((value[0] == '\"' && value[strlen(value) - 1] == '\"') ||
                (value[0] == '\'' && value[strlen(value) - 1] == '\'')) {
                // String literal in format
                char quote_char = value[0];
                char* inner_value = substring(value, 1, (int)strlen(value) - 1);
                int64_t val_len = 0;
                char* unescaped_value = unescape_quoted_literal(inner_value, strlen(inner_value), quote_char, &val_len);
                dtio_fill_before_field(result, result_extent, &fill_from, &field_written, result_len);
                result = write_to_result_at_pos(al, result, &result_extent, result_len, unescaped_value, val_len);
                result_len += val_len;
                if (result_len > content_end) content_end = result_len;
                internal_free(inner_value);
                internal_free(unescaped_value);
            } else if (isdigit(value[0])) {
                // Hollerith nHtext: the descriptor letter follows the count;
                // the text after it may itself contain 'h' or 'H'.
                char *hollerith = value;
                while (isdigit(*hollerith)) hollerith++;
                if (tolower(*hollerith) == 'h') {
                    int64_t hollerith_len = (int64_t)strlen(hollerith + 1);
                    dtio_fill_before_field(result, result_extent, &fill_from, &field_written, result_len);
                    result = write_to_result_at_pos(al, result, &result_extent, result_len,
                        hollerith + 1, hollerith_len);
                    result_len += hollerith_len;
                    if (result_len > content_end) content_end = result_len;
                    continue;
                }
            } else if (tolower(value[strlen(value) - 1]) == 'x') {
                // Advance position by 1 without overwriting any existing
                // content. Only grow the buffer (padding with spaces) when
                // the new position is beyond the current extent, so that
                // a subsequent result[result_len] = '\0' or trim read at
                // result[result_len - 1] never accesses memory past the
                // allocation when X is the last descriptor.
                int64_t new_pos = result_len + 1;
                if (new_pos > result_extent) {
                    result = (char*)ALLOCATOR_REALLOC(al, result,
                        (new_pos + 1) * sizeof(char));
                    memset(result + result_extent, ' ',
                        (size_t)(new_pos - result_extent));
                    result_extent = new_pos;
                    result[result_extent] = '\0';
                }
                result_len = new_pos;
            } else if (tolower(value[0]) == 'l' && tolower(value[1]) == 'z') {
                leading_zero = tolower(value[2]) == 'p' ? LEADING_ZERO_PRINT :
                    tolower(value[2]) == 's' ? LEADING_ZERO_SUPPRESS :
                    LEADING_ZERO_PROCESSOR_DEFINED;
            } else if (tolower(value[0]) == 's') {
                is_SP_specifier = ( strlen(value) == 2 /*case 'S' specifier*/ &&
                                    tolower(value[1]) == 'p'); 
            } else if (tolower(value[0]) == 'r') {
                // Rounding mode descriptors (RU, RD, RN, RZ, RC, RP)
                if (strlen(value) >= 2) {
                    char mode = tolower(value[1]);
                    if (mode == 'u') {
                        rounding_mode = 'u';
                    } else if (mode == 'd') {
                        rounding_mode = 'd';
                    } else if (mode == 'n' || mode == 'p') {
                        rounding_mode = 'n';
                    } else if (mode == 'z') {
                        rounding_mode = 'z';
                    } else if (mode == 'c') {
                        rounding_mode = 'c';
                    }
                }
            } else if (tolower(value[0]) == 'd' && strlen(value) == 2 &&
                       (tolower(value[1]) == 'c' || tolower(value[1]) == 'p')) {
                // DC / DP switch the decimal edit mode from this point in the
                // format item sequence until the end of the transfer.
                decimal_mode = (tolower(value[1]) == 'c') ? 1 : 0;
            } else if (tolower(value[0]) == 'b' && strlen(value) == 2 &&
                       (tolower(value[1]) == 'n' || tolower(value[1]) == 'z')) {
            } else if (tolower(value[0]) == 't') {
                if (tolower(value[1]) == 'l') {
                    // handle "TL" format specifier - move position left.
                    // Clamp the backward record-start scan to result_extent so
                    // we never read uninitialized memory past the buffer when
                    // a prior positional advance left result_len > result_extent.
                    int tab_left_pos = atoi(value + 2);
                    if (tab_left_pos > 0) {
                        int64_t search_pos = result_len > result_extent ? result_extent : result_len;
                        int64_t record_start = get_current_record_start(search_pos, result);
                        int64_t current_col = result_len - record_start + 1;
                        int64_t target_col = current_col - tab_left_pos;
                        if (target_col < 1) target_col = 1;
                        result_len = record_start + (target_col - 1);
                    }
                } else if (tolower(value[1]) == 'r') {
                    // handle "TR" format specifier - move cursor right.
                    // Grow the buffer (padding with spaces) so result_extent
                    // stays in sync with result_len; otherwise subsequent
                    // record-start scans may read uninitialized memory.
                    int spaces_needed = atoi(value + 2);
                    if (spaces_needed > 0) {
                        int64_t new_pos = result_len + spaces_needed;
                        if (new_pos > result_extent) {
                            result = (char*)ALLOCATOR_REALLOC(al, result,
                                (new_pos + 1) * sizeof(char));
                            memset(result + result_extent, ' ',
                                (size_t)(new_pos - result_extent));
                            result_extent = new_pos;
                            result[result_extent] = '\0';
                        }
                        result_len = new_pos;
                    }
                } else {
                    int tab_position = atoi(value + 1);
                    int64_t search_pos = result_len > result_extent ? result_extent : result_len;
                    int64_t record_start = get_current_record_start(search_pos, result);
                    int64_t target_len = record_start + (tab_position - 1);
                    if (target_len > result_extent) {
                        result = (char*)ALLOCATOR_REALLOC(al, result,
                            (target_len + 1) * sizeof(char));
                        memset(result + result_extent, ' ',
                            (size_t)(target_len - result_extent));
                        result_extent = target_len;
                        result[result_extent] = '\0';
                    }
                    result_len = target_len;
                }
            } else {
                if (!move_to_next_element(&s_info, false)) {
                    format_ended = true;
                    break;
                }
                consumed_data_item_in_cycle = true;
                bool is_dt_descriptor = tolower(value[0]) == 'd' && tolower(value[1]) == 't';
                if (is_dt_descriptor || s_info.current_element_type == DTIO_TYPE) {
                    char* error = NULL;
                    bool failed = false;
                    if (!is_dt_descriptor) {
                        const char* prefix = "derived-type item with defined output requires the DT edit descriptor, found ";
                        error = (char*)internal_malloc(strlen(prefix) + value_len + 1);
                        sprintf(error, "%s%s", prefix, value);
                    } else if (s_info.current_element_type != DTIO_TYPE) {
                        const char* type;
                        switch (primitive_enum_to_format_specifier(s_info.current_element_type)) {
                            case 'i': type = "INTEGER"; break;
                            case 'f': type = "REAL"; break;
                            case 'l': type = "LOGICAL"; break;
                            case 'a': type = "CHARACTER"; break;
                            default: type = "TYPE(C_PTR)"; break;
                        }
                        const char* prefix = "DT edit descriptor requires a derived-type item with defined output, got an item of type ";
                        error = (char*)internal_malloc(strlen(prefix) + strlen(type) + 1);
                        sprintf(error, "%s%s", prefix, type);
                    } else {
                        dtio_fill_before_field(result, result_extent, &fill_from,
                            &field_written, result_len);
                        error = dtio_invoke(al, &result, &result_len, &result_extent,
                            &content_end, dtio_unit, n_dtio, dtio_procs,
                            s_info.current_dtio_index,
                            s_info.current_arg_info.current_arg, value, &failed);
                        // The parent continues where the child ended.
                        fill_from = result_len;
                        last_field_end = result_len;
                        field_written = false;
                    }
                    if (failed) {
                        // The items after it are not written; the record
                        // so far is the result.
                        BreakWhileLoop = true;
                        break;
                    }
                    if (error != NULL) {
                        ALLOCATOR_DEALLOC(al, result);
                        int64_t error_len = (int64_t)strlen(error) + 32;
                        result = (char*)ALLOCATOR_ALLOC(al, error_len * sizeof(char));
                        snprintf(result, error_len, " Runtime Error : %s\n", error);
                        internal_free(error);
                        // Special indication for error --> "\b" to be handled by `lfortran_print` or `lfortran_file_write`
                        result[0] = '\b';
                        result_len = strlen(result);
                        result_extent = result_len;
                        content_end = result_len;
                        BreakWhileLoop = true;
                        break;
                    }
                    continue;
                }
                if (!is_format_match(
                        tolower(value[0]), s_info.current_element_type)) {
                    char* type; // For better error message.
                    switch (primitive_enum_to_format_specifier(s_info.current_element_type))
                    {
                        case 'i':
                            type = "INTEGER";
                            break;
                        case 'f':
                            type = "REAL";
                            break;
                        case 'l':
                            type = "LOGICAL";
                            break;
                        case 'a':
                            type = "CHARACTER";
                            break;
                    }
                    ALLOCATOR_DEALLOC(al, result);
                    result = (char*)ALLOCATOR_ALLOC(al, 150 * sizeof(char));
                    sprintf(result, " Runtime Error : Got argument of type (%s), while the format specifier is (%c)\n", type, value[0]);
                    // Special indication for error --> "\b" to be handled by `lfortran_print` or `lfortran_file_write`
                    result[0] = '\b';
                    result_len = strlen(result);
                    result_extent = result_len;
                    BreakWhileLoop = true;
                    break;
                }
            
                // All formatting functions uses int64 and fmt_real.
                // We have to cast the pointers to int64 or fmt_real to avoid accessing beyond bounds.
                int64_t integer_val = 0;
                lf_int128 int128_val = lf_i128_zero();
                fmt_real real_val = 0;
                /* real(16) edit descriptors read these bytes. Do not format
                 * them through real_val: that conversion is double. */
                lf_float128 real128_val;
                memset(&real128_val, 0, sizeof(real128_val));
                bool extended = fmt_have_extended &&
                    s_info.current_element_type == FLOAT_80_TYPE;
                char* char_val = NULL;
                bool bool_val = false;
                switch(s_info.current_element_type ){
                    case  INTEGER_128_TYPE:
                        memcpy(int128_val.bytes, s_info.current_arg_info.current_arg, 16);
                        break;
                    case  INTEGER_64_TYPE:
                        integer_val = *(int64_t*)s_info.current_arg_info.current_arg; 
                        break;
                    case  INTEGER_32_TYPE:
                        integer_val = (int64_t)*(int32_t*)s_info.current_arg_info.current_arg; 
                        break;
                    case  INTEGER_16_TYPE:
                        integer_val = (int64_t)*(int16_t*)s_info.current_arg_info.current_arg; 
                        break;
                    case  INTEGER_8_TYPE:
                        integer_val = (int64_t)*(int8_t*)s_info.current_arg_info.current_arg; 
                        break;
                    case  FLOAT_64_TYPE:
                        real_val = *(double*)s_info.current_arg_info.current_arg;
                        break;
                    case  FLOAT_32_TYPE:
                        real_val = *(float*)s_info.current_arg_info.current_arg;
                        break;
                    case FLOAT_128_TYPE: {
                        memcpy(&real128_val, s_info.current_arg_info.current_arg, 16);
                        real_val = _lfortran_f128_to_double(real128_val);
                        break;
                    }
                    case FLOAT_80_TYPE:
                        real_val = load_real10(s_info.current_arg_info.current_arg);
                        break;
                    case CHAR_PTR_TYPE:
                    case STRING_DESCRIPTOR_TYPE:
                        char_val = *(char**)s_info.current_arg_info.current_arg;
                        break;
                    case LOGICAL_8_TYPE:
                    case LOGICAL_16_TYPE:
                    case LOGICAL_32_TYPE:
                    case LOGICAL_64_TYPE:
                        bool_val = logical_value_from_ptr(
                            s_info.current_arg_info.current_arg,
                            s_info.current_element_type);
                        break;
                    default:
                        break;
                }
                dtio_fill_before_field(result, result_extent, &fill_from, &field_written, result_len);
                if (tolower(value[0]) == 'a') {
                    // For numeric values (integer or real) with A editing, transfer
                    // the bytes of the internal representation as a character string
                    // of length equal to the storage size (leftmost bytes if the
                    // field is narrower, right-justified with blanks if wider).
                    if (s_info.current_element_type == INTEGER_8_TYPE ||
                        s_info.current_element_type == INTEGER_16_TYPE ||
                        s_info.current_element_type == INTEGER_32_TYPE ||
                        s_info.current_element_type == INTEGER_64_TYPE ||
                        s_info.current_element_type == INTEGER_128_TYPE ||
                        s_info.current_element_type == FLOAT_32_TYPE ||
                        s_info.current_element_type == FLOAT_64_TYPE ||
                        s_info.current_element_type == FLOAT_80_TYPE ||
                        s_info.current_element_type == FLOAT_128_TYPE) {
                        int64_t len = 1;
                        switch (s_info.current_element_type) {
                            case INTEGER_16_TYPE: len = 2; break;
                            case INTEGER_32_TYPE:
                            case FLOAT_32_TYPE: len = 4; break;
                            case INTEGER_64_TYPE:
                            case FLOAT_64_TYPE: len = 8; break;
                            case FLOAT_80_TYPE: len = REAL10_SIZE; break;
                            case INTEGER_128_TYPE:
                            case FLOAT_128_TYPE: len = 16; break;
                            default: break;
                        }
                        const char* bytes = (const char*)s_info.current_arg_info.current_arg;
                        int64_t width = len;
                        if (strlen(value) > 1) {
                            width = atoi(value + 1);
                            if (width <= 0) width = len;
                        }
                        if (width <= len) {
                            result = write_to_result_at_pos(al, result, &result_extent, result_len, bytes, width);
                        } else {
                            char *field = (char*)internal_malloc((size_t)width);
                            memset(field, ' ', (size_t)(width - len));
                            memcpy(field + (width - len), bytes, (size_t)len);
                            result = write_to_result_at_pos(al, result, &result_extent, result_len, field, width);
                            internal_free(field);
                        }
                        result_len += width;
                        if (result_len > content_end) content_end = result_len;
                        continue;
                    }

                    // Handle if argument is actually logical (allowed in Fortran).
                    if(is_logical_type(s_info.current_element_type)){
                        char* temp_buf = (char*)internal_malloc(1); temp_buf[0] = '\0';
                        handle_logical("l",logical_value_from_ptr(
                            s_info.current_arg_info.current_arg,
                            s_info.current_element_type), &temp_buf);
                        int64_t temp_len = strlen(temp_buf);
                        result = write_to_result_at_pos(al, result, &result_extent, result_len, temp_buf, temp_len);
                        result_len += temp_len;
                        internal_free(temp_buf);
                        if (result_len > content_end) content_end = result_len;
                        continue;
                    }
                    char* arg = *(char**)s_info.current_arg_info.current_arg;
                    if (arg == NULL) continue;
                    int64_t width = 0;
                    if (strlen(value) > 1) {
                        width = atoi(value + 1);
                        if (width <= 0) continue;
                    }
                    result = write_character_field(al, result, &result_extent, &result_len,
                        arg, s_info.current_arg_info.current_string_len,
                        s_info.current_arg_info.current_string_kind, width);
                } else if (tolower(value[0]) == 'i') {
                    // Integer Editing ( I[w[.m]] )
                    char* temp_buf = (char*)internal_malloc(1); temp_buf[0] = '\0';
                    if (s_info.current_element_type == INTEGER_128_TYPE) {
                        handle_integer128(value, int128_val, &temp_buf, is_SP_specifier);
                    } else {
                        handle_integer(value, integer_val, &temp_buf, is_SP_specifier);
                    }
                    int64_t temp_len = strlen(temp_buf);
                    result = write_to_result_at_pos(al, result, &result_extent, result_len, temp_buf, temp_len);
                    result_len += temp_len;
                    internal_free(temp_buf);
                } else if (tolower(value[0]) == 'b') {
                    int width = 0;
                    int min_digit_cnt = 0;
                    if (strlen(value) > 1) {
                        width = atoi(value + 1); // Get width after 'B'
                    }
                    const char *dot = strchr(value + 1, '.'); // Look for '.' after 'b'
                    if (dot != NULL) {
                        min_digit_cnt = atoi(dot + 1); // get digits after '.'
                    }
                    if (s_info.current_element_type == INTEGER_128_TYPE) {
                        char bin_buf[129];
                        int bin_len = lf_i128_to_bin(bin_buf, sizeof(bin_buf), int128_val);
                        int field_len;
                        char *field = binary_field(bin_buf, bin_len, width, min_digit_cnt, &field_len);
                        result = write_to_result_at_pos(al, result, &result_extent, result_len, field, field_len);
                        result_len += field_len;
                        internal_free(field);
                        if (result_len > content_end) content_end = result_len;
                        continue;
                    }
                    int bit_size = 0;
                    uint64_t uval = 0;
                    char fmt_type = primitive_enum_to_format_specifier(s_info.current_element_type);
                    if (fmt_type == 'i') {
                        if (s_info.current_element_type == INTEGER_8_TYPE) {
                            bit_size = 8;
                        } else if (s_info.current_element_type == INTEGER_16_TYPE) {
                            bit_size = 16;
                        } else if (s_info.current_element_type == INTEGER_32_TYPE) {
                            bit_size = 32;
                        } else if (s_info.current_element_type == INTEGER_64_TYPE) {
                            bit_size = 64;
                        }
                        uint64_t mask = (bit_size == 64) ? UINT64_MAX : ((1ULL << bit_size) - 1);
                        uval = ((uint64_t)integer_val) & mask;
                    } else if (fmt_type == 'f') {
                        if (s_info.current_element_type == FLOAT_32_TYPE) {
                            float f = (float)real_val;
                            uint32_t bits;
                            memcpy(&bits, &f, sizeof(float));
                            uval = (uint64_t)bits;
                            bit_size = 32;
                        } else if (s_info.current_element_type == FLOAT_64_TYPE) {
                            double d = (double)real_val;
                            memcpy(&uval, &d, sizeof(double));
                            bit_size = 64;
                        }
                    } else {
                        result = write_to_result_at_pos(al, result, &result_extent, result_len, "<unsupported>", 13);
                        result_len += 13;
                        break;
                    }

                    char binary_str[65]; // max 64 bits + '\0'
                    int idx = 0;
                    bool started = false;

                    for (int bit = bit_size - 1; bit >= 0; bit--) {
                        if ((uval >> bit) & 1) {
                            started = true;
                        }
                        if (started) {
                            binary_str[idx++] = ((uval >> bit) & 1) ? '1' : '0';
                        }
                    }

                    if (idx == 0) {
                        binary_str[idx++] = '0'; // If number is 0
                    }
                    binary_str[idx] = '\0';

                    int field_len;
                    char *field = binary_field(binary_str, idx, width, min_digit_cnt, &field_len);
                    result = write_to_result_at_pos(al, result, &result_extent, result_len, field, field_len);
                    result_len += field_len;
                    internal_free(field);
                } else if (tolower(value[0]) == 'z') {
                    char* temp_buf = (char*)internal_malloc(1); temp_buf[0] = '\0';
                    handle_hexadecimal(value, s_info.current_element_type,
                        s_info.current_arg_info.current_arg, &temp_buf);
                    int64_t temp_len = strlen(temp_buf);
                    result = write_to_result_at_pos(al, result, &result_extent, result_len, temp_buf, temp_len);
                    result_len += temp_len;
                    internal_free(temp_buf);
                } else if (tolower(value[0]) == 'o') {
                    char* temp_buf = (char*)internal_malloc(1); temp_buf[0] = '\0';
                    handle_octal(value, s_info.current_element_type,
                        s_info.current_arg_info.current_arg, &temp_buf);
                    int64_t temp_len = strlen(temp_buf);
                    result = write_to_result_at_pos(al, result, &result_extent, result_len, temp_buf, temp_len);
                    result_len += temp_len;
                    internal_free(temp_buf);
                } else if (tolower(value[0]) == 'g') {
                    int width = 0;
                    int precision = 0;
                    int exp_digits = -1;
                    bool has_dot = false;
                    if (strlen(value) > 1) {
                        width = atoi(value + 1); // Get width after 'g'
                    }
                    const char *dot = strchr(value + 1, '.'); // Look for '.' after 'g'
                    if (dot != NULL) {
                        has_dot = true;
                        precision = atoi(dot + 1); // get digits after '.'
                    }
                    const char *exp_pos = strpbrk(value + 1, "eE");
                    // The width e in Ee; zero (E0) stands for the least width needed
                    int exp_digits_limit = 0;
                    if (exp_pos != NULL) {
                        exp_digits = atoi(exp_pos + 1);
                        exp_digits_limit = exp_digits;
                        if (exp_digits < 1) exp_digits = 1;
                        if (exp_digits > 8) exp_digits = 8;
                    }
                    if (s_info.current_element_type == FLOAT_128_TYPE) {
                        char* temp_buf = (char*)internal_malloc(1); temp_buf[0] = '\0';
                        handle_f128_g(value, real128_val, scale, &temp_buf, is_SP_specifier,
                            rounding_mode, leading_zero);
                        apply_decimal_edit_mode(temp_buf, decimal_mode);
                        int64_t temp_len = strlen(temp_buf);
                        result = write_to_result_at_pos(al, result, &result_extent, result_len, temp_buf, temp_len);
                        result_len += temp_len;
                        internal_free(temp_buf);
                    } else if (s_info.current_element_type == FLOAT_32_TYPE ||
                            s_info.current_element_type == FLOAT_64_TYPE ||
                            s_info.current_element_type == FLOAT_80_TYPE) {
                        // The exponent s of the value rounded to d significant
                        // digits: F editing applies if 0 <= s <= d.
                        int rounded_exp = 0;
                        if (real_val != 0.0 && isfinite(real_val)) {
                            rounded_exp = precision > 0
                                ? fmt_rounded_decimal_exponent(real_val, precision, extended, rounding_mode)
                                : fmt_floor_log10(fmt_fabs(real_val), extended) + 1;
                        }
                        if (leading_zero != LEADING_ZERO_PROCESSOR_DEFINED && has_dot &&
                                isfinite(real_val) && (real_val == 0.0 ||
                                (rounded_exp >= 0 && rounded_exp <= precision))) {
                            // G's fixed form reserves exponent blanks after the F field.
                            int trailing = width > 0 ? g_fixed_form_blanks(value) : 0;
                            char* field = (char*)internal_malloc(1);
                            field[0] = '\0';
                            if (width > 0 && width <= trailing) {
                                for (int j = 0; j < width; j++) field = append_to_string(field, "*");
                                trailing = 0;
                            } else {
                                int k = real_val == 0.0 ? 1 : rounded_exp;
                                int decimals = precision > k ? precision - k : 0;
                                char* number = fmt_fixed_digits(real_val, extended, 0, decimals, rounding_mode);
                                if (leading_zero == LEADING_ZERO_SUPPRESS) suppress_leading_zero(number);
                                const char* sign = signbit(real_val) ? "-" : (is_SP_specifier ? "+" : "");
                                int len = (int)strlen(number) + (int)strlen(sign);
                                int core_width = width > 0 ? width - trailing : len;
                                if (len > core_width) {
                                    for (int j = 0; j < core_width; j++) field = append_to_string(field, "*");
                                } else {
                                    for (int j = len; j < core_width; j++) field = append_to_string(field, " ");
                                    field = append_to_string(field, sign);
                                    field = append_to_string(field, number);
                                }
                                internal_free(number);
                            }
                            if (strchr(field, '*') != NULL) {
                                for (int j = 0; j < trailing; j++) field = append_to_string(field, "*");
                            } else {
                                for (int j = 0; j < trailing; j++) field = append_to_string(field, " ");
                            }
                            apply_decimal_edit_mode(field, decimal_mode);
                            int64_t field_len = strlen(field);
                            result = write_to_result_at_pos(al, result, &result_extent, result_len, field, field_len);
                            result_len += field_len;
                            internal_free(field);
                        } else {
                        // Room for the field, and for the number: d digits, zeros or
                        // digits from the scale factor, sign, point and exponent
                        int digits = precision + abs(scale);
                        size_t text_size = (size_t)(width > digits ? width : digits) + 100;
                        char buffer_stack[256], text_stack[256];
                        char* buffer = get_text_buffer(buffer_stack, sizeof(buffer_stack), text_size);
                        char* text = get_text_buffer(text_stack, sizeof(text_stack), text_size);
                        if (isnan(real_val)) {
                            snprintf(text, text_size, "NaN");
                        } else if (isinf(real_val)) {
                            const char* inf_long = (real_val < 0) ? "-Infinity" : (is_SP_specifier ? "+Infinity" : "Infinity");
                            const char* inf_short = (real_val < 0) ? "-Inf" : (is_SP_specifier ? "+Inf" : "Inf");
                            if (width > 0 && (int)strlen(inf_long) > width) {
                                snprintf(text, text_size, "%s", inf_short);
                            } else {
                                snprintf(text, text_size, "%s", inf_long);
                            }
                        } else if (width == 0 && !has_dot) {
                            if (s_info.current_element_type == FLOAT_32_TYPE) {
                                format_float_fortran(text, (float)real_val);
                            } else if (s_info.current_element_type == FLOAT_64_TYPE) {
                                format_double_fortran(text, (double)real_val);
                            } else {
                                format_long_double_fortran(text, real_val);
                            }
                            if (leading_zero == LEADING_ZERO_SUPPRESS) suppress_leading_zero(text);
                            if (is_SP_specifier && !signbit(real_val) && isfinite(real_val) &&
                                    strlen(text) + 1 < text_size) {
                                memmove(text + 1, text, strlen(text) + 1);
                                text[0] = '+';
                            }
                        } else if (real_val == 0.0 || (rounded_exp >= 0 && rounded_exp <= precision)) {
                            // G format F-mode: use F(w-n).(d-k) followed by n blanks
                            // where n = e+2 (if e specified) or 4, and k is determined
                            // by the range [10^(k-1), 10^k) of the value rounded
                            // to d significant digits.
                            // For zero, the standard defines k=1.
                            int k = 1;
                            if (real_val != 0.0) {
                                k = rounded_exp;
                            }
                            int dec_places = precision - k;
                            if (dec_places < 0) dec_places = 0;
                            char* number = fmt_fixed_digits(real_val, extended, 0, dec_places, rounding_mode);
                            snprintf(text, text_size, "%s%s",
                                signbit(real_val) ? "-" : (is_SP_specifier ? "+" : ""), number);
                            internal_free(number);
                            if (width > 0) {
                                int field_width = width - g_fixed_form_blanks(value);
                                if ((int)strlen(text) > field_width) {
                                    suppress_leading_zero(text);
                                }
                                if ((int)strlen(text) > field_width) {
                                    memset(text, '*', width);
                                    text[width] = '\0';
                                }
                            }
                        } else {
                            int exp = 0;
                            fmt_real abs_val = fmt_fabs(real_val);
                            if (abs_val > 0.0) {
                                exp = fmt_floor_log10(abs_val, extended) + 1;
                            }
                            // Apply Fortran scale factor (kP): shift
                            // mantissa digits and adjust exponent
                            exp -= scale;
                            int adjusted_precision = precision;
                            if (scale > 1 && scale <= precision + 1) {
                                adjusted_precision = precision - scale + 1;
                            }
                            if (adjusted_precision < 0) adjusted_precision = 0;
                            char mantissa_stack[256];
                            char* mantissa = get_text_buffer(mantissa_stack, sizeof(mantissa_stack), text_size);
                            char exponent[16];
                            if (!fmt_g_e_mantissa(mantissa, text_size, real_val,
                                    scale, adjusted_precision, extended, &exp, rounding_mode)) {
                                fmt_real final_val = fmt_mul_pow10(real_val, -exp, extended);
                                fmt_snprintf_f(mantissa, text_size, false, adjusted_precision, final_val, extended);
                            }
                            if (exp_digits > 0) {
                                int exp_width = exp_digits + 1;
                                // Keep width bounded so snprintf target size is provably safe.
                                if (exp_width < 2) exp_width = 2;
                                if (exp_width > 9) exp_width = 9;
                                snprintf(exponent, sizeof(exponent), "E%+0*d", exp_width, exp);
                            } else if (width > 0 && (exp >= 100 || exp <= -100)) {
                                snprintf(exponent, sizeof(exponent), "%+04d", exp);
                            } else if (width > 0) {
                                snprintf(exponent, sizeof(exponent), "E%+03d", exp);
                            } else {
                                snprintf(exponent, sizeof(exponent), "E%+d", exp);
                            }
                            snprintf(text, text_size, "%s%s", mantissa, exponent);
                            free_text_buffer(mantissa, mantissa_stack);
                            if (leading_zero == LEADING_ZERO_SUPPRESS) suppress_leading_zero(text);
                            if (is_SP_specifier && !signbit(real_val) &&
                                    strlen(text) + 1 < text_size) {
                                memmove(text + 1, text, strlen(text) + 1);
                                text[0] = '+';
                            }
                            int max_exp_digits = exp_digits > 0 ? exp_digits_limit : 3;
                            if (width > 0 && max_exp_digits > 0 &&
                                    fmt_exponent_digits(exp) > max_exp_digits) {
                                // The exponent does not fit. Without Ee it has at most
                                // three digits; only a real(10) value can need more.
                                memset(text, '*', width);
                                text[width] = '\0';
                            }
                            // Strip leading zero if result overflows field width
                            // e.g., "0.85734E+08" (11 chars) -> ".85734E+08" (10 chars)
                            if (leading_zero == LEADING_ZERO_PROCESSOR_DEFINED &&
                                    width > 0 && (int)strlen(text) > width) {
                                if (text[0] == '0' && text[1] == '.') {
                                    memmove(text, text + 1, strlen(text));
                                } else if ((text[0] == '-' || text[0] == '+') && text[1] == '0' && text[2] == '.') {
                                    memmove(text + 1, text + 2, strlen(text) - 1);
                                }
                            }
                            if (width > 0 && (int)strlen(text) > width) {
                                memset(text, '*', width);
                                text[width] = '\0';
                            }
                        }
                        int len = (int)strlen(text);
                        int effective_width = width;
                        // For G format F-mode, reduce effective width by n blanks
                        bool is_f_mode = (strchr(text, 'E') == NULL && strchr(text, 'e') == NULL) &&
                            (real_val == 0.0 || (rounded_exp >= 0 && rounded_exp <= precision));
                        if (is_f_mode && width > 0) {
                            int n_blanks = g_fixed_form_blanks(value);
                            if (width > n_blanks) {
                                effective_width = width - n_blanks;
                            }
                        }
                        if (exp_digits > 0 && strchr(text, 'E') == NULL && strchr(text, 'e') == NULL && width > 0) {
                            // For Gw.dEe fixed-style output, reserve the exponent field as
                            // trailing blanks (same visible layout as compilers like gfortran).
                            int core_width = width - g_fixed_form_blanks(value);
                            if (core_width > len) {
                                snprintf(buffer, text_size, "%*s", core_width, text);
                            } else {
                                strcpy(buffer, text);
                            }
                            int cur_len = (int)strlen(buffer);
                            int pad_len = width - cur_len;
                            if (pad_len > 0) {
                                memset(buffer + cur_len, ' ', pad_len);
                                buffer[cur_len + pad_len] = '\0';
                            }
                        } else if (effective_width > len) {
                            snprintf(buffer, text_size, "%*s", effective_width, text);
                        } else {
                            strcpy(buffer, text);
                        }
                        // Pad with trailing blanks to fill full field width
                        // (G format F-mode: number in width-4, then 4 blanks)
                        apply_decimal_edit_mode(buffer, decimal_mode);
                        int64_t buf_len = strlen(buffer);
                        if (width > 0 && buf_len < width) {
                            for (int64_t i = buf_len; i < width; i++) {
                                buffer[i] = ' ';
                            }
                            buffer[width] = '\0';
                            buf_len = width;
                        }
                        result = write_to_result_at_pos(al, result, &result_extent, result_len, buffer, buf_len);
                        result_len += buf_len;
                        free_text_buffer(buffer, buffer_stack);
                        free_text_buffer(text, text_stack);
                        }
                    } else if (s_info.current_element_type == INTEGER_128_TYPE) {
                        char* temp_buf = (char*)internal_malloc(1); temp_buf[0] = '\0';
                        handle_integer128(value, int128_val, &temp_buf, is_SP_specifier);
                        int64_t temp_len = strlen(temp_buf);
                        result = write_to_result_at_pos(al, result, &result_extent, result_len, temp_buf, temp_len);
                        result_len += temp_len;
                        internal_free(temp_buf);
                    } else if (s_info.current_element_type == INTEGER_8_TYPE ||
                               s_info.current_element_type == INTEGER_16_TYPE ||
                               s_info.current_element_type == INTEGER_32_TYPE ||
                               s_info.current_element_type == INTEGER_64_TYPE) {
                        char int_fmt[32];
                        snprintf(int_fmt, sizeof(int_fmt), "I%d", width);
                        char* temp_buf = (char*)internal_malloc(1); temp_buf[0] = '\0';
                        handle_integer(int_fmt, integer_val, &temp_buf, is_SP_specifier);
                        int64_t temp_len = strlen(temp_buf);
                        result = write_to_result_at_pos(al, result, &result_extent, result_len, temp_buf, temp_len);
                        result_len += temp_len;
                        internal_free(temp_buf);
                    } else if (s_info.current_element_type == CHAR_PTR_TYPE ||
                        s_info.current_element_type == STRING_DESCRIPTOR_TYPE) {
                        if (char_val == NULL) continue;
                        result = write_character_field(al, result, &result_extent, &result_len,
                            char_val, s_info.current_arg_info.current_string_len,
                            s_info.current_arg_info.current_string_kind, width);
                    } else if (is_logical_type(s_info.current_element_type)) {
                        result = write_to_result_at_pos(al, result, &result_extent, result_len, bool_val ? "T" : "F", 1);
                        result_len += 1;
                    } else {
                        result = write_to_result_at_pos(al, result, &result_extent, result_len, "<unsupported>", 13);
                        result_len += 13;
                    }
                } else if (tolower(value[0]) == 'd') {
                    // D Editing (D[w[.d]])
                    char* temp_buf = (char*)internal_malloc(1); temp_buf[0] = '\0';
                    if (s_info.current_element_type == FLOAT_128_TYPE) {
                        handle_f128_decimal(value, real128_val, scale, &temp_buf, "D",
                            is_SP_specifier, rounding_mode, leading_zero);
                    } else {
                        handle_decimal(value, real_val, extended, scale, &temp_buf, "D", is_SP_specifier, rounding_mode, leading_zero);
                    }
                    apply_decimal_edit_mode(temp_buf, decimal_mode);
                    int64_t temp_len = strlen(temp_buf);
                    result = write_to_result_at_pos(al, result, &result_extent, result_len, temp_buf, temp_len);
                    result_len += temp_len;
                    internal_free(temp_buf);
                } else if (tolower(value[0]) == 'e') {
                    // check for decimal presence before passing, else leads to segmentation fault
                    // as FORTRAN seeks for E<width>.<number of digits>
                    if (strchr(value, '.') == NULL) {
                        fprintf(stderr, "Error: Invalid format descriptor E - Proper Format is E<width>.<number of digits>\n");
                        fprintf(stderr, "Period required in format specifier\n");
                        error_exit();
                    }
                    // Check if the next character is 'N' for EN format
                    char format_type = tolower(value[1]);
                    char* temp_buf = (char*)internal_malloc(1); temp_buf[0] = '\0';
                    if (s_info.current_element_type == FLOAT_128_TYPE) {
                        if (format_type == 'n') {
                            handle_f128_en(value, real128_val, &temp_buf, "E", is_SP_specifier,
                                rounding_mode);
                        } else {
                            handle_f128_decimal(value, real128_val, scale, &temp_buf, "E",
                                is_SP_specifier, rounding_mode,
                                (format_type == 's' || format_type == 'x') ?
                                    LEADING_ZERO_PROCESSOR_DEFINED : leading_zero);
                        }
                    } else if (format_type == 'n') {
                        handle_en(value, real_val, extended, scale, &temp_buf, "E", is_SP_specifier, rounding_mode);
                    } else {
                        handle_decimal(value, real_val, extended, scale, &temp_buf, "E", is_SP_specifier, rounding_mode,
                            (format_type == 's' || format_type == 'x') ?
                                LEADING_ZERO_PROCESSOR_DEFINED : leading_zero);
                    }
                    apply_decimal_edit_mode(temp_buf, decimal_mode);
                    int64_t temp_len = strlen(temp_buf);
                    result = write_to_result_at_pos(al, result, &result_extent, result_len, temp_buf, temp_len);
                    result_len += temp_len;
                    internal_free(temp_buf);
                } else if (tolower(value[0]) == 'f') {
                    char* temp_buf = (char*)internal_malloc(1); temp_buf[0] = '\0';
                    FloatFormatType float_fmt_type;
                    if (strcmp(value, "f-64") == 0) {
                        float_fmt_type = FLOAT_FORMAT_F64;
                    } else if (strcmp(value, "f-32") == 0) {
                        float_fmt_type = FLOAT_FORMAT_F32;
                    } else {
                        float_fmt_type = FLOAT_FORMAT_CUSTOM;
                    }
                    if (s_info.current_element_type == FLOAT_128_TYPE) {
                        handle_f128_float(value, real128_val, scale, &temp_buf, is_SP_specifier,
                            rounding_mode, leading_zero);
                    } else {
                        handle_float(float_fmt_type, value, real_val, extended, scale, &temp_buf, is_SP_specifier, rounding_mode, leading_zero);
                    }
                    apply_decimal_edit_mode(temp_buf, decimal_mode);
                    int64_t temp_len = strlen(temp_buf);
                    result = write_to_result_at_pos(al, result, &result_extent, result_len, temp_buf, temp_len);
                    result_len += temp_len;
                    internal_free(temp_buf);
                } else if (tolower(value[0]) == 'l') {
                    bool val = logical_value_from_ptr(
                        s_info.current_arg_info.current_arg,
                        s_info.current_element_type);
                    char* temp_buf = (char*)internal_malloc(1); temp_buf[0] = '\0';
                    handle_logical(value, val, &temp_buf);
                    int64_t temp_len = strlen(temp_buf);
                    result = write_to_result_at_pos(al, result, &result_extent, result_len, temp_buf, temp_len);
                    result_len += temp_len;
                    internal_free(temp_buf);
                } else if (strlen(value) != 0) {
                    printf("Printing support is not available for %s format.\n",value);
                }
                if (result_len > content_end) content_end = result_len;
            }
        }
        if(BreakWhileLoop) break;
        if (move_to_next_element(&s_info, true)) {
            if (!consumed_data_item_in_cycle) {
                ALLOCATOR_DEALLOC(al, result);
                result = (char*)ALLOCATOR_ALLOC(al, 128 * sizeof(char));
                sprintf(result, " Runtime Error : data transfer list has more items than format descriptors\n");
                // Special indication for error --> "\b" to be handled by `lfortran_print` or `lfortran_file_write`
                result[0] = '\b';
                result_len = strlen(result);
                result_extent = result_len;
                break;
            }
            if (!array) {
                // Trim trailing blanks from X/T positioning before record separator.
                // Also ensure we don't lose content when cursor is behind high-water mark (after TL).
                if (result_len > content_end) {
                    result_len = content_end;
                } else if (result_len < content_end) {
                    result_len = content_end;
                }
                result[result_len] = '\0';
                add_record_end(&record_ends, result_len);
                result = write_to_result_at_pos(al, result, &result_extent, result_len, "\n", 1);
                result_len += 1;
                content_end = result_len;
                fill_from = -1;
                last_field_end = result_len;
                field_written = false;
            }
            item_start = item_start_idx;
        } else if (array && consumed_data_item_in_cycle && !format_ended) {
            // An unlimited format item is repeated after the last item too,
            // up to its first colon or data edit descriptor (F2018 13.4).
            item_start = item_start_idx;
        } else {
            break;
        }
    }
    internal_free(modified_input_string);
    for (int i = 0;(i<format_values_count);i++) {
            internal_free(format_values[i]);
    }
    va_end(args);
    internal_free(format_values);
    free_serialization_info(&s_info);

    // The statement ends at its final position, but as in gfortran not
    // before the end of its last field: a trailing T or TL that no field
    // follows does not move back.
    if (field_written) last_field_end = result_len;
    int64_t end_cursor = result_len > last_field_end ? result_len : last_field_end;
    // Trim trailing blanks from X/T positioning in the final record.
    // Skip trimming when result is an error message (starts with '\b').
    if (result[0] != '\b' && (result_len > 0 || content_end > 0)) {
        if (result_len > content_end) {
            result_len = content_end;
        } else if (result_len < content_end) {
            // After TL, the cursor may be behind the high-water mark;
            // ensure we output everything up to content_end.
            result_len = content_end;
        }
    }
    result[result_len] = '\0';
    if (result_extent > result_len) result_extent = result_len;

    (*result_size) = result_extent;
    if (result[0] != '\b') {
        report_formatted_output(result, result_extent, end_cursor, keeps_record_open,
            record_ends);
    } else {
        free_record_ends(&record_ends);
    }
    return result;
}

/*
 * Helper: copy a malloc'd buffer into allocator-managed memory and free the original.
 * Used by the compiler codegen for functions like _lcompilers_string_format_fortran
 * which use internal malloc for complex buffer management but whose result needs
 * to be managed by the compiler's allocator.
 */
LFORTRAN_API char* _lfortran_alloc_copy_free(lfortran_allocator_t* al, char* malloc_buf, int64_t size) {
    if (!malloc_buf) return NULL;
    char* new_buf = (char*)ALLOCATOR_ALLOC(al, size);
    memcpy(new_buf, malloc_buf, (size_t)size);
    internal_free(malloc_buf);
    return new_buf;
}

static int runtime_line_num_width(unsigned int line) {
    if (line >= 10000) {
        return 5;
    } else if (line >= 1000) {
        return 4;
    } else if (line >= 100) {
        return 3;
    } else if (line >= 10) {
        return 2;
    }
    return 1;
}

static void runtime_sanitize_line(char *line) {
    char *p = line;
    char *w = line;
    while (*p) {
        if (*p == '\t') {
            *w++ = ' ';
        } else if (*p != '\r') {
            *w++ = *p;
        }
        p++;
    }
    *w = '\0';
    size_t len = strlen(line);
    if (len > 0 && line[len - 1] == '\n') {
        line[len - 1] = '\0';
    }
}

static lfortran_source_provider source_provider;
static void *source_context;

LFORTRAN_API void _lfortran_set_source_provider(lfortran_source_provider provider,
        void *context) {
    source_provider = provider;
    source_context = context;
}

static char* runtime_read_line(const char *filename, unsigned int line_no) {
    size_t length = 0;
    const char *text = source_provider
        ? source_provider(source_context, filename, &length) : NULL;
    if (text) {
        const char *end = text + length;
        for (unsigned int current = 1; current < line_no; current++) {
            const char *newline = memchr(text, '\n', (size_t)(end - text));
            if (!newline) return NULL;
            text = newline + 1;
        }
        const char *newline = memchr(text, '\n', (size_t)(end - text));
        size_t n = newline ? (size_t)(newline - text) : (size_t)(end - text);
        char *line = (char*)internal_malloc(n + 1);
        if (!line) return NULL;
        memcpy(line, text, n);
        line[n] = '\0';
        runtime_sanitize_line(line);
        return line;
    }
    FILE *file = fopen(filename, "r");
    if (!file) {
        return NULL;
    }
    char *line = NULL;
    size_t cap = 0;
    unsigned int current = 1;
    while (lfortran_getline(&line, &cap, file) != -1) {
        if (current == line_no) {
            fclose(file);
            runtime_sanitize_line(line);
            return line;
        }
        current++;
    }
    fclose(file);
    internal_free(line);
    return NULL;
}

static void print_label_span(const Span *span, bool is_primary, 
                              const char *label_msg, bool use_colors) {
    const char *color_reset = use_colors ? "\033[0;0m" : "";
    const char *color_bold_blue = use_colors ? "\033[0;34;1m" : "";
    const char *color_bold_red = use_colors ? "\033[0;31;1m" : "";

    const char *underline_color = is_primary ? color_bold_red : color_bold_blue;
    char underline_char = is_primary ? '^' : '~';

    uint32_t line = span->start_l;
    uint32_t start_col = span->start_c;
    uint32_t end_col = (span->start_l == span->last_l) ? span->last_c : start_col;

    const char *filename = span->source_filename
        ? span->source_filename : "unknown";
    char *line_text = runtime_read_line(filename, span->source_l);
    if (!line_text) {
        return;
    }
 
    int width = runtime_line_num_width(line);

    fprintf(stderr, "%*s%s|%s\n", width + 1, "", color_bold_blue, color_reset);
    fprintf(stderr, "%s%*u |%s %s\n",
            color_bold_blue, width, line, color_reset, line_text);
    fprintf(stderr, "%*s%s|%s ", width + 1, "", color_bold_blue, color_reset);

    if (start_col > 1) {
        fprintf(stderr, "%*s", (int)(start_col - 1), "");
    }

    fprintf(stderr, "%s", underline_color);
    size_t underline_len = (end_col >= start_col) ? (end_col - start_col + 1) : 1;
    for (size_t i = 0; i < underline_len; i++) {
        fputc(underline_char, stderr);
    }

    if (label_msg && label_msg[0] != '\0') {
        fprintf(stderr, " %s", label_msg);
    }
    fprintf(stderr, "%s\n", color_reset);

    internal_free(line_text);
}

typedef struct runtime_error_buffer {
    char *data;
    size_t len;
    size_t cap;
} runtime_error_buffer;

static void runtime_error_buffer_reserve(runtime_error_buffer *buf, size_t extra) {
    if (buf->len + extra + 1 <= buf->cap) {
        return;
    }
    size_t cap = buf->cap > 0 ? buf->cap : 64;
    while (cap < buf->len + extra + 1) {
        cap *= 2;
    }
    char *data = (char*)internal_realloc(buf->data, cap);
    if (!data) {
        fprintf(stderr, "runtime error: out of memory\n");
        error_exit();
    }
    buf->data = data;
    buf->cap = cap;
}

static void runtime_error_buffer_append(runtime_error_buffer *buf,
        const char *str, size_t n) {
    runtime_error_buffer_reserve(buf, n);
    memcpy(buf->data + buf->len, str, n);
    buf->len += n;
    buf->data[buf->len] = '\0';
}

// Appends one conversion `spec` (e.g. "%5d") formatted with its argument.
static void runtime_error_buffer_appendf(runtime_error_buffer *buf,
        const char *spec, ...) {
    va_list args;
    va_start(args, spec);
    va_list args_copy;
    va_copy(args_copy, args);
    int needed = lf_c_vsnprintf(NULL, 0, spec, args_copy);
    va_end(args_copy);
    if (needed > 0) {
        runtime_error_buffer_reserve(buf, (size_t)needed);
        lf_c_vsnprintf(buf->data + buf->len, (size_t)needed + 1, spec, args);
        buf->len += (size_t)needed;
    }
    va_end(args);
}

/*
 * Formats `format` like vsnprintf, but consumes from `*args` only the
 * arguments of its own conversions, so several format strings can share one
 * argument list. The caller frees the result.
 */
static char* runtime_error_format(const char *format, va_list *args) {
    runtime_error_buffer buf = {NULL, 0, 0};
    runtime_error_buffer_reserve(&buf, 0);
    buf.data[0] = '\0';
    const char *p = format ? format : "";
    while (*p) {
        const char *pct = strchr(p, '%');
        if (!pct) {
            runtime_error_buffer_append(&buf, p, strlen(p));
            break;
        }
        runtime_error_buffer_append(&buf, p, (size_t)(pct - p));
        // The compiler emits conversions with standard flags, width,
        // precision and length modifiers; '*' widths are not supported
        const char *length = pct + 1 + strspn(pct + 1, "-+ #0123456789.");
        const char *q = length + strspn(length, "hljztL");
        char spec[32];
        size_t n = (size_t)(q - pct) + 1;
        if (!*q || n >= sizeof(spec)) {
            runtime_error_buffer_append(&buf, pct, strlen(pct));
            break;
        }
        memcpy(spec, pct, n);
        spec[n] = '\0';
        char conversion = *q++;
        bool is_long = length[0] == 'l' && length[1] != 'l';
        bool is_long_long = length[0] == 'l' && length[1] == 'l';
        switch (conversion) {
            case 'd': case 'i': case 'c':
            case 'u': case 'o': case 'x': case 'X':
                if (is_long_long) {
                    runtime_error_buffer_appendf(&buf, spec, va_arg(*args, long long));
                } else if (is_long) {
                    runtime_error_buffer_appendf(&buf, spec, va_arg(*args, long));
                } else if (length[0] == 'j') {
                    runtime_error_buffer_appendf(&buf, spec, va_arg(*args, intmax_t));
                } else if (length[0] == 'z') {
                    runtime_error_buffer_appendf(&buf, spec, va_arg(*args, size_t));
                } else if (length[0] == 't') {
                    runtime_error_buffer_appendf(&buf, spec, va_arg(*args, ptrdiff_t));
                } else {
                    runtime_error_buffer_appendf(&buf, spec, va_arg(*args, int));
                }
                break;
            case 'f': case 'F': case 'e': case 'E':
            case 'g': case 'G': case 'a': case 'A':
                if (length[0] == 'L') {
                    runtime_error_buffer_appendf(&buf, spec, va_arg(*args, long double));
                } else {
                    runtime_error_buffer_appendf(&buf, spec, va_arg(*args, double));
                }
                break;
            case 's':
                runtime_error_buffer_appendf(&buf, spec, va_arg(*args, const char*));
                break;
            case 'p':
                runtime_error_buffer_appendf(&buf, spec, va_arg(*args, void*));
                break;
            case '%':
                runtime_error_buffer_append(&buf, "%", 1);
                break;
            default:
                runtime_error_buffer_append(&buf, pct, (size_t)(q - pct));
                break;
        }
        p = q;
    }
    return buf.data;
}

LFORTRAN_API void _lcompilers_runtime_error_exit(const lfortran_runtime_error_info *info, ...)
{
    va_list args;
    va_start(args, info);
    char *error_msg = runtime_error_format(info->message, &args);
    char **label_msgs = NULL;
    if (info->n_labels > 0) {
        label_msgs = (char**)internal_malloc(info->n_labels * sizeof(char*));
        if (!label_msgs) {
            fprintf(stderr, "runtime error: out of memory\n");
            error_exit();
        }
    }
    for (uint32_t i = 0; i < info->n_labels; i++) {
        label_msgs[i] = runtime_error_format(info->labels[i].message, &args);
    }
    va_end(args);

    bool use_colors = _lfortran_use_runtime_colors;
    const char *color_reset = use_colors ? "\033[0;0m" : "";
    const char *color_bold = use_colors ? "\033[0;1m" : "";
    const char *color_bold_red = use_colors ? "\033[0;31;1m" : "";
    const char *color_bold_blue = use_colors ? "\033[0;34;1m" : "";

    fprintf(stderr, "%sruntime error%s%s: %s%s\n",
            color_bold_red, color_reset, color_bold, error_msg, color_reset);

    const lfortran_runtime_error_label *primary_label = NULL;
    for (uint32_t i = 0; i < info->n_labels; i++) {
        if (info->labels[i].primary) {
            primary_label = &info->labels[i];
            break;
        }
    }

    if (primary_label && primary_label->n_spans > 0) {
        const Span *first_span = &primary_label->spans[0];
        const char *filename = first_span->filename ? first_span->filename : "unknown";

        int width = runtime_line_num_width(first_span->start_l);
        fprintf(stderr, "%*s%s-->%s %s:%u:%u\n",
                width, "", color_bold_blue, color_reset,
                filename, first_span->start_l, first_span->start_c);

        for (uint32_t i = 0; i < info->n_labels; i++) {
            const lfortran_runtime_error_label *label = &info->labels[i];
            for (uint32_t j = 0; j < label->n_spans; j++) {
                // The label message is printed only under its first span
                print_label_span(&label->spans[j], label->primary,
                               j == 0 ? label_msgs[i] : NULL, use_colors);
            }
        }
    }

    fflush(stderr);
    for (uint32_t i = 0; i < info->n_labels; i++) {
        internal_free(label_msgs[i]);
    }
    internal_free(label_msgs);
    internal_free(error_msg);
    error_exit();
}

LFORTRAN_API void _lcompilers_error_exit(void)
{
    error_exit();
}

LFORTRAN_API void _lcompilers_print_error(const char* format, ...)
{
    va_list args;
    va_start(args, format);
    vfprintf(stderr, format, args);
    fflush(stderr);
    va_end(args);
}

LFORTRAN_API void _lfortran_complex_add_32(struct _lfortran_complex_32* a,
        struct _lfortran_complex_32* b, struct _lfortran_complex_32 *result)
{
    result->re = a->re + b->re;
    result->im = a->im + b->im;
}

LFORTRAN_API void _lfortran_complex_add_64(struct _lfortran_complex_64* a,
        struct _lfortran_complex_64* b, struct _lfortran_complex_64 *result)
{
    result->re = a->re + b->re;
    result->im = a->im + b->im;
}

LFORTRAN_API void _lfortran_complex_sub_32(struct _lfortran_complex_32* a,
        struct _lfortran_complex_32* b, struct _lfortran_complex_32 *result)
{
    result->re = a->re - b->re;
    result->im = a->im - b->im;
}

LFORTRAN_API void _lfortran_complex_sub_64(struct _lfortran_complex_64* a,
        struct _lfortran_complex_64* b, struct _lfortran_complex_64 *result)
{
    result->re = a->re - b->re;
    result->im = a->im - b->im;
}

LFORTRAN_API void _lfortran_complex_mul_32(struct _lfortran_complex_32* a,
        struct _lfortran_complex_32* b, struct _lfortran_complex_32 *result)
{
    float p = a->re, q = a->im;
    float r = b->re, s = b->im;
    result->re = (p*r - q*s);
    result->im = (p*s + q*r);
}

LFORTRAN_API void _lfortran_complex_mul_64(struct _lfortran_complex_64* a,
        struct _lfortran_complex_64* b, struct _lfortran_complex_64 *result)
{
    double p = a->re, q = a->im;
    double r = b->re, s = b->im;
    result->re = (p*r - q*s);
    result->im = (p*s + q*r);
}

LFORTRAN_API void _lfortran_complex_div_32(struct _lfortran_complex_32* a,
        struct _lfortran_complex_32* b, struct _lfortran_complex_32 *result)
{
    // Use Smith's algorithm for numerical stability
    // This avoids overflow/underflow issues with very large or small numbers
    float p = a->re, q = a->im;
    float r = b->re, s = b->im;
    
    if (fabsf(r) >= fabsf(s)) {
        float ratio = s / r;
        float denom = r + s * ratio;
        result->re = (p + q * ratio) / denom;
        result->im = (q - p * ratio) / denom;
    } else {
        float ratio = r / s;
        float denom = s + r * ratio;
        result->re = (p * ratio + q) / denom;
        result->im = (q * ratio - p) / denom;
    }
}

LFORTRAN_API void _lfortran_complex_div_64(struct _lfortran_complex_64* a,
        struct _lfortran_complex_64* b, struct _lfortran_complex_64 *result)
{
    // Use Smith's algorithm for numerical stability
    // This avoids overflow/underflow issues with very large or small numbers
    double p = a->re, q = a->im;
    double r = b->re, s = b->im;
    
    if (fabs(r) >= fabs(s)) {
        double ratio = s / r;
        double denom = r + s * ratio;
        result->re = (p + q * ratio) / denom;
        result->im = (q - p * ratio) / denom;
    } else {
        double ratio = r / s;
        double denom = s + r * ratio;
        result->re = (p * ratio + q) / denom;
        result->im = (q * ratio - p) / denom;
    }
}

#undef CMPLX
#undef CMPLXF
#undef CMPLXL
#undef _Imaginary_I

#define _Imaginary_I (I)
#define CMPLX(x, y) ((double complex)((double)(x) + _Imaginary_I * (double)(y)))
#define CMPLXF(x, y) ((float complex)((float)(x) + _Imaginary_I * (float)(y)))
#define CMPLXL(x, y) ((long double complex)((long double)(x) + \
                      _Imaginary_I * (long double)(y)))
#define BITS_32 32
#define BITS_64 64

LFORTRAN_API void _lfortran_complex_pow_32(struct _lfortran_complex_32* a,
        struct _lfortran_complex_32* b, struct _lfortran_complex_32 *result)
{
    #ifdef _MSC_VER
        _Fcomplex ca = _FCOMPLEX_(a->re, a->im);
        _Fcomplex cb = _FCOMPLEX_(b->re, b->im);
        _Fcomplex cr = cpowf(ca, cb);
    #else
        float complex ca = CMPLXF(a->re, a->im);
        float complex cb = CMPLXF(b->re, b->im);
        float complex cr = cpowf(ca, cb);
    #endif
        result->re = crealf(cr);
        result->im = cimagf(cr);

}

LFORTRAN_API void _lfortran_complex_pow_64(struct _lfortran_complex_64* a,
        struct _lfortran_complex_64* b, struct _lfortran_complex_64 *result)
{
    #ifdef _MSC_VER
        _Dcomplex ca = _DCOMPLEX_(a->re, a->im);
        _Dcomplex cb = _DCOMPLEX_(b->re, b->im);
        _Dcomplex cr = cpow(ca, cb);
    #else
        double complex ca = CMPLX(a->re, a->im);
        double complex cb = CMPLX(b->re, b->im);
        double complex cr = cpow(ca, cb);
    #endif
        result->re = creal(cr);
        result->im = cimag(cr);

}

// complex**integer by repeated multiplication (binary exponentiation); a
// negative exponent gives 1/z**(-n). The compiler folds constants and unrolls
// constant exponents with the same algorithm, so all give identical results.
LFORTRAN_API void _lfortran_complex_pow_int_32(struct _lfortran_complex_32* a,
        int64_t n, struct _lfortran_complex_32 *result)
{
    struct _lfortran_complex_32 base = *a, res;
    uint64_t u = n < 0 ? 0 - (uint64_t)n : (uint64_t)n;
    if (n == 0) {
        result->re = 1;
        result->im = 0;
        return;
    }
    while ((u & 1) == 0) {
        _lfortran_complex_mul_32(&base, &base, &base);
        u >>= 1;
    }
    res = base;
    u >>= 1;
    while (u != 0) {
        _lfortran_complex_mul_32(&base, &base, &base);
        if (u & 1) {
            _lfortran_complex_mul_32(&res, &base, &res);
        }
        u >>= 1;
    }
    if (n < 0) {
        struct _lfortran_complex_32 one = {1, 0};
        _lfortran_complex_div_32(&one, &res, &res);
    }
    *result = res;
}

LFORTRAN_API void _lfortran_complex_pow_int_64(struct _lfortran_complex_64* a,
        int64_t n, struct _lfortran_complex_64 *result)
{
    struct _lfortran_complex_64 base = *a, res;
    uint64_t u = n < 0 ? 0 - (uint64_t)n : (uint64_t)n;
    if (n == 0) {
        result->re = 1;
        result->im = 0;
        return;
    }
    while ((u & 1) == 0) {
        _lfortran_complex_mul_64(&base, &base, &base);
        u >>= 1;
    }
    res = base;
    u >>= 1;
    while (u != 0) {
        _lfortran_complex_mul_64(&base, &base, &base);
        if (u & 1) {
            _lfortran_complex_mul_64(&res, &base, &res);
        }
        u >>= 1;
    }
    if (n < 0) {
        struct _lfortran_complex_64 one = {1, 0};
        _lfortran_complex_div_64(&one, &res, &res);
    }
    *result = res;
}

// complex(10) -------------------------------------------------------------
//
// A complex(10) value is two real(10) numbers in the memory format that the
// compiler uses for kind 10 (see load_real10). Like complex(16), every routine
// takes and returns it through pointers. The arithmetic is carried out in
// long double.

#ifndef _MSC_VER

struct _lfortran_complex_80 {
    real10_storage_t re, im;
};

static long double complex c80_get(const struct _lfortran_complex_80 *p) {
    return CMPLXL(load_real10(&p->re), load_real10(&p->im));
}

static void c80_put(struct _lfortran_complex_80 *p, long double complex z) {
    store_real10_storage(&p->re, creall(z));
    store_real10_storage(&p->im, cimagl(z));
}

static void c80_put_parts(struct _lfortran_complex_80 *p, long double re,
        long double im) {
    store_real10_storage(&p->re, re);
    store_real10_storage(&p->im, im);
}

// Some C libraries lack C99 long double complex functions: FreeBSD's libm,
// for example, has no ccosl, csinl or ctanl. CMake defines
// LFORTRAN_HAVE_<FUNCTION> for every one that the C library provides. The
// c80_<function> routines below call it then, and otherwise compute the
// result from real long double functions.

static inline long double complex c80_cmplx(long double re, long double im) {
    // Not CMPLXL: its definition above does not keep signed zeros.
    union { long double complex z; long double part[2]; } u;
    u.part[0] = re;
    u.part[1] = im;
    return u.z;
}

static inline long double complex c80_cexp_fallback(long double x,
        long double y) {
    long double e = expl(x);
    if (y == 0) return c80_cmplx(e, y);
    return c80_cmplx(e * cosl(y), e * sinl(y));
}

static inline long double complex c80_clog_fallback(long double x,
        long double y) {
    long double ax = fabsl(x), ay = fabsl(y), h = hypotl(x, y), re;
    if (h > 0.7L && h < 1.4L) {
        // log|z| near |z| = 1, without the cancellation of log(h)
        if (ax < ay) {
            long double t = ax;
            ax = ay;
            ay = t;
        }
        re = 0.5L * log1pl((ax - 1) * (ax + 1) + ay * ay);
    } else {
        re = logl(h);
    }
    return c80_cmplx(re, atan2l(y, x));
}

static inline long double complex c80_csqrt_fallback(long double x,
        long double y) {
    long double t;
    if (x == 0 && y == 0) return c80_cmplx(0, y);
    t = sqrtl(0.5L * fabsl(x) + 0.5L * hypotl(x, y));
    if (x >= 0) return c80_cmplx(t, y / (2 * t));
    return c80_cmplx(fabsl(y) / (2 * t), copysignl(t, y));
}

static inline long double complex c80_csinh_fallback(long double x,
        long double y) {
    return c80_cmplx(sinhl(x) * cosl(y), coshl(x) * sinl(y));
}

static inline long double complex c80_ccosh_fallback(long double x,
        long double y) {
    return c80_cmplx(coshl(x) * cosl(y), sinhl(x) * sinl(y));
}

static inline long double complex c80_ctanh_fallback(long double x,
        long double y) {
    long double t, b, s, rho, d;
    if (fabsl(x) > 0.35L * (LDBL_MANT_DIG + 2)) {
        // tanh(x) rounds to +-1 and the imaginary part
        // sin(2y) / (cosh(2x) + cos(2y)) to 2 sin(2y) exp(-2|x|).
        return c80_cmplx(copysignl(1, x),
            4 * sinl(y) * cosl(y) * expl(-2 * fabsl(x)));
    }
    // Kahan, "Branch cuts for complex elementary functions" (1987)
    t = tanl(y);
    b = 1 + t * t;
    s = sinhl(x);
    rho = sqrtl(1 + s * s);
    d = 1 + b * s * s;
    return c80_cmplx(b * s * rho / d, t / d);
}

// For x, y >= 0, the real parts of asin(x + iy) and acos(x + iy) and the
// imaginary part of asin(x + iy), following Hull, Fairgrieve and Tang,
// "Implementing the complex arcsine and arccosine functions using exception
// handling", ACM TOMS 23 (1997) 299-335, without the rescaling of arguments
// near the limits of the exponent range.
static inline void c80_asin_acos_parts(long double x, long double y,
        long double *asin_re, long double *acos_re, long double *im) {
    long double r = hypotl(x + 1, y), s = hypotl(x - 1, y);
    long double a = 0.5L * (r + s), b = x / a, yy = y * y, am1, d;
    if (a <= 1.5L) {
        if (x < 1) {
            am1 = 0.5L * (yy / (r + (x + 1)) + yy / (s + (1 - x)));
        } else {
            am1 = 0.5L * (yy / (r + (x + 1)) + (s + (x - 1)));
        }
        *im = log1pl(am1 + sqrtl(am1 * (a + 1)));
    } else {
        *im = logl(a + sqrtl((a - 1) * (a + 1)));
    }
    if (b <= 0.6417L) {
        *asin_re = asinl(b);
        *acos_re = acosl(b);
    } else if (x <= 1) {
        d = sqrtl(0.5L * (a + x) * (yy / (r + (x + 1)) + (s + (1 - x))));
        *asin_re = atanl(x / d);
        *acos_re = atanl(d / x);
    } else {
        d = y * sqrtl(0.5L * ((a + x) / (r + (x + 1))
            + (a + x) / (s + (x - 1))));
        *asin_re = atanl(x / d);
        *acos_re = atanl(d / x);
    }
}

static inline long double complex c80_casin_fallback(long double x,
        long double y) {
    long double re, acos_re, im;
    c80_asin_acos_parts(fabsl(x), fabsl(y), &re, &acos_re, &im);
    return c80_cmplx(copysignl(re, x), copysignl(im, y));
}

static inline long double complex c80_cacos_fallback(long double x,
        long double y) {
    long double asin_re, re, im;
    c80_asin_acos_parts(fabsl(x), fabsl(y), &asin_re, &re, &im);
    if (x < 0) re = 3.14159265358979323846264338327950288L - re;
    return c80_cmplx(re, -copysignl(im, y));
}

static inline long double complex c80_catanh_fallback(long double x,
        long double y) {
    long double ax = fabsl(x), ay = fabsl(y);
    long double re = 0.25L * log1pl(4 * ax / ((1 - ax) * (1 - ax) + ay * ay));
    long double im = 0.5L * atan2l(2 * ay, (1 - ax) * (1 + ax) - ay * ay);
    return c80_cmplx(copysignl(re, x), copysignl(im, y));
}

// The trigonometric functions from the hyperbolic ones and the reverse:
// f(x + iy) = -i g(-y + ix) for (f, g) = (sin, sinh), (tan, tanh),
// (asinh, asin), (atan, atanh), and cos(x + iy) = cosh(-y + ix).
static inline long double complex c80_mul_minus_i(long double complex w) {
    return c80_cmplx(cimagl(w), -creall(w));
}

static long double complex c80_csqrt(long double complex z) {
#ifdef LFORTRAN_HAVE_CSQRTL
    return csqrtl(z);
#else
    return c80_csqrt_fallback(creall(z), cimagl(z));
#endif
}

static long double complex c80_cexp(long double complex z) {
#ifdef LFORTRAN_HAVE_CEXPL
    return cexpl(z);
#else
    return c80_cexp_fallback(creall(z), cimagl(z));
#endif
}

static long double complex c80_clog(long double complex z) {
#ifdef LFORTRAN_HAVE_CLOGL
    return clogl(z);
#else
    return c80_clog_fallback(creall(z), cimagl(z));
#endif
}

static long double complex c80_cpow(long double complex a,
        long double complex b) {
#ifdef LFORTRAN_HAVE_CPOWL
    return cpowl(a, b);
#else
    long double br = creall(b), bi = cimagl(b), lr, li;
    long double complex l;
    if (creall(a) == 0 && cimagl(a) == 0) {
        if (br == 0 && bi == 0) return c80_cmplx(1, 0);
        if (br > 0) return c80_cmplx(0, 0);
    }
    l = c80_clog(a);
    lr = creall(l);
    li = cimagl(l);
    return c80_cexp(c80_cmplx(br * lr - bi * li, br * li + bi * lr));
#endif
}

static long double complex c80_csin(long double complex z) {
#ifdef LFORTRAN_HAVE_CSINL
    return csinl(z);
#else
    return c80_mul_minus_i(c80_csinh_fallback(-cimagl(z), creall(z)));
#endif
}

static long double complex c80_ccos(long double complex z) {
#ifdef LFORTRAN_HAVE_CCOSL
    return ccosl(z);
#else
    return c80_ccosh_fallback(-cimagl(z), creall(z));
#endif
}

static long double complex c80_ctan(long double complex z) {
#ifdef LFORTRAN_HAVE_CTANL
    return ctanl(z);
#else
    return c80_mul_minus_i(c80_ctanh_fallback(-cimagl(z), creall(z)));
#endif
}

static long double complex c80_csinh(long double complex z) {
#ifdef LFORTRAN_HAVE_CSINHL
    return csinhl(z);
#else
    return c80_csinh_fallback(creall(z), cimagl(z));
#endif
}

static long double complex c80_ccosh(long double complex z) {
#ifdef LFORTRAN_HAVE_CCOSHL
    return ccoshl(z);
#else
    return c80_ccosh_fallback(creall(z), cimagl(z));
#endif
}

static long double complex c80_ctanh(long double complex z) {
#ifdef LFORTRAN_HAVE_CTANHL
    return ctanhl(z);
#else
    return c80_ctanh_fallback(creall(z), cimagl(z));
#endif
}

static long double complex c80_casin(long double complex z) {
#ifdef LFORTRAN_HAVE_CASINL
    return casinl(z);
#else
    return c80_casin_fallback(creall(z), cimagl(z));
#endif
}

static long double complex c80_cacos(long double complex z) {
#ifdef LFORTRAN_HAVE_CACOSL
    return cacosl(z);
#else
    return c80_cacos_fallback(creall(z), cimagl(z));
#endif
}

static long double complex c80_catan(long double complex z) {
#ifdef LFORTRAN_HAVE_CATANL
    return catanl(z);
#else
    return c80_mul_minus_i(c80_catanh_fallback(-cimagl(z), creall(z)));
#endif
}

static long double complex c80_casinh(long double complex z) {
#ifdef LFORTRAN_HAVE_CASINHL
    return casinhl(z);
#else
    return c80_mul_minus_i(c80_casin_fallback(-cimagl(z), creall(z)));
#endif
}

static long double complex c80_cacosh(long double complex z) {
#ifdef LFORTRAN_HAVE_CACOSHL
    return cacoshl(z);
#else
    // acosh(z) = +-i acos(z), the sign giving a nonnegative real part
    long double complex w = c80_cacos_fallback(creall(z), cimagl(z));
    return c80_cmplx(fabsl(cimagl(w)), copysignl(creall(w), cimagl(z)));
#endif
}

static long double complex c80_catanh(long double complex z) {
#ifdef LFORTRAN_HAVE_CATANHL
    return catanhl(z);
#else
    return c80_catanh_fallback(creall(z), cimagl(z));
#endif
}

LFORTRAN_API void _lfortran_complex_add_80(struct _lfortran_complex_80* a,
        struct _lfortran_complex_80* b, struct _lfortran_complex_80 *result)
{
    long double complex x = c80_get(a), y = c80_get(b);
    c80_put_parts(result, creall(x) + creall(y), cimagl(x) + cimagl(y));
}

LFORTRAN_API void _lfortran_complex_sub_80(struct _lfortran_complex_80* a,
        struct _lfortran_complex_80* b, struct _lfortran_complex_80 *result)
{
    long double complex x = c80_get(a), y = c80_get(b);
    c80_put_parts(result, creall(x) - creall(y), cimagl(x) - cimagl(y));
}

LFORTRAN_API void _lfortran_complex_mul_80(struct _lfortran_complex_80* a,
        struct _lfortran_complex_80* b, struct _lfortran_complex_80 *result)
{
    long double complex x = c80_get(a), y = c80_get(b);
    long double p = creall(x), q = cimagl(x), r = creall(y), s = cimagl(y);
    c80_put_parts(result, p*r - q*s, p*s + q*r);
}

LFORTRAN_API void _lfortran_complex_div_80(struct _lfortran_complex_80* a,
        struct _lfortran_complex_80* b, struct _lfortran_complex_80 *result)
{
    // Smith's algorithm, as for the lower precisions.
    long double complex x = c80_get(a), y = c80_get(b);
    long double p = creall(x), q = cimagl(x), r = creall(y), s = cimagl(y);
    if (fabsl(r) >= fabsl(s)) {
        long double ratio = s / r;
        long double denom = r + s * ratio;
        c80_put_parts(result, (p + q * ratio) / denom, (q - p * ratio) / denom);
    } else {
        long double ratio = r / s;
        long double denom = s + r * ratio;
        c80_put_parts(result, (p * ratio + q) / denom, (q * ratio - p) / denom);
    }
}

LFORTRAN_API void _lfortran_complex_pow_80(struct _lfortran_complex_80* a,
        struct _lfortran_complex_80* b, struct _lfortran_complex_80 *result)
{
    c80_put(result, c80_cpow(c80_get(a), c80_get(b)));
}

// The same algorithm as for the lower precisions.
LFORTRAN_API void _lfortran_complex_pow_int_80(struct _lfortran_complex_80* a,
        int64_t n, struct _lfortran_complex_80 *result)
{
    struct _lfortran_complex_80 base = *a, res;
    uint64_t u = n < 0 ? 0 - (uint64_t)n : (uint64_t)n;
    if (n == 0) {
        c80_put_parts(result, 1, 0);
        return;
    }
    while ((u & 1) == 0) {
        _lfortran_complex_mul_80(&base, &base, &base);
        u >>= 1;
    }
    res = base;
    u >>= 1;
    while (u != 0) {
        _lfortran_complex_mul_80(&base, &base, &base);
        if (u & 1) {
            _lfortran_complex_mul_80(&res, &base, &res);
        }
        u >>= 1;
    }
    if (n < 0) {
        struct _lfortran_complex_80 one;
        c80_put_parts(&one, 1, 0);
        _lfortran_complex_div_80(&one, &res, &res);
    }
    *result = res;
}

LFORTRAN_API void _lfortran_c80_abs(struct _lfortran_complex_80 *x,
        real10_storage_t *result)
{
    long double complex z = c80_get(x);
    store_real10_storage(result, hypotl(creall(z), cimagl(z)));
}

LFORTRAN_API void _lfortran_c80_phase(struct _lfortran_complex_80 *x,
        real10_storage_t *result)
{
    long double complex z = c80_get(x);
    store_real10_storage(result, atan2l(cimagl(z), creall(z)));
}

LFORTRAN_API void _lfortran_c80_sqrt(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_csqrt(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_exp(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_cexp(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_log(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_clog(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_sin(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_csin(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_cos(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_ccos(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_tan(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_ctan(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_sinh(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_csinh(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_cosh(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_ccosh(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_tanh(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_ctanh(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_asin(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_casin(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_acos(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_cacos(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_atan(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_catan(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_asinh(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_casinh(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_acosh(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_cacosh(c80_get(x))); }
LFORTRAN_API void _lfortran_c80_atanh(struct _lfortran_complex_80 *x,
        struct _lfortran_complex_80 *result) { c80_put(result, c80_catanh(c80_get(x))); }

#endif

// complex(16) -------------------------------------------------------------
//
// A complex(16) value is two binary128 numbers. Every routine takes and
// returns it through pointers, so the interface does not depend on how a
// platform passes a pair of binary128 values by value. The arithmetic is
// that of lfortran_complex128.h, with which the compiler also folds
// complex(16) constant expressions, on the soft-float routines of
// lfortran_float128.c.

struct _lfortran_complex_128 {
    lf_float128 re, im;
};

static struct _lfortran_complex_128 c128_make(lf_float128 re, lf_float128 im) {
    struct _lfortran_complex_128 r;
    r.re = re;
    r.im = im;
    return r;
}

static lf_complex128 c128_get(const struct _lfortran_complex_128 *p) {
    return lf_c128_make(p->re, p->im);
}

static void c128_put(struct _lfortran_complex_128 *p, lf_complex128 z) {
    *p = c128_make(z.re, z.im);
}

LFORTRAN_API void _lfortran_complex_add_128(struct _lfortran_complex_128* a,
        struct _lfortran_complex_128* b, struct _lfortran_complex_128 *result)
{
    c128_put(result, lf_c128_add(c128_get(a), c128_get(b)));
}

LFORTRAN_API void _lfortran_complex_sub_128(struct _lfortran_complex_128* a,
        struct _lfortran_complex_128* b, struct _lfortran_complex_128 *result)
{
    c128_put(result, lf_c128_sub(c128_get(a), c128_get(b)));
}

LFORTRAN_API void _lfortran_complex_mul_128(struct _lfortran_complex_128* a,
        struct _lfortran_complex_128* b, struct _lfortran_complex_128 *result)
{
    c128_put(result, lf_c128_mul(c128_get(a), c128_get(b)));
}

LFORTRAN_API void _lfortran_complex_div_128(struct _lfortran_complex_128* a,
        struct _lfortran_complex_128* b, struct _lfortran_complex_128 *result)
{
    c128_put(result, lf_c128_div(c128_get(a), c128_get(b)));
}

LFORTRAN_API void _lfortran_complex_pow_128(struct _lfortran_complex_128* a,
        struct _lfortran_complex_128* b, struct _lfortran_complex_128 *result)
{
    c128_put(result, lf_c128_pow(c128_get(a), c128_get(b)));
}

LFORTRAN_API void _lfortran_complex_pow_int_128(struct _lfortran_complex_128* a,
        int64_t n, struct _lfortran_complex_128 *result)
{
    c128_put(result, lf_c128_pow_int(c128_get(a), n));
}

LFORTRAN_API void _lfortran_c128_abs(struct _lfortran_complex_128 *x,
        lf_float128 *result)
{
    *result = lf_c128_abs(c128_get(x));
}

LFORTRAN_API void _lfortran_c128_phase(struct _lfortran_complex_128 *x,
        lf_float128 *result)
{
    *result = _lfortran_f128_atan2(x->im, x->re);
}

LFORTRAN_API void _lfortran_c128_sqrt(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_sqrt(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_exp(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_exp(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_log(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_log(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_sin(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_sin(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_cos(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_cos(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_tan(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_tan(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_sinh(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_sinh(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_cosh(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_cosh(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_tanh(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_tanh(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_asin(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_asin(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_acos(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_acos(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_atan(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_atan(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_asinh(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_asinh(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_acosh(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_acosh(c128_get(x))); }
LFORTRAN_API void _lfortran_c128_atanh(struct _lfortran_complex_128 *x,
        struct _lfortran_complex_128 *result) { c128_put(result, lf_c128_atanh(c128_get(x))); }

int64_t _lfortran_integer_pow_64(int64_t base, int64_t exponent){ // Binary Exponentiation
    int64_t res = 1;
    int64_t temp = base;
    // I**J, J < 0, is 1/(I**ABS(J)) with integer division, so only 1 and -1 are nonzero.
    if (exponent < 0) {
        if (base == 1) return 1;
        if (base == -1) return (exponent & 1) ? -1 : 1;
        return 0;
    }
    while(exponent){
        if(exponent%2){
            exponent--;
            res *= temp;
        } else {
            temp *= temp;
            exponent/=2;
        }
    }
    return res;
}

// sqrt ------------------------------------------------------------------------

LFORTRAN_API float_complex_t _lfortran_csqrt(float_complex_t x)
{
    return csqrtf(x);
}

LFORTRAN_API double_complex_t _lfortran_zsqrt(double_complex_t x)
{
    return csqrt(x);
}

// aimag -----------------------------------------------------------------------

LFORTRAN_API void _lfortran_complex_aimag_32(struct _lfortran_complex_32 *x, float *res)
{
    *res = x->im;
}

LFORTRAN_API void _lfortran_complex_aimag_64(struct _lfortran_complex_64 *x, double *res)
{
    *res = x->im;
}

// exp -------------------------------------------------------------------------

LFORTRAN_API float _lfortran_sexp(float x)
{
    return expf(x);
}

LFORTRAN_API double _lfortran_dexp(double x)
{
    return exp(x);
}

LFORTRAN_API float_complex_t _lfortran_cexp(float_complex_t x)
{
    return cexpf(x);
}

LFORTRAN_API double_complex_t _lfortran_zexp(double_complex_t x)
{
    return cexp(x);
}

// log -------------------------------------------------------------------------

LFORTRAN_API float _lfortran_slog(float x)
{
    return logf(x);
}

LFORTRAN_API double _lfortran_dlog(double x)
{
    return log(x);
}

LFORTRAN_API int32_t _lfortran_sis_nan(float x) {
    return isnan(x);
}

LFORTRAN_API int32_t _lfortran_dis_nan(double x) {
    return isnan(x);
}

/*
 * Fortran EXPONENT for an x87 binary80 value (kind 10 where that kind is
 * x86_fp80). Little-endian memory: 64-bit significand, then a 16-bit word
 * whose low 15 bits are the biased exponent (bias 16383). The Fortran
 * exponent of a normal number is that field minus 16382. The low 32 and
 * 64 bits are the significand, so the binary32 and binary64 formulas do
 * not apply. A zero returns 0. An all-ones exponent (infinity or NaN)
 * returns HUGE(0). A subnormal uses the true position of its leading bit,
 * matching gfortran (tiny/2 is -16382, not emin for every subnormal).
 */
LFORTRAN_API int32_t _lfortran_exponent_f80(const void *x)
{
    const unsigned char *bytes = (const unsigned char *) x;
    uint64_t significand;
    uint32_t exponent_bits;
    int bit;

    significand = (uint64_t) bytes[0]
        | ((uint64_t) bytes[1] << 8)
        | ((uint64_t) bytes[2] << 16)
        | ((uint64_t) bytes[3] << 24)
        | ((uint64_t) bytes[4] << 32)
        | ((uint64_t) bytes[5] << 40)
        | ((uint64_t) bytes[6] << 48)
        | ((uint64_t) bytes[7] << 56);
    exponent_bits = ((uint32_t) bytes[8] | ((uint32_t) bytes[9] << 8)) & 0x7fffu;
    if (exponent_bits == 0x7fffu) {
        return 2147483647;
    }
    if (exponent_bits != 0) {
        return (int32_t) exponent_bits - 16382;
    }
    if (significand == 0) {
        return 0;
    }
    bit = 0;
    while ((significand >> 1) != 0) {
        significand >>= 1;
        bit++;
    }
    return bit - 16444;
}

// Fortran model intrinsics of binary128 (kind 16) values. All of them take
// the argument by reference and return through `result`.

static int f128_biased_exponent(lf_float128 v)
{
    return (((int) v.bytes[15] & 0x7f) << 8) | (int) v.bytes[14];
}

// Split a finite, non-zero v as f * 2**e with 0.5 <= |f| < 1.
static void f128_frexp(lf_float128 v, lf_float128 *f, int *e)
{
    int biased = f128_biased_exponent(v);
    int extra = 0;
    if (biased == 0) {
        v = f128_scale(v, 112);
        biased = f128_biased_exponent(v);
        extra = 112;
    }
    *e = biased - 16382 - extra;
    *f = f128_scale(v, -(*e + extra));
}

static int f128_is_finite_nonzero(lf_float128 v)
{
    return f128_biased_exponent(v) != 0x7fff && !f128_is_zero(v);
}

LFORTRAN_API void _lfortran_exponent_f128(const lf_float128 *x, int32_t *result)
{
    lf_float128 f;
    int e;
    if (f128_biased_exponent(*x) == 0x7fff) {
        *result = 2147483647;
    } else if (f128_is_zero(*x)) {
        *result = 0;
    } else {
        f128_frexp(*x, &f, &e);
        *result = e;
    }
}

LFORTRAN_API void _lfortran_fraction_f128(const lf_float128 *x, lf_float128 *result)
{
    int e;
    if (f128_is_finite_nonzero(*x)) {
        f128_frexp(*x, result, &e);
    } else {
        *result = *x;
    }
}

LFORTRAN_API void _lfortran_set_exponent_f128(const lf_float128 *x,
        const int64_t *i, lf_float128 *result)
{
    lf_float128 f;
    int e;
    if (f128_is_finite_nonzero(*x)) {
        f128_frexp(*x, &f, &e);
        // 2**40000 overflows and 2**-40000 underflows to zero anyway
        int32_t n = *i > 40000 ? 40000 : (*i < -40000 ? -40000 : (int32_t) *i);
        *result = f128_scale(f, n);
    } else {
        *result = *x;
    }
}

LFORTRAN_API void _lfortran_rrspacing_f128(const lf_float128 *x, lf_float128 *result)
{
    lf_float128 f;
    int e;
    if (f128_is_finite_nonzero(*x)) {
        f128_frexp(*x, &f, &e);
        *result = f128_scale(_lfortran_f128_abs(f), 113);
    } else {
        *result = _lfortran_f128_abs(*x);
    }
}

LFORTRAN_API void _lfortran_spacing_f128(const lf_float128 *x, lf_float128 *result)
{
    lf_float128 f;
    int e = -16269;
    if (f128_biased_exponent(*x) == 0x7fff) {
        *result = *x;
        return;
    }
    if (!f128_is_zero(*x)) {
        f128_frexp(*x, &f, &e);
    }
    // tiny(x) = 2**(-16382) is the result when 2**(e - 113) is not normal
    e -= 113;
    *result = f128_scale(f128_one(), e < -16382 ? -16382 : e);
}

LFORTRAN_API void _lfortran_nearest_f128(const lf_float128 *x,
        const lf_float128 *s, lf_float128 *result)
{
    lf_float128 r = *x;
    int i;
    int up = !_lfortran_f128_signbit(*s);
    int negative = (x->bytes[15] & 0x80) != 0;
    if (_lfortran_f128_isnan(*x) || f128_is_zero(*s) ||
            (_lfortran_f128_isinf(*x) && up != negative)) {
        *result = *x;
        return;
    }
    if (f128_is_zero(*x)) {
        memset(r.bytes, 0, sizeof(r.bytes));
        r.bytes[0] = 1;
        r.bytes[15] = up ? 0 : 0x80;
        *result = r;
        return;
    }
    for (i = 0; i < 16; i++) {
        if (up == negative) {
            if (r.bytes[i]-- != 0) break;
        } else {
            if (++r.bytes[i] != 0) break;
        }
    }
    *result = r;
}

LFORTRAN_API float_complex_t _lfortran_clog(float_complex_t x)
{
    return clogf(x);
}

LFORTRAN_API double_complex_t _lfortran_zlog(double_complex_t x)
{
    return clog(x);
}

// erf -------------------------------------------------------------------------

LFORTRAN_API float _lfortran_serf(float x)
{
    return erff(x);
}

LFORTRAN_API double _lfortran_derf(double x)
{
    return erf(x);
}

// erfc ------------------------------------------------------------------------

LFORTRAN_API float _lfortran_serfc(float x)
{
    return erfcf(x);
}

LFORTRAN_API double _lfortran_derfc(double x)
{
    return erfc(x);
}

// erfc_scaled -----------------------------------------------------------------

// exp(x**2)*erfc(x), without the overflow of exp(x**2) for large x
LFORTRAN_API double _lfortran_derfc_scaled(double x)
{
    if (x >= 10.0) {
        // The asymptotic series of erfc, with s = 1/(2*x**2):
        //   1/(x*sqrt(pi)) * (1 - s + 1*3*s**2 - 1*3*5*s**3 + ...)
        // The error is below the first omitted term, which is 1e-17 at x = 10.
        const double one_over_sqrt_pi = 0.56418958354775628695;
        double s = 0.5/(x*x);
        double sum = 1.0;
        for (int k = 23; k >= 1; k -= 2) {
            sum = 1.0 - k*s*sum;
        }
        return one_over_sqrt_pi/x*sum;
    }
    // The result overflows below -26.63. The product x*x must not, because
    // its rounding error is computed from it.
    if (x < -27.0) return INFINITY;
    // exp(x**2) = exp(x2 + e) = exp(x2)*(1 + e): the rounding error e of x*x
    // would otherwise be a relative error of the result
    double x2 = x*x;
    double e = fma(x, x, -x2);
    return exp(x2)*(1.0 + e)*erfc(x);
}

LFORTRAN_API float _lfortran_serfc_scaled(float x)
{
    return (float)_lfortran_derfc_scaled(x);
}

// log10 -----------------------------------------------------------------------

LFORTRAN_API float _lfortran_slog10(float x)
{
    return log10f(x);
}

LFORTRAN_API double _lfortran_dlog10(double x)
{
    return log10(x);
}

// gamma -----------------------------------------------------------------------

LFORTRAN_API float _lfortran_sgamma(float x)
{
    return tgammaf(x);
}

LFORTRAN_API double _lfortran_dgamma(double x)
{
    return tgamma(x);
}

// gamma -----------------------------------------------------------------------

LFORTRAN_API float _lfortran_slog_gamma(float x)
{
    return lgammaf(x);
}

LFORTRAN_API double _lfortran_dlog_gamma(double x)
{
    return lgamma(x);
}

// besselj0 --------------------------------------------------------------------

LFORTRAN_API double _lfortran_dbessel_j0( double x ) {
#if defined(_WIN32)
    return _j0(x);
#else
    return j0(x);
#endif
}

LFORTRAN_API float _lfortran_sbessel_j0( float x ) {
    return (float)_lfortran_dbessel_j0(x);
}

// besselj1 --------------------------------------------------------------------

LFORTRAN_API double _lfortran_dbessel_j1( double x ) {
#if defined(_WIN32)
    return _j1(x);
#else
    return j1(x);
#endif
}

LFORTRAN_API float _lfortran_sbessel_j1( float x ) {
    return (float)_lfortran_dbessel_j1(x);
}

// besseljn --------------------------------------------------------------------

LFORTRAN_API double _lfortran_dbesseljn( int n, double x ) {
#if defined(_WIN32)
    return _jn(n, x);
#else
    return jn(n, x);
#endif
}

LFORTRAN_API float _lfortran_sbesseljn( int n, float x ) {
    return (float)_lfortran_dbesseljn(n, x);
}

// bessely0 --------------------------------------------------------------------

LFORTRAN_API double _lfortran_dbessel_y0( double x ) {
#if defined(_WIN32)
    return _y0(x);
#else
    return y0(x);
#endif
}

LFORTRAN_API float _lfortran_sbessel_y0( float x ) {
    return (float)_lfortran_dbessel_y0(x);
}

// bessely1 --------------------------------------------------------------------

LFORTRAN_API double _lfortran_dbessel_y1( double x ) {
#if defined(_WIN32)
    return _y1(x);
#else
    return y1(x);
#endif
}

LFORTRAN_API float _lfortran_sbessel_y1( float x ) {
    return (float)_lfortran_dbessel_y1(x);
}

// besselyn --------------------------------------------------------------------

LFORTRAN_API double _lfortran_dbesselyn( int n, double x ) {
#if defined(_WIN32)
    return _yn(n, x);
#else
    return yn(n, x);
#endif
}

LFORTRAN_API float _lfortran_sbesselyn( int n, float x ) {
    return (float)_lfortran_dbesselyn(n, x);
}

// Rotate the low `bits_size` bits of `val` by `shift` (left when `negative_shift`
// is false, right when true), leaving the bits at positions >= bits_size unchanged.
// `shift` is the absolute value and must be <= bits_size. Uses 64-bit literals
// (0ULL/1ULL) so the mask is correct on LLP64 targets such as MSVC.
static uint64_t ishftc_rotate(uint64_t val, uint32_t shift, bool negative_shift,
                              uint32_t bits_size) {
    uint64_t mask = (bits_size == 64) ? ~0ULL : ((1ULL << bits_size) - 1ULL);
    uint64_t high = val & ~mask;
    uint64_t low = val & mask;
    if (shift == 0) {
        return val;
    }
    if (negative_shift) {
        return high | ((low >> shift) | ((low << (bits_size - shift)) & mask));
    }
    return high | (((low << shift) & mask) | (low >> (bits_size - shift)));
}

LFORTRAN_API int _lfortran_sishftc(int val, int shift_signed, int bits_size) {
    bool negative_shift = (shift_signed < 0);
    uint32_t shift = (shift_signed < 0 ? -shift_signed : shift_signed);
    return (int)ishftc_rotate((uint64_t)val, shift, negative_shift,
                              (uint32_t)bits_size);
}

LFORTRAN_API int64_t _lfortran_dishftc(int64_t val, int64_t shift_signed, int64_t bits_size) {
    bool negative_shift = (shift_signed < 0);
    uint32_t shift = (uint32_t)llabs(shift_signed);
    return (int64_t)ishftc_rotate((uint64_t)val, shift, negative_shift,
                                  (uint32_t)bits_size);
}

// Trigonometric functions in degrees ------------------------------------------
//
// sind, cosd and tand reduce their argument exactly: |x| = 90*n + r with r
// in [-45, 45] and no rounding error, so that every exact point is exact
// (sind(n*360 + 30) = 0.5, cosd(90) = 0, tand(45) = 1, ...), sind and cosd
// of an odd multiple of 45 are sqrt(1/2) correctly rounded, and large
// arguments keep their accuracy. r*pi/180 is formed as a double-word
// bh + bl, and the libm function of bh is corrected by bl. The signs of
// zero and infinity follow the binary128 _lfortran_f128_sind, _lfortran_f128_cosd and
// _lfortran_f128_tand (and GFortran). The compiler folds constant expressions with
// these same functions (lfortran_trig.h). real(4) evaluates in real(8), where
// the reduction of every real(4) argument is equally exact, and rounds once.

// pi/180 = TRIG_D2R_HI + TRIG_D2R_LO to about 2^-108 relative
static const double TRIG_D2R_HI = 0.017453292519943295;
static const double TRIG_D2R_LO = 2.9486522708701687e-19;

// sqrt(1/2) correctly rounded: sin and cos of 45 degrees and a quarter turn
static const double TRIG_SQRT1_2 = 0.7071067811865476;

// sin(bh + bl) for |bh| <= ~pi/4 and |bl| <= ~ulp(bh): the bl correction
// uses a short series for cos(bh).
static double trig_sin_dw(double bh, double bl)
{
    double u = bh * bh;
    return sin(bh) + bl * (1.0 - u * (0.5 - u / 24.0));
}

// cos(bh + bl), as trig_sin_dw
static double trig_cos_dw(double bh, double bl)
{
    double u = bh * bh;
    return cos(bh) - bl * bh * (1.0 - u * (1.0 / 6.0 - u / 120.0));
}

// tan(bh + bl) for even n and tan(bh + bl + pi/2) = -1/tan(bh + bl) for
// odd n; the reciprocal is compensated for its rounding error.
static double trig_tan_dw(int n, double bh, double bl)
{
    double t = tan(bh);
    double dt = bl * (1.0 + t * t);
    if ((n & 1) == 0) return t + dt;
    double q = 1.0 / t;
    double e = fma(-q, t, 1.0) - q * dt;
    return -(q + q * e);
}

// |x| = 90*n + r with r in [-45, 45] (up to rounding of the quotient, which
// only moves r slightly past 45), r exact, for finite x; returns n mod 4.
static int trig_rem_90(double ax, double *r)
{
    // ax mod 360 is exact; below 2^52, ax - 90*q is exact directly.
    if (ax >= 4503599627370496.0) ax = fmod(ax, 360.0);
    double q = floor(ax / 90.0 + 0.5);
    *r = ax - 90.0 * q;
    return (int)((int64_t)q & 3);
}

// r * pi/180 as a double-word bh + bl
static void trig_deg_to_rad(double r, double *bh, double *bl)
{
    *bh = r * TRIG_D2R_HI;
    *bl = fma(r, TRIG_D2R_HI, -*bh) + r * TRIG_D2R_LO;
}

// sin of r degrees, |r| <= ~45; exact for r = 0 and r = +-30, correctly
// rounded for r = +-45
static double trig_sin_deg(double r)
{
    if (r == 0.0) return r;
    if (r == 30.0) return 0.5;
    if (r == -30.0) return -0.5;
    if (r == 45.0) return TRIG_SQRT1_2;
    if (r == -45.0) return -TRIG_SQRT1_2;
    double bh, bl;
    trig_deg_to_rad(r, &bh, &bl);
    return trig_sin_dw(bh, bl);
}

// cos of r degrees, |r| <= ~45; exact for r = 0, correctly rounded for
// r = +-45
static double trig_cos_deg(double r)
{
    if (r == 0.0) return 1.0;
    if (r == 45.0 || r == -45.0) return TRIG_SQRT1_2;
    double bh, bl;
    trig_deg_to_rad(r, &bh, &bl);
    return trig_cos_dw(bh, bl);
}

LFORTRAN_API double _lfortran_dsind(double x)
{
    if (isnan(x) || isinf(x)) return x - x;
    if (x == 0.0) return x;
    double r, s;
    int n = trig_rem_90(fabs(x), &r);
    switch (n) {
        case 0:  s = trig_sin_deg(r); break;
        case 1:  s = trig_cos_deg(r); break;
        case 2:  s = -trig_sin_deg(r); break;
        default: s = -trig_cos_deg(r); break;
    }
    return signbit(x) ? -s : s;
}

LFORTRAN_API float _lfortran_ssind(float x)
{
    return (float)_lfortran_dsind(x);
}

LFORTRAN_API double _lfortran_dcosd(double x)
{
    if (isnan(x) || isinf(x)) return x - x;
    double r;
    int n = trig_rem_90(fabs(x), &r);
    // cos(90 + 180k degrees) is exactly +0.
    if ((n & 1) && r == 0.0) return 0.0;
    switch (n) {
        case 0:  return trig_cos_deg(r);
        case 1:  return -trig_sin_deg(r);
        case 2:  return -trig_cos_deg(r);
        default: return trig_sin_deg(r);
    }
}

LFORTRAN_API float _lfortran_scosd(float x)
{
    return (float)_lfortran_dcosd(x);
}

LFORTRAN_API double _lfortran_dtand(double x)
{
    if (isnan(x) || isinf(x)) return x - x;
    if (x == 0.0) return x;
    double r, t;
    int n = trig_rem_90(fabs(x), &r);
    if (r == 0.0) {
        // A pole at an odd multiple of 90 degrees: +inf at 90, -inf at 270.
        if (n & 1) return (signbit(x) != 0) != (n == 3) ? -INFINITY : INFINITY;
        t = 0.0;
    } else if (r == 45.0 || r == -45.0) {
        t = ((r > 0) != ((n & 1) != 0)) ? 1.0 : -1.0;
    } else {
        double bh, bl;
        trig_deg_to_rad(r, &bh, &bl);
        t = trig_tan_dw(n, bh, bl);
    }
    return signbit(x) ? -t : t;
}

LFORTRAN_API float _lfortran_stand(float x)
{
    return (float)_lfortran_dtand(x);
}

// Trigonometric functions in half revolutions ---------------------------------
//
// sinpi, cospi and tanpi reduce their argument exactly, |x| = n/2 + r with r
// in [-1/4, 1/4], and evaluate as sind, cosd and tand with r*pi formed as a
// double-word. The signs of zero and infinity follow IEEE 754 sinPi, cosPi
// and tanPi, like the binary128 _lfortran_f128_sinpi, _lfortran_f128_cospi and
// _lfortran_f128_tanpi. The compiler folds constant expressions with these same
// functions (lfortran_trig.h).

// pi = TRIG_PI_HI + TRIG_PI_LO to about 2^-107 relative
static const double TRIG_PI_HI = 3.141592653589793;
static const double TRIG_PI_LO = 1.2246467991473532e-16;

// |x| = n/2 + r with r in [-1/4, 1/4], n and r exact, for finite x; returns
// n mod 4.
static int trig_rem_half(double ax, double *r)
{
    // 2^53 and above are even integers.
    if (ax >= 9007199254740992.0) {
        *r = 0.0;
        return 0;
    }
    // t = 2*ax, its fraction t - floor(t) and q + 1 are exact, so q is t
    // rounded to nearest and r is exact, in any rounding mode (t + 0.5 is
    // not: it rounds, e.g. to a tie for ax just below 1/4).
    double t = 2.0 * ax;
    double q = floor(t);
    if (t - q >= 0.5) q += 1.0;
    *r = ax - 0.5 * q;
    return (int)((int64_t)q & 3);
}

// r * pi as a double-word bh + bl
static void trig_halfrev_to_rad(double r, double *bh, double *bl)
{
    *bh = r * TRIG_PI_HI;
    *bl = fma(r, TRIG_PI_HI, -*bh) + r * TRIG_PI_LO;
}

// sin of r half turns, |r| <= 1/4; correctly rounded for r = +-1/4
static double trig_sin_halfrev(double r)
{
    if (r == 0.25) return TRIG_SQRT1_2;
    if (r == -0.25) return -TRIG_SQRT1_2;
    double bh, bl;
    trig_halfrev_to_rad(r, &bh, &bl);
    return trig_sin_dw(bh, bl);
}

// cos of r half turns, |r| <= 1/4; correctly rounded for r = +-1/4
static double trig_cos_halfrev(double r)
{
    if (r == 0.25 || r == -0.25) return TRIG_SQRT1_2;
    double bh, bl;
    trig_halfrev_to_rad(r, &bh, &bl);
    return trig_cos_dw(bh, bl);
}

LFORTRAN_API double _lfortran_dsinpi(double x)
{
    if (isnan(x) || isinf(x)) return x - x;
    if (x == 0.0) return x;
    double r, s;
    int n = trig_rem_half(fabs(x), &r);
    // sin(pi*k) is exactly 0, with the sign of x.
    if ((n & 1) == 0 && r == 0.0) return signbit(x) ? -0.0 : 0.0;
    switch (n) {
        case 0:  s = trig_sin_halfrev(r); break;
        case 1:  s = trig_cos_halfrev(r); break;
        case 2:  s = -trig_sin_halfrev(r); break;
        default: s = -trig_cos_halfrev(r); break;
    }
    return signbit(x) ? -s : s;
}

LFORTRAN_API float _lfortran_ssinpi(float x)
{
    return (float)_lfortran_dsinpi(x);
}

LFORTRAN_API double _lfortran_dcospi(double x)
{
    if (isnan(x) || isinf(x)) return x - x;
    double r;
    int n = trig_rem_half(fabs(x), &r);
    // cos(pi*(k + 1/2)) is exactly +0.
    if ((n & 1) && r == 0.0) return 0.0;
    switch (n) {
        case 0:  return trig_cos_halfrev(r);
        case 1:  return -trig_sin_halfrev(r);
        case 2:  return -trig_cos_halfrev(r);
        default: return trig_sin_halfrev(r);
    }
}

LFORTRAN_API float _lfortran_scospi(float x)
{
    return (float)_lfortran_dcospi(x);
}

LFORTRAN_API double _lfortran_dtanpi(double x)
{
    if (isnan(x) || isinf(x)) return x - x;
    if (x == 0.0) return x;
    double r, t;
    int n = trig_rem_half(fabs(x), &r);
    int negative = signbit(x) != 0;
    if (r == 0.0) {
        // tan(pi*k) is +0 for even k and -0 for odd k, times the sign of x;
        // tan(pi*(k + 1/2)) is +inf for even k and -inf for odd k.
        if (n & 1) return negative != (n == 3) ? -INFINITY : INFINITY;
        return negative != (n == 2) ? -0.0 : 0.0;
    }
    if (r == 0.25 || r == -0.25) {
        // tan(pi*(k/2 + 1/4)) is exactly +-1.
        t = ((r > 0) != ((n & 1) != 0)) ? 1.0 : -1.0;
    } else {
        double bh, bl;
        trig_halfrev_to_rad(r, &bh, &bl);
        t = trig_tan_dw(n, bh, bl);
    }
    return negative ? -t : t;
}

LFORTRAN_API float _lfortran_stanpi(float x)
{
    return (float)_lfortran_dtanpi(x);
}

// sin -------------------------------------------------------------------------

LFORTRAN_API float _lfortran_ssin(float x)
{
    return sinf(x);
}

LFORTRAN_API double _lfortran_dsin(double x)
{
    return sin(x);
}

LFORTRAN_API float_complex_t _lfortran_csin(float_complex_t x)
{
    return csinf(x);
}

LFORTRAN_API double_complex_t _lfortran_zsin(double_complex_t x)
{
    return csin(x);
}

// cos -------------------------------------------------------------------------

LFORTRAN_API float _lfortran_scos(float x)
{
    return cosf(x);
}

LFORTRAN_API double _lfortran_dcos(double x)
{
    return cos(x);
}

LFORTRAN_API float_complex_t _lfortran_ccos(float_complex_t x)
{
    return ccosf(x);
}

LFORTRAN_API double_complex_t _lfortran_zcos(double_complex_t x)
{
    return ccos(x);
}

// tan -------------------------------------------------------------------------

LFORTRAN_API float _lfortran_stan(float x)
{
    return tanf(x);
}

LFORTRAN_API double _lfortran_dtan(double x)
{
    return tan(x);
}

LFORTRAN_API float_complex_t _lfortran_ctan(float_complex_t x)
{
    return ctanf(x);
}

LFORTRAN_API double_complex_t _lfortran_ztan(double_complex_t x)
{
    return ctan(x);
}

// sinh ------------------------------------------------------------------------

LFORTRAN_API float _lfortran_ssinh(float x)
{
    return sinhf(x);
}

LFORTRAN_API double _lfortran_dsinh(double x)
{
    return sinh(x);
}

LFORTRAN_API float_complex_t _lfortran_csinh(float_complex_t x)
{
    return csinhf(x);
}

LFORTRAN_API double_complex_t _lfortran_zsinh(double_complex_t x)
{
    return csinh(x);
}

// cosh ------------------------------------------------------------------------


LFORTRAN_API float _lfortran_scosh(float x)
{
    return coshf(x);
}

LFORTRAN_API double _lfortran_dcosh(double x)
{
    return cosh(x);
}

LFORTRAN_API float_complex_t _lfortran_ccosh(float_complex_t x)
{
    return ccoshf(x);
}

LFORTRAN_API double_complex_t _lfortran_zcosh(double_complex_t x)
{
    return ccosh(x);
}

// tanh ------------------------------------------------------------------------

LFORTRAN_API float _lfortran_stanh(float x)
{
    return tanhf(x);
}

LFORTRAN_API double _lfortran_dtanh(double x)
{
    return tanh(x);
}

LFORTRAN_API float_complex_t _lfortran_ctanh(float_complex_t x)
{
    return ctanhf(x);
}

LFORTRAN_API double_complex_t _lfortran_ztanh(double_complex_t x)
{
    return ctanh(x);
}

// asin ------------------------------------------------------------------------

LFORTRAN_API float _lfortran_sasin(float x)
{
    return asinf(x);
}

LFORTRAN_API double _lfortran_dasin(double x)
{
    return asin(x);
}

LFORTRAN_API float_complex_t _lfortran_casin(float_complex_t x)
{
    return casinf(x);
}

LFORTRAN_API double_complex_t _lfortran_zasin(double_complex_t x)
{
    return casin(x);
}

LFORTRAN_API float _lfortran_sasind(float x)
{
    return (float)((asin(x)*180)/PI);
}

LFORTRAN_API double _lfortran_dasind(double x)
{
    return (asin(x)*180)/PI;
}

// acos ------------------------------------------------------------------------

LFORTRAN_API float _lfortran_sacos(float x)
{
    return acosf(x);
}

LFORTRAN_API double _lfortran_dacos(double x)
{
    return acos(x);
}

LFORTRAN_API float_complex_t _lfortran_cacos(float_complex_t x)
{
    return cacosf(x);
}

LFORTRAN_API double_complex_t _lfortran_zacos(double_complex_t x)
{
    return cacos(x);
}

LFORTRAN_API float _lfortran_sacosd(float x)
{
    return (float)((acos(x)*180)/PI);
}

LFORTRAN_API double _lfortran_dacosd(double x)
{
    return (acos(x)*180)/PI;
}

// atan ------------------------------------------------------------------------

LFORTRAN_API float _lfortran_satan(float x)
{
    return atanf(x);
}

LFORTRAN_API double _lfortran_datan(double x)
{
    return atan(x);
}

LFORTRAN_API float_complex_t _lfortran_catan(float_complex_t x)
{
    return catanf(x);
}

LFORTRAN_API double_complex_t _lfortran_zatan(double_complex_t x)
{
    return catan(x);
}

LFORTRAN_API float _lfortran_satand(float x)
{
    return (float)((atan(x)*180)/PI);
}

LFORTRAN_API double _lfortran_datand(double x)
{
    return (atan(x)*180)/PI;
}

// atan2 -----------------------------------------------------------------------

LFORTRAN_API float _lfortran_satan2(float y, float x)
{
    return atan2f(y, x);
}

LFORTRAN_API double _lfortran_datan2(double y, double x)
{
    return atan2(y, x);
}

// asinh -----------------------------------------------------------------------

LFORTRAN_API float _lfortran_sasinh(float x)
{
    return asinhf(x);
}

LFORTRAN_API double _lfortran_dasinh(double x)
{
    return asinh(x);
}

LFORTRAN_API float_complex_t _lfortran_casinh(float_complex_t x)
{
    return casinhf(x);
}

LFORTRAN_API double_complex_t _lfortran_zasinh(double_complex_t x)
{
    return casinh(x);
}

// acosh -----------------------------------------------------------------------

LFORTRAN_API float _lfortran_sacosh(float x)
{
    return acoshf(x);
}

LFORTRAN_API double _lfortran_dacosh(double x)
{
    return acosh(x);
}

LFORTRAN_API float_complex_t _lfortran_cacosh(float_complex_t x)
{
    return cacoshf(x);
}

LFORTRAN_API double_complex_t _lfortran_zacosh(double_complex_t x)
{
    return cacosh(x);
}

// fmod -----------------------------------------------------------------------

LFORTRAN_API float _lfortran_sfmod(float x, float y)
{
    return fmodf(x, y);
}

LFORTRAN_API double _lfortran_dfmod(double x, double y)
{
    return fmod(x, y);
}

// atanh -----------------------------------------------------------------------

LFORTRAN_API float _lfortran_satanh(float x)
{
    return atanhf(x);
}

LFORTRAN_API double _lfortran_datanh(double x)
{
    return atanh(x);
}

LFORTRAN_API float_complex_t _lfortran_catanh(float_complex_t x)
{
    return catanhf(x);
}

LFORTRAN_API double_complex_t _lfortran_zatanh(double_complex_t x)
{
    return catanh(x);
}

// trunc -----------------------------------------------------------------------

LFORTRAN_API float _lfortran_strunc(float x)
{
    return truncf(x);
}

LFORTRAN_API double _lfortran_dtrunc(double x)
{
    return trunc(x);
}

// fix -----------------------------------------------------------------------

LFORTRAN_API float _lfortran_sfix(float x)
{
    if (x > 0.0) {
        return floorf(x);
    } else {
        return ceilf(x);
    }
}

LFORTRAN_API double _lfortran_dfix(double x)
{
    if (x > 0.0) {
        return floor(x);
    } else {
        return ceil(x);
    }
}

// phase --------------------------------------------------------------------

LFORTRAN_API float _lfortran_cphase(float_complex_t x)
{
    return atan2f(cimagf(x), crealf(x));
}

LFORTRAN_API double _lfortran_zphase(double_complex_t x)
{
    return atan2(cimag(x), creal(x));
}

// strcat  --------------------------------------------------------------------

LFORTRAN_API char* _lfortran_strcat_alloc(
    lfortran_allocator_t* al,
    char* s1, int64_t s1_len,
    char* s2, int64_t s2_len)
{
    int cntr = 0;
    char* dest_char = (char*)ALLOCATOR_ALLOC(al, s1_len+s2_len);
    for (int i = 0; i < s1_len; i++) {
        dest_char[cntr] = s1[i];
        cntr++;
    }
    for (int i = 0; i < s2_len; i++) {
        dest_char[cntr] = s2[i];
        cntr++;
    }
    return dest_char;
}

/*  
    Copy from RHS into LHS and,
    pad right if LHS is longer than RHS
*/
LFORTRAN_API void _lfortran_copy_str_and_pad(
    char* lhs, int64_t lhs_len,
    char* rhs, int64_t rhs_len, int32_t char_kind){

    lfortran_assert(lhs != NULL, "Run-time Error : Copying into unallocated LHS string.")
    if(rhs == NULL) lfortran_error("Run-time Error : Copying from unallocated RHS string.");

    int64_t data_amount_to_copy = MIN(lhs_len, rhs_len);
    if (data_amount_to_copy > 0) {
        memmove(lhs, rhs, data_amount_to_copy * char_kind);
    }

    int64_t pad_amount = lhs_len - data_amount_to_copy;
    if (pad_amount > 0) {
        if (char_kind == 1) {
            memset(lhs + data_amount_to_copy, ' ', pad_amount);
        } else if (char_kind == 4) {
            uint32_t* lhs_i32 = (uint32_t*)lhs;
            for(int64_t i = data_amount_to_copy; i < lhs_len; i++) {
                lhs_i32[i] = 0x20;
            }
        } else if (char_kind == 2) {
            uint16_t* lhs_i16 = (uint16_t*)lhs;
            for(int64_t i = data_amount_to_copy; i < lhs_len; i++) {
                lhs_i16[i] = 0x20;
            }
        }
    }
}
// TODO : split them into three functions instead of making compile-time choices at runtime
LFORTRAN_API void _lfortran_strcpy_alloc(
    lfortran_allocator_t* al,
    char** lhs, int64_t* lhs_len,
    bool is_lhs_allocatable, bool is_lhs_deferred,
    char* rhs, int64_t rhs_len, int32_t char_kind){
    if(!is_lhs_deferred && !is_lhs_allocatable){
        lfortran_assert(*lhs != NULL, "Runtime Error : Non-allocatable string isn't allocated.")
        _lfortran_copy_str_and_pad(*lhs, *lhs_len, rhs, rhs_len, char_kind);
    } else if (!is_lhs_deferred && is_lhs_allocatable){
        if (*lhs == NULL) *lhs = (char*)ALLOCATOR_ALLOC(al, MAX((*lhs_len), 1) * char_kind);
        _lfortran_copy_str_and_pad(*lhs, *lhs_len, rhs, rhs_len, char_kind);
    } else if (is_lhs_deferred && is_lhs_allocatable) {
        if (*lhs != NULL && rhs != NULL) {
            char* lhs_start = *lhs;
            char* lhs_end = lhs_start + (*lhs_len) * char_kind;
            if (rhs >= lhs_start && rhs < lhs_end) {
                if (rhs_len <= *lhs_len) {
                    memmove(*lhs, rhs, rhs_len * char_kind);
                    *lhs_len = rhs_len;
                    return;
                } else {
                    char* tmp = (char*)internal_malloc(MAX(rhs_len, 1) * char_kind);
                    memcpy(tmp, rhs, rhs_len * char_kind);
                    *lhs = (char*)ALLOCATOR_REALLOC(al, *lhs, MAX(rhs_len, 1) * char_kind);
                    *lhs_len = rhs_len;
                    memcpy(*lhs, tmp, rhs_len * char_kind);
                    internal_free(tmp);
                    return;
                }
            }
        }
        if (*lhs == NULL) {
            *lhs = (char*)ALLOCATOR_ALLOC(al, MAX(rhs_len, 1) * char_kind);
        } else {
            *lhs = (char*)ALLOCATOR_REALLOC(al, *lhs, MAX(rhs_len, 1) * char_kind);
        }
        *lhs_len = rhs_len;
        memcpy(*lhs, rhs, rhs_len * char_kind);
    } else if(is_lhs_deferred && !is_lhs_allocatable) {
        lfortran_assert(*lhs != NULL, "Runtime Error : Non-allocatable string isn't allocated.")
        _lfortran_copy_str_and_pad(*lhs, *lhs_len, rhs, rhs_len, char_kind);
    }
}

LFORTRAN_API void _lfortran_strcpy_c_alloc(
    lfortran_allocator_t* al, char** lhs, int64_t lhs_len,
    bool is_deferred, const char* rhs) {
    int64_t rhs_len = (rhs != NULL) ? (int64_t)strlen(rhs) : 0;
    int64_t target_len = is_deferred ? rhs_len : (lhs_len < 0 ? 0 : lhs_len);
    char* buf = (char*)ALLOCATOR_ALLOC(al, (size_t)(target_len + 1));
    int64_t copy_len = rhs_len < target_len ? rhs_len : target_len;
    if (copy_len > 0) {
        memcpy(buf, rhs, (size_t)copy_len);
    }
    if (copy_len < target_len) {
        memset(buf + copy_len, ' ', (size_t)(target_len - copy_len));
    }
    buf[target_len] = '\0';
    *lhs = buf;
}

LFORTRAN_API void _lfortran_str_slice_assign_c_alloc(
    lfortran_allocator_t* al, char** lhs, int64_t lhs_len,
    int64_t left, int64_t right, const char* rhs) {
    if (left > right) {
        return;
    }
    if (left < 1) {
        left = 1;
    }
    int64_t cur_len = (*lhs != NULL) ? (int64_t)strlen(*lhs) : 0;
    int64_t target_len = cur_len;
    if (*lhs == NULL) {
        target_len = lhs_len > 0 ? lhs_len : right;
    } else if (lhs_len > target_len) {
        target_len = lhs_len;
    }
    if (right > target_len) {
        right = target_len;
    }
    if (left > right) {
        return;
    }
    char* buf = (char*)ALLOCATOR_ALLOC(al, (size_t)(target_len + 1));
    if (*lhs != NULL && cur_len > 0) {
        int64_t copy_cur = cur_len < target_len ? cur_len : target_len;
        memcpy(buf, *lhs, (size_t)copy_cur);
        if (copy_cur < target_len) {
            memset(buf + copy_cur, ' ', (size_t)(target_len - copy_cur));
        }
    } else if (target_len > 0) {
        memset(buf, ' ', (size_t)target_len);
    }
    int64_t slice_len = right - left + 1;
    int64_t rhs_len = (rhs != NULL) ? (int64_t)strlen(rhs) : 0;
    int64_t copy_len = rhs_len < slice_len ? rhs_len : slice_len;
    if (copy_len > 0) {
        memcpy(buf + (left - 1), rhs, (size_t)copy_len);
    }
    if (copy_len < slice_len) {
        memset(buf + (left - 1) + copy_len, ' ', (size_t)(slice_len - copy_len));
    }
    buf[target_len] = '\0';
    *lhs = buf;
}

LFORTRAN_API char* _lfortran_str_convert_kind(
    lfortran_allocator_t* al,
    const char* src, int64_t src_len,
    int32_t src_kind, int32_t dest_kind) {
    if (src_len < 0) src_len = 0;
    int64_t alloc_len = MAX(src_len, 1);
    char* dest = (char*)ALLOCATOR_ALLOC(al, (size_t)alloc_len * (size_t)dest_kind);
    if (src_len == 0) {
        return dest;
    }
    lfortran_assert(src != NULL, "Run-time Error : Converting from unallocated string.");
    if (src_kind == dest_kind) {
        memcpy(dest, src, (size_t)src_len * (size_t)dest_kind);
    } else if (src_kind == 1 && dest_kind == 4) {
        const uint8_t* s = (const uint8_t*)src;
        uint32_t* d = (uint32_t*)dest;
        for (int64_t i = 0; i < src_len; i++) {
            d[i] = (uint32_t)s[i];
        }
    } else if (src_kind == 4 && dest_kind == 1) {
        const uint32_t* s = (const uint32_t*)src;
        uint8_t* d = (uint8_t*)dest;
        for (int64_t i = 0; i < src_len; i++) {
            d[i] = (uint8_t)(s[i] & 0xFFu);
        }
    } else {
        lfortran_error("Run-time Error : Unsupported character kind conversion.");
    }
    return dest;
}



LFORTRAN_API int _lfortran_str_compare(char *s1, int64_t s1_len, char *s2, int64_t s2_len){
    /* If the operands are of different lengths, the shorter one is treated
       as if it were blank padded on the right to the length of the longer
       one before the comparison takes place. Characters are ordered by their
       position in the collating sequence, so compare them as unsigned
       values. */
    int64_t lim = MIN(s1_len, s2_len);
    if (lim < 0) {
        lim = 0;
    }
    if (lim > 0) {
        if (s1[0] != s2[0]) {
            return (unsigned char)s1[0] - (unsigned char)s2[0];
        }
        if (lim > 1) {
            int res = memcmp(s1, s2, (size_t)lim);
            if (res != 0) {
                return res;
            }
        }
    }
    if (s1_len > lim) {
        const uint64_t spaces8 = 0x2020202020202020ULL;
        int64_t i = lim;
        while (i + 8 <= s1_len) {
            uint64_t chunk;
            memcpy(&chunk, s1 + i, 8);
            if (chunk != spaces8) {
                break;
            }
            i += 8;
        }
        for (; i < s1_len; i++) {
            if (s1[i] != ' ') {
                return (unsigned char)s1[i] - (unsigned char)' ';
            }
        }
    } else if (s2_len > lim) {
        const uint64_t spaces8 = 0x2020202020202020ULL;
        int64_t i = lim;
        while (i + 8 <= s2_len) {
            uint64_t chunk;
            memcpy(&chunk, s2 + i, 8);
            if (chunk != spaces8) {
                break;
            }
            i += 8;
        }
        for (; i < s2_len; i++) {
            if (s2[i] != ' ') {
                return (unsigned char)' ' - (unsigned char)s2[i];
            }
        }
    }
    return 0;
}

// The same for characters of `kind` bytes each; the lengths count characters.
LFORTRAN_API int _lfortran_str_compare_kind(char *s1, int64_t s1_len,
        char *s2, int64_t s2_len, int32_t kind) {
    int64_t n = MAX(s1_len, s2_len);
    for (int64_t i = 0; i < n; i++) {
        uint32_t c1 = ' ', c2 = ' ';
        if (i < s1_len) {
            c1 = 0;
            memcpy(&c1, s1 + i * kind, (size_t)kind);
        }
        if (i < s2_len) {
            c2 = 0;
            memcpy(&c2, s2 + i * kind, (size_t)kind);
        }
        if (c1 != c2) return c1 < c2 ? -1 : 1;
    }
    return 0;
}

LFORTRAN_API int _lfortran_str_compare_c(const char *s1, const char *s2) {
    int64_t s1_len = s1 ? (int64_t)strlen(s1) : 0;
    int64_t s2_len = s2 ? (int64_t)strlen(s2) : 0;
    return _lfortran_str_compare((char *)s1, s1_len, (char *)s2, s2_len);
}

LFORTRAN_API char* _lfortran_float_to_str4_alloc(lfortran_allocator_t* al, float num)
{
    char* res = (char*)ALLOCATOR_ALLOC(al, 40);
    lf_c_sprintf(res, "%f", num);
    return res;
}

LFORTRAN_API char* _lfortran_float_to_str8_alloc(lfortran_allocator_t* al, double num)
{
    char* res = (char*)ALLOCATOR_ALLOC(al, 40);
    lf_c_sprintf(res, "%f", num);
    return res;
}

LFORTRAN_API char* _lfortran_int_to_str1_alloc(lfortran_allocator_t* al, int8_t num)
{
    char* res = (char*)ALLOCATOR_ALLOC(al, 40);
    sprintf(res, "%d", num);
    return res;
}

LFORTRAN_API char* _lfortran_int_to_str2_alloc(lfortran_allocator_t* al, int16_t num)
{
    char* res = (char*)ALLOCATOR_ALLOC(al, 40);
    sprintf(res, "%d", num);
    return res;
}

LFORTRAN_API char* _lfortran_int_to_str4_alloc(lfortran_allocator_t* al, int32_t num)
{
    char* res = (char*)ALLOCATOR_ALLOC(al, 40);
    sprintf(res, "%d", num);
    return res;
}

LFORTRAN_API char* _lfortran_int_to_str8_alloc(lfortran_allocator_t* al, int64_t num)
{
    char* res = (char*)ALLOCATOR_ALLOC(al, 40);
    long long num2 = num;
    sprintf(res, "%lld", num2);
    return res;
}

LFORTRAN_API char* _lfortran_int_to_str16_alloc(lfortran_allocator_t* al, const uint8_t* a)
{
    lf_int128 v;
    memcpy(v.bytes, a, 16);
    char* res = (char*)ALLOCATOR_ALLOC(al, 48);
    lf_i128_to_decimal(res, 48, v);
    return res;
}

LFORTRAN_API int32_t _lpython_bit_length1(int8_t num)
{
    int32_t res = 0;
    num = (num < 0 ? -num : num);
    while (num > 0) {
        num = num >> 1;
        res++;
    }
    return res;
}

LFORTRAN_API int32_t _lpython_bit_length2(int16_t num)
{
    int32_t res = 0;
    num = (num < 0 ? -num : num);
    while (num > 0) {
        num = num >> 1;
        res++;
    }
    return res;
}

LFORTRAN_API int32_t _lpython_bit_length4(int32_t num)
{
    int32_t res = 0;
    num = (num < 0 ? -num : num);
    while (num > 0) {
        num = num >> 1;
        res++;
    }
    return res;
}

LFORTRAN_API int32_t _lpython_bit_length8(int64_t num)
{
    int32_t res = 0;
    num = llabs(num);
    while (num > 0) {
        num = num >> 1;
        res++;
    }
    return res;
}

// Repeat the counted string `s` of length `s_len` `n` times. `s` is Fortran
// character storage and is not guaranteed to be NUL-terminated.
LFORTRAN_API void _lfortran_strrepeat_alloc(lfortran_allocator_t* al, char* s, int64_t s_len, int32_t n, char** dest)
{
    int64_t f_len = s_len * n;
    if (f_len < 0)
        f_len = 0;
    char* dest_char = (char*)ALLOCATOR_ALLOC(al, f_len + 1);
    int64_t cntr = 0;
    if (s_len > 0) {
        for (int32_t i = 0; i < n; i++) {
            memcpy(dest_char + cntr, s, s_len);
            cntr += s_len;
        }
    }
    dest_char[cntr] = '\0';
    *dest = dest_char;
}

LFORTRAN_API char* _lfortran_strrepeat_c_alloc(lfortran_allocator_t* al, char* s, int32_t n)
{
    int64_t cntr = 0;
    char trmn = '\0';
    int64_t s_len = (int64_t)strlen(s);
    int64_t trmn_size = sizeof(trmn);
    int64_t f_len = s_len*n;
    if (f_len < 0)
        f_len = 0;
    char* dest_char = (char*)ALLOCATOR_ALLOC(al, f_len+trmn_size);
    for (int i = 0; i < n; i++) {
        for (int64_t j = 0; j < s_len; j++) {
            dest_char[cntr] = s[j];
            cntr++;
        }
    }
    dest_char[cntr] = trmn;
    return dest_char;
}

// idx starts from 1
LFORTRAN_API char* _lfortran_str_item_alloc(lfortran_allocator_t* al, char* s, int64_t s_len, int64_t idx) {
    int64_t original_idx = idx - 1;
    if (idx < 1) idx += s_len;
    if (idx < 1 || idx >= s_len + 1) {
        printf("String index: %" PRId64 "is out of Bounds\n", original_idx);
        error_exit();
    }
    char* res = (char*)ALLOCATOR_ALLOC(al, 2);
    res[0] = s[idx-1];
    res[1] = '\0';
    return res;
}

LFORTRAN_API char* _lfortran_str_item_c_alloc(lfortran_allocator_t* al, char* s, int64_t idx) {
    return _lfortran_str_item_alloc(al, s, s ? (int64_t)strlen(s) : 0, idx);
}

// Specific For Fortran Strings
LFORTRAN_API char* _lfortran_str_slice_fortran_alloc(lfortran_allocator_t* al, char* s, int64_t start, int64_t end){
    if( (start<=0) || (end <=0) || (end < start) ){
        char* empty = (char*)ALLOCATOR_ALLOC(al, 1);
        empty[0] = '\0';
        return empty;
    }
    char* return_str = (char*)ALLOCATOR_ALLOC(al, end - start + 1 + 1);
    memcpy(return_str, s + start - 1, end - start + 1);
    return_str[end - start + 1] = '\0';
    return return_str;
}

LFORTRAN_API char* _lfortran_str_slice_alloc(lfortran_allocator_t* al, char* s, int64_t s_len,
                        int64_t idx1, int64_t idx2, int64_t step,
                        bool idx1_present, bool idx2_present) {
    if (step == 0) {
        printf("slice step cannot be zero\n");
        error_exit();
    }
    idx1 = idx1 < 0 ? idx1 + s_len : idx1;
    idx2 = idx2 < 0 ? idx2 + s_len : idx2;
    if (!idx1_present) {
        if (step > 0) {
            idx1 = 0;
        } else {
            idx1 = s_len - 1;
        }
    }
    if (!idx2_present) {
        if (step > 0) {
            idx2 = s_len;
        } else {
            idx2 = -1;
        }
    }
    if (idx1 == idx2 ||
        (step > 0 && (idx1 > idx2 || idx1 >= s_len)) ||
        (step < 0 && (idx1 < idx2 || idx2 >= s_len-1))) {
        char* empty = (char*)ALLOCATOR_ALLOC(al, 1);
        empty[0] = '\0';
        return empty;
    }
    int64_t dest_len = 0;
    if (step > 0) {
        idx2 = idx2 > s_len ? s_len : idx2;
        dest_len = (idx2-idx1+step-1)/step + 1;
    } else {
        idx1 = idx1 >= s_len ? s_len-1 : idx1;
        dest_len = (idx2-idx1+step+1)/step + 1;
    }

    char* dest_char = (char*)ALLOCATOR_ALLOC(al, dest_len);
    int64_t s_i = idx1, d_i = 0;
    while((step > 0 && s_i >= idx1 && s_i < idx2) ||
        (step < 0 && s_i <= idx1 && s_i > idx2)) {
        dest_char[d_i++] = s[s_i];
        s_i+=step;
    }
    dest_char[d_i] = '\0';
    return dest_char;
}

LFORTRAN_API char* _lfortran_str_slice_c_alloc(lfortran_allocator_t* al, char* s,
                        int64_t idx1, int64_t idx2, int64_t step,
                        bool idx1_present, bool idx2_present) {
    return _lfortran_str_slice_alloc(al, s, s ? (int64_t)strlen(s) : 0,
                                     idx1, idx2, step, idx1_present, idx2_present);
}

LFORTRAN_API char* _lfortran_str_slice_assign_alloc(lfortran_allocator_t* al, char* s, int64_t s_len,
                        char *r, int64_t r_len, int32_t idx1_arg, int32_t idx2_arg, int32_t step,
                        bool idx1_present, bool idx2_present) {
    int64_t idx1 = (int64_t)idx1_arg - 1;
    int64_t idx2 = idx2_arg;
    if (step == 0) {
        printf("slice step cannot be zero\n");
        error_exit();
    }
    s_len = (s_len < r_len) ? r_len : s_len;
    idx1 = idx1 < 0 ? idx1 + s_len : idx1;
    idx2 = idx2 < 0 ? idx2 + s_len : idx2;
    if (!idx1_present) {
        if (step > 0) {
            idx1 = 0;
        } else {
            idx1 = s_len - 1;
        }
    }
    if (!idx2_present) {
        if (step > 0) {
            idx2 = s_len;
        } else {
            idx2 = -1;
        }
    }
    if (idx1 == idx2 ||
        (step > 0 && (idx1 > idx2 || idx1 >= s_len)) ||
        (step < 0 && (idx1 < idx2 || idx2 >= s_len-1))) {
        return s;
    }

    char* dest_char = (char*)ALLOCATOR_ALLOC(al, s_len);
    memcpy(dest_char, s, s_len);
    int64_t s_i = idx1, d_i = 0;
    while((step > 0 && s_i >= idx1 && s_i < idx2) ||
        (step < 0 && s_i <= idx1 && s_i > idx2)) {
        dest_char[s_i] = r[d_i++];
        s_i += step;
    }
    return dest_char;
}

LFORTRAN_API int64_t _lfortran_str_len(char* s)
{
    return strlen(s);
}

LFORTRAN_API int _lfortran_str_to_int(char** s)
{
    char *ptr;
    return strtol(*s, &ptr, 10);
}

LFORTRAN_API int _lfortran_str_ord(char** s)
{
    return (*s)[0];
}

LFORTRAN_API int _lfortran_str_ord_c(char* s)
{
    return s[0];
}

LFORTRAN_API char* _lfortran_str_chr_alloc(lfortran_allocator_t* al, uint8_t val)
{
    char* dest_char = (char*)ALLOCATOR_ALLOC(al, 2);
    uint8_t extended_ascii = val;
    dest_char[0] = extended_ascii;
    dest_char[1] = '\0';
    return dest_char;
}

static void **transfer_cloned_descriptors = NULL;
static size_t transfer_cloned_descriptors_count = 0;
static size_t transfer_cloned_descriptors_cap = 0;

static void lfortran_transfer_cleanup_cloned_descriptors(void) {
    for (size_t i = 0; i < transfer_cloned_descriptors_count; i++) {
        internal_free(transfer_cloned_descriptors[i]);
    }
    internal_free(transfer_cloned_descriptors);
    transfer_cloned_descriptors = NULL;
    transfer_cloned_descriptors_count = 0;
    transfer_cloned_descriptors_cap = 0;
}

LFORTRAN_API void* _lfortran_transfer_clone_descriptor(const void *src, int64_t size) {
    if (!src || size <= 0) return NULL;
    void *clone = internal_malloc((size_t)size);
    if (!clone) {
        lfortran_error("Memory allocation failed in _lfortran_transfer_clone_descriptor");
    }
    memcpy(clone, src, (size_t)size);
    if (transfer_cloned_descriptors_count == transfer_cloned_descriptors_cap) {
        size_t new_cap = transfer_cloned_descriptors_cap == 0 ? 16 : transfer_cloned_descriptors_cap * 2;
        void **new_arr = (void **)internal_realloc(
            transfer_cloned_descriptors, new_cap * sizeof(void *));
        if (!new_arr) {
            internal_free(clone);
            lfortran_error("Memory allocation failed in _lfortran_transfer_clone_descriptor");
        }
        transfer_cloned_descriptors = new_arr;
        transfer_cloned_descriptors_cap = new_cap;
    }
    transfer_cloned_descriptors[transfer_cloned_descriptors_count++] = clone;
    return clone;
}

LFORTRAN_API void _lfortran_memset(void* s, int32_t c, int32_t size) {
    memset(s, c, size);
}

LFORTRAN_API void* _lfortran_malloc_alloc(lfortran_allocator_t* al, int64_t size) {
    return ALLOCATOR_ALLOC(al, size);
}

/* 
    -- Handles Allocation Of Strings --

 * Makes sure to allocate a minimum length of `1`.

 * USE THIS WHEN LENGTH IS RUNTIME
 * Compile-Time should be handled at compile-time + call `malloc` directly
*/
LFORTRAN_API void* _lfortran_string_malloc_alloc(lfortran_allocator_t* al, int64_t length) {
    if(length < 0) lfortran_error("Allocating string with length < 0");
    return ALLOCATOR_ALLOC(al, MAX(length, 1));
}
LFORTRAN_API int8_t* _lfortran_realloc_alloc(lfortran_allocator_t* al, int8_t* ptr, int64_t size) {
    if (size == 0) {
        size = 1;
    }
    return (int8_t*) ALLOCATOR_REALLOC(al, ptr, size);
}

LFORTRAN_API int8_t* _lfortran_calloc_alloc(lfortran_allocator_t* al, int64_t count, int64_t size) {
    void* ptr = ALLOCATOR_ALLOC(al, (int64_t)count * size);
    if (ptr) memset(ptr, 0, (size_t)count * size);
    return (int8_t*) ptr;
}

LFORTRAN_API void _lfortran_free_alloc(lfortran_allocator_t* al, char* ptr) {
    ALLOCATOR_DEALLOC(al, (void*)ptr);
}

/* Per-thread chunked bump-pointer arena for automatic and large local arrays */

#if defined(_MSC_VER)
#  define LFORTRAN_ARENA_NOINLINE __declspec(noinline)
#elif defined(__GNUC__) || defined(__clang__)
#  define LFORTRAN_ARENA_NOINLINE __attribute__((noinline))
#else
#  define LFORTRAN_ARENA_NOINLINE
#endif

#if defined(__GNUC__) || defined(__clang__)
#  define LFORTRAN_ARENA_LIKELY(x)   __builtin_expect(!!(x), 1)
#  define LFORTRAN_ARENA_UNLIKELY(x) __builtin_expect(!!(x), 0)
#else
#  define LFORTRAN_ARENA_LIKELY(x)   (x)
#  define LFORTRAN_ARENA_UNLIKELY(x) (x)
#endif

#if (defined(__APPLE__) || (defined(__GLIBC__) && (__GLIBC__ > 2 || (__GLIBC__ == 2 && __GLIBC_MINOR__ >= 34)))) \
    && !defined(COMPILE_TO_WASM) && !defined(__EMSCRIPTEN__)
#  include <pthread.h>
#  define LFORTRAN_ARENA_HAS_PTHREAD_CLEANUP 1
#endif

#define LFORTRAN_ARENA_DEFAULT_CHUNK_SIZE ((size_t)(8u * 1024u * 1024u))
#define LFORTRAN_ARENA_MIN_CHUNK_SIZE     ((size_t)(64u * 1024u))

static LFORTRAN_ARENA_TLS lfortran_arena_chunk_t *tls_arena_cur = NULL;
static size_t lfortran_arena_default_chunk_size = 0;

#ifdef LFORTRAN_ARENA_HAS_PTHREAD_CLEANUP
static pthread_key_t lfortran_arena_key;
static pthread_once_t lfortran_arena_key_once = PTHREAD_ONCE_INIT;
static int lfortran_arena_key_initialized = 0;

static void lfortran_arena_thread_destructor(void *val) {
    lfortran_arena_chunk_t *c = (lfortran_arena_chunk_t *)val;
    while (c != NULL) {
        lfortran_arena_chunk_t *prev = c->prev;
        lfortran_arena_raw_free(c);
        c = prev;
    }
    tls_arena_cur = NULL;
}

static void lfortran_arena_create_key(void) {
    if (pthread_key_create(&lfortran_arena_key, lfortran_arena_thread_destructor) == 0) {
        lfortran_arena_key_initialized = 1;
    }
}
#endif

static void lfortran_arena_cleanup_current_thread(void) {
    lfortran_arena_chunk_t *c = tls_arena_cur;
    while (c != NULL) {
        lfortran_arena_chunk_t *prev = c->prev;
        lfortran_arena_raw_free(c);
        c = prev;
    }
    tls_arena_cur = NULL;
#ifdef LFORTRAN_ARENA_HAS_PTHREAD_CLEANUP
    if (lfortran_arena_key_initialized) {
        pthread_setspecific(lfortran_arena_key, NULL);
    }
#endif
}

static size_t lfortran_arena_get_chunk_size(void) {
    size_t cap = lfortran_arena_default_chunk_size;
    if (LFORTRAN_ARENA_LIKELY(cap != 0)) {
        return cap;
    }
    cap = LFORTRAN_ARENA_DEFAULT_CHUNK_SIZE;
    const char *env = getenv("LFORTRAN_ARENA_CHUNK_SIZE");
    if (env != NULL && env[0] != '\0') {
        char *endptr = NULL;
        unsigned long long parsed = strtoull(env, &endptr, 10);
        if (endptr != env && *endptr == '\0' && parsed > 0) {
            cap = (size_t)parsed;
            if (cap < LFORTRAN_ARENA_MIN_CHUNK_SIZE) {
                cap = LFORTRAN_ARENA_MIN_CHUNK_SIZE;
            }
        }
    }
    lfortran_arena_default_chunk_size = cap;
    return cap;
}

static LFORTRAN_ARENA_NOINLINE void *lfortran_arena_alloc_slow(size_t n) {
    size_t def_cap = lfortran_arena_get_chunk_size();
    size_t cap = (n > def_cap) ? n : def_cap;
    size_t total = sizeof(lfortran_arena_chunk_t) + cap + 64u;
    lfortran_arena_chunk_t *chunk = (lfortran_arena_chunk_t *)lfortran_arena_raw_malloc(total);
    if (LFORTRAN_ARENA_UNLIKELY(chunk == NULL)) {
        fprintf(stderr, "lfortran: arena out of memory (requested %zu bytes)\n", n);
        exit(1);
    }
    uintptr_t raw = (uintptr_t)(chunk + 1);
    uintptr_t aligned = (raw + 63u) & ~(uintptr_t)63u;
    char *base = (char *)aligned;
    chunk->prev = tls_arena_cur;
    chunk->base = base;
    chunk->top = base + n;
    chunk->end = base + cap;
    chunk->capacity = cap;
    tls_arena_cur = chunk;
#ifdef LFORTRAN_ARENA_HAS_PTHREAD_CLEANUP
    pthread_once(&lfortran_arena_key_once, lfortran_arena_create_key);
    if (lfortran_arena_key_initialized) {
        pthread_setspecific(lfortran_arena_key, chunk);
    }
#endif
    return (void *)base;
}

static LFORTRAN_ARENA_NOINLINE void lfortran_arena_restore_slow(const lfortran_arena_mark_t *mark) {
    lfortran_arena_chunk_t *c = tls_arena_cur;
    size_t def_cap = lfortran_arena_get_chunk_size();
    while (c != NULL && c != mark->chunk) {
        if (mark->chunk == NULL && c->prev == NULL && c->capacity <= def_cap) {
            c->top = c->base;
            tls_arena_cur = c;
#ifdef LFORTRAN_ARENA_HAS_PTHREAD_CLEANUP
            if (lfortran_arena_key_initialized) {
                pthread_setspecific(lfortran_arena_key, c);
            }
#endif
            return;
        }
        lfortran_arena_chunk_t *prev = c->prev;
        lfortran_arena_raw_free(c);
        c = prev;
    }
    tls_arena_cur = mark->chunk;
    if (mark->chunk != NULL) {
        mark->chunk->top = mark->top;
    }
#ifdef LFORTRAN_ARENA_HAS_PTHREAD_CLEANUP
    if (lfortran_arena_key_initialized) {
        pthread_setspecific(lfortran_arena_key, tls_arena_cur);
    }
#endif
}

LFORTRAN_API void _lfortran_arena_save(lfortran_arena_mark_t *mark) {
    lfortran_arena_chunk_t *cur = tls_arena_cur;
    mark->chunk = cur;
    mark->top = cur ? cur->top : NULL;
}

LFORTRAN_API void* _lfortran_arena_alloc(int64_t size) {
    size_t n = (size <= 0) ? 64u : (((size_t)size + 63u) & ~(size_t)63u);
    lfortran_arena_chunk_t *cur = tls_arena_cur;
    if (LFORTRAN_ARENA_LIKELY(cur != NULL && (size_t)(cur->end - cur->top) >= n)) {
        char *ptr = cur->top;
        cur->top = ptr + n;
        return (void *)ptr;
    }
    return lfortran_arena_alloc_slow(n);
}

LFORTRAN_API void _lfortran_arena_restore(const lfortran_arena_mark_t *mark) {
    lfortran_arena_chunk_t *cur = tls_arena_cur;
    if (LFORTRAN_ARENA_LIKELY(cur == mark->chunk && cur != NULL)) {
        cur->top = mark->top;
        return;
    }
    lfortran_arena_restore_slow(mark);
}



// bit  ------------------------------------------------------------------------

LFORTRAN_API int32_t _lfortran_mvbits32(int32_t from, int32_t frompos,
                                        int32_t len, int32_t to, int32_t topos) {
    if (len == 0) return to;
    uint32_t mask = (~(uint32_t)0) >> (BITS_32 - len);
    uint32_t bits = ((uint32_t)from >> frompos) & mask;
    return (int32_t)(((uint32_t)to & ~(mask << topos)) | (bits << topos));
}

LFORTRAN_API int64_t _lfortran_mvbits64(int64_t from, int32_t frompos,
                                        int32_t len, int64_t to, int32_t topos) {
    if (len == 0) return to;
    uint64_t mask = (~(uint64_t)0) >> (BITS_64 - len);
    uint64_t bits = ((uint64_t)from >> frompos) & mask;
    return (int64_t)(((uint64_t)to & ~(mask << topos)) | (bits << topos));
}

LFORTRAN_API int32_t _lfortran_ibits32(int32_t i, int32_t pos, int32_t len) {
    if (len == 0) return 0;
    uint32_t ui = (uint32_t)i;
    return (int32_t)((ui >> pos) & ((~(uint32_t)0) >> (BITS_32 - len)));
}

LFORTRAN_API int64_t _lfortran_ibits64(int64_t i, int32_t pos, int32_t len) {
    if (len == 0) return 0;
    uint64_t ui = (uint64_t)i;
    return (int64_t)((ui >> pos) & ((~(uint64_t)0) >> (BITS_64 - len)));
}

// cpu_time  -------------------------------------------------------------------

LFORTRAN_API double _lfortran_d_cpu_time() {
    return ((double) clock()) / CLOCKS_PER_SEC;
}

LFORTRAN_API float _lfortran_s_cpu_time() {
    return ((float) clock()) / CLOCKS_PER_SEC;
}

// etime, dtime (GNU extensions) -----------------------------------------------

// The CPU time in seconds used by the process so far; false if not available.
static bool process_cpu_times(double *user_time, double *sys_time) {
#if defined(_WIN32)
    FILETIME creation_time, exit_time, kernel_time, user_time_ft;
    if (!GetProcessTimes(GetCurrentProcess(), &creation_time, &exit_time,
            &kernel_time, &user_time_ft)) {
        return false;
    }
    ULARGE_INTEGER u, k;
    u.LowPart = user_time_ft.dwLowDateTime;
    u.HighPart = user_time_ft.dwHighDateTime;
    k.LowPart = kernel_time.dwLowDateTime;
    k.HighPart = kernel_time.dwHighDateTime;
    *user_time = u.QuadPart * 1e-7;
    *sys_time = k.QuadPart * 1e-7;
#elif !defined(COMPILE_TO_WASM) && !defined(__EMSCRIPTEN__)
    struct rusage ru;
    if (getrusage(RUSAGE_SELF, &ru) != 0) {
        return false;
    }
    *user_time = (double)ru.ru_utime.tv_sec + (double)ru.ru_utime.tv_usec * 1e-6;
    *sys_time = (double)ru.ru_stime.tv_sec + (double)ru.ru_stime.tv_usec * 1e-6;
#else
    clock_t c = clock();
    if (c == (clock_t)-1) {
        return false;
    }
    *user_time = (double)c / (double)CLOCKS_PER_SEC;
    *sys_time = 0.0;
#endif
    return true;
}

LFORTRAN_API float _lfortran_etime(float *user_time, float *sys_time) {
    double user, sys;
    if (!process_cpu_times(&user, &sys)) {
        *user_time = -1.0f;
        *sys_time = -1.0f;
        return -1.0f;
    }
    *user_time = (float)user;
    *sys_time = (float)sys;
    return *user_time + *sys_time;
}

// The CPU time since the previous call, or since the start of the program in
// the first call. The times are those of the whole process, so all threads
// share the previous call; calls from several threads at once are not
// synchronized. The difference is taken in double precision, because the
// times of a long run have no digits left for a short interval in float.
LFORTRAN_API float _lfortran_dtime(float *user_time, float *sys_time) {
    static double previous_user = 0.0, previous_sys = 0.0;
    double user, sys;
    if (!process_cpu_times(&user, &sys)) {
        *user_time = -1.0f;
        *sys_time = -1.0f;
        return -1.0f;
    }
    *user_time = (float)(user - previous_user);
    *sys_time = (float)(sys - previous_sys);
    previous_user = user;
    previous_sys = sys;
    return *user_time + *sys_time;
}

// system_time -----------------------------------------------------------------

#if defined(_WIN32)
static bool _lfortran_windows_performance_clock(int64_t *count, int64_t *rate) {
    LARGE_INTEGER counter, frequency;
    if (!QueryPerformanceFrequency(&frequency) || frequency.QuadPart <= 0 ||
            !QueryPerformanceCounter(&counter) || counter.QuadPart < 0) {
        return false;
    }
    // Keep native ticks: scaling a long-running counter can overflow.
    *count = counter.QuadPart;
    *rate = frequency.QuadPart;
    return true;
}
#endif

LFORTRAN_API int32_t _lfortran_i32sys_clock_count() {
#if defined(_WIN32)
    // Milliseconds, wrapping from COUNT_MAX to zero without signed overflow.
    return (int32_t)(GetTickCount64() % ((uint64_t)INT_MAX + 1));
#else
    struct timespec ts;
    if(clock_gettime(CLOCK_MONOTONIC, &ts) == 0) {
        // Milliseconds, wrapping from COUNT_MAX to zero without signed overflow.
        uint64_t ms = (uint64_t)ts.tv_sec * 1000 + (uint64_t)(ts.tv_nsec / 1000000);
        return (int32_t)(ms % ((uint64_t)INT_MAX + 1));
    } else {
        return - INT_MAX;
    }
#endif
}

LFORTRAN_API int32_t _lfortran_i32sys_clock_count_rate() {
#if defined(_WIN32)
    return 1000;
#else
    struct timespec ts;
    if(clock_gettime(CLOCK_MONOTONIC, &ts) == 0) {
        return 1e3; // milliseconds
    } else {
        return 0;
    }
#endif
}

LFORTRAN_API int32_t _lfortran_i32sys_clock_count_max() {
#if defined(_WIN32)
    return INT_MAX;
#else
    struct timespec ts;
    if(clock_gettime(CLOCK_MONOTONIC, &ts) == 0) {
        return INT_MAX;
    } else {
        return 0;
    }
#endif
}

LFORTRAN_API uint64_t _lfortran_i64sys_clock_count() {
#if defined(_WIN32)
    int64_t count, rate;
    if (_lfortran_windows_performance_clock(&count, &rate)) {
        return (uint64_t)count;
    }
    return -LLONG_MAX;
#else
    struct timespec ts;
    if(clock_gettime(CLOCK_MONOTONIC, &ts) == 0) {
        uint64_t nanoseconds = (uint64_t)ts.tv_sec * 1000000000 + (uint64_t)ts.tv_nsec;
        return nanoseconds % ((uint64_t)LLONG_MAX + 1);
    } else {
        return - LLONG_MAX;
    }
#endif
}

LFORTRAN_API int64_t _lfortran_i64sys_clock_count_rate() {
#if defined(_WIN32)
    int64_t count, rate;
    return _lfortran_windows_performance_clock(&count, &rate) ? rate : 0;
#else
    struct timespec ts;
    if(clock_gettime(CLOCK_MONOTONIC, &ts) == 0) {
        // FIXME: Rate can be in microseconds or nanoseconds depending on
        //          resolution of the underlying platform clock.
        return 1e9; // nanoseconds
    } else {
        return 0;
    }
#endif
}

LFORTRAN_API int64_t _lfortran_i64sys_clock_count_max() {
#if defined(_WIN32)
    int64_t count, rate;
    return _lfortran_windows_performance_clock(&count, &rate) ? LLONG_MAX : 0;
#else
    struct timespec ts;
    if(clock_gettime(CLOCK_MONOTONIC, &ts) == 0) {
        return LLONG_MAX;
    } else {
        return 0;
    }
#endif
}

LFORTRAN_API float _lfortran_i32r32sys_clock_count_rate() {
#if defined(_WIN32)
    return (float)_lfortran_i32sys_clock_count_rate();
#else
    struct timespec ts;
    if(clock_gettime(CLOCK_MONOTONIC, &ts) == 0) {
        return 1e3; // milliseconds
    } else {
        return 0;
    }
#endif
}

LFORTRAN_API double _lfortran_i64r64sys_clock_count_rate() {
#if defined(_WIN32)
    return (double)_lfortran_i64sys_clock_count_rate();
#else
    struct timespec ts;
    if(clock_gettime(CLOCK_MONOTONIC, &ts) == 0) {
        return 1e9; // nanoseconds
    } else {
        return 0;
    }
#endif
}

// Difference between local time and UTC, in minutes. Positive east of
// Greenwich, negative west of it. This is what ZONE= reports as "Shhmm" and
// what VALUES(4) reports directly, so both must be derived from here.
static int _lfortran_utc_offset_minutes(void) {
#if defined(_WIN32)
    // Windows doesn't provide timezone offset directly, so we calculate it
    TIME_ZONE_INFORMATION tzinfo;
    DWORD retval = GetTimeZoneInformation(&tzinfo);
    
    // Calculate the total offset in minutes
    int offset_minutes = -tzinfo.Bias; // Bias is in minutes; negative for UTC+
    
    if (retval == TIME_ZONE_ID_DAYLIGHT) {
        offset_minutes -= tzinfo.DaylightBias; // Apply daylight saving if applicable
    } else if (retval == TIME_ZONE_ID_STANDARD) {
        offset_minutes -= tzinfo.StandardBias; // Apply standard bias if applicable
    }
    return offset_minutes;
#else
    // For Apple, Linux and other platforms
    time_t t = time(NULL);
    struct tm* ptm = localtime(&t);

    // The tm_gmtoff field holds the time zone offset in seconds
    long offset_seconds = ptm->tm_gmtoff;
    return (int)(offset_seconds / 60);
#endif
}

// result format is -> "(+|-)hhmm\0" = 5 + 1
LFORTRAN_API void _lfortran_zone(char* result) {
    int offset_minutes = _lfortran_utc_offset_minutes();
    char sign = offset_minutes >= 0 ? '+' : '-';
    int offset_hours = (offset_minutes < 0 ? -(offset_minutes / 60) : (offset_minutes / 60));
    int remaining_minutes = (offset_minutes < 0 ? -(offset_minutes % 60) : (offset_minutes % 60));
    snprintf(result, 12, "%c%02d%02d", sign, offset_hours, remaining_minutes);
}

// Result Format Is -> "hhmmss.sss\0" = 12 + 1
LFORTRAN_API void _lfortran_time(char* result) {
#if defined(_WIN32)
    SYSTEMTIME st;
    GetLocalTime(&st); // Gets the current local time
    sprintf(result, "%02d%02d%02d.%03d", st.wHour, st.wMinute, st.wSecond, st.wMilliseconds);
#elif defined(__APPLE__) && !defined(__aarch64__)
    // For non-ARM-based Apple platforms, use current time functions
    struct timeval tv;
    gettimeofday(&tv, NULL);
    struct tm* ptm = localtime(&tv.tv_sec);
    int milliseconds = tv.tv_usec / 1000;
    sprintf(result, "%02d%02d%02d.%03d", ptm->tm_hour, ptm->tm_min, ptm->tm_sec, milliseconds);
#else
    // For Linux and other platforms
    struct timespec ts;
    clock_gettime(CLOCK_REALTIME, &ts);
    struct tm* ptm = localtime(&ts.tv_sec);
    int milliseconds = ts.tv_nsec / 1000000;
    sprintf(result, "%02d%02d%02d.%03d", ptm->tm_hour, ptm->tm_min, ptm->tm_sec, milliseconds);
#endif
}

//Result Format Is -> "ccyymmdd\0" = 8 + 1
LFORTRAN_API void _lfortran_date(char* result) {
    // Allocate memory for the output string (8 characters minimum)
#if defined(_WIN32)
    SYSTEMTIME st;
    GetLocalTime(&st); // Get the current local date
    sprintf(result, "%04d%02d%02d", st.wYear, st.wMonth, st.wDay);
#elif defined(__APPLE__) && !defined(__aarch64__)
    // For non-ARM-based Apple platforms
    time_t t = time(NULL);
    struct tm* ptm = localtime(&t);
    sprintf(result, "%04d%02d%02d", ptm->tm_year + 1900, ptm->tm_mon + 1, ptm->tm_mday);
#else
    // For Linux and other platforms
    time_t t = time(NULL);
    struct tm* ptm = localtime(&t);
    snprintf(result, 32, "%04d%02d%02d", ptm->tm_year + 1900, ptm->tm_mon + 1, ptm->tm_mday);
#endif
}

LFORTRAN_API int32_t _lfortran_values(int32_t n)
{   int32_t result = 0;
#if defined(_WIN32)
    SYSTEMTIME st;
    GetLocalTime(&st); // Get the current local date
    if (n == 1) result = st.wYear;
    else if (n == 2) result = st.wMonth;
    else if (n == 3) result = st.wDay;
    else if (n == 4) result = _lfortran_utc_offset_minutes();
    else if (n == 5) result = st.wHour;
    else if (n == 6) result = st.wMinute;
    else if (n == 7) result = st.wSecond;
    else if (n == 8) result = st.wMilliseconds;
#elif defined(__APPLE__) && !defined(__aarch64__)
    // For non-ARM-based Apple platforms
    struct timeval tv;
    gettimeofday(&tv, NULL);
    struct tm* ptm = localtime(&tv.tv_sec);
    int milliseconds = tv.tv_usec / 1000;
    if (n == 1) result = ptm->tm_year + 1900;
    else if (n == 2) result = ptm->tm_mon + 1;
    else if (n == 3) result = ptm->tm_mday;
    else if (n == 4) result = _lfortran_utc_offset_minutes();
    else if (n == 5) result = ptm->tm_hour;
    else if (n == 6) result = ptm->tm_min;
    else if (n == 7) result = ptm->tm_sec;
    else if (n == 8) result = milliseconds;
#else
    // For Linux and other platforms
    time_t t = time(NULL);
    struct tm* ptm = localtime(&t);
    struct timespec ts;
    clock_gettime(CLOCK_REALTIME, &ts);
    if (n == 1) result = ptm->tm_year + 1900;
    else if (n == 2) result = ptm->tm_mon + 1;
    else if (n == 3) result = ptm->tm_mday;
    else if (n == 4) result = _lfortran_utc_offset_minutes();
    else if (n == 5) result = ptm->tm_hour;
    else if (n == 6) result = ptm->tm_min;
    else if (n == 7) result = ptm->tm_sec;
    else if (n == 8) result = ts.tv_nsec / 1000000;
#endif
    return result;
}

// itime (GNU extension subroutine): local time as hour (0..23), minute (0..59), second (0..59).
LFORTRAN_API void _lfortran_itime(int32_t *hour, int32_t *minute, int32_t *second) {
#if defined(_WIN32)
    SYSTEMTIME st;
    GetLocalTime(&st);
    *hour = (int32_t)st.wHour;
    *minute = (int32_t)st.wMinute;
    *second = (int32_t)st.wSecond;
#else
    time_t t = time(NULL);
    struct tm* ptm = localtime(&t);
    if (ptm) {
        *hour = (int32_t)ptm->tm_hour;
        *minute = (int32_t)ptm->tm_min;
        *second = (int32_t)ptm->tm_sec;
    } else {
        *hour = 0;
        *minute = 0;
        *second = 0;
    }
#endif
}

// Results must be in [0, 1). Dividing by RAND_MAX + 1 (exact in double)
// keeps the largest rand() value below 1.0; the float conversion can still
// round up to 1.0f, so map that case to the largest float below 1.0.
LFORTRAN_API float _lfortran_sp_rand_num() {
    float r = (float) (rand() / ((double) RAND_MAX + 1.0));
    return r < 1.0f ? r : 1.0f - FLT_EPSILON / 2;
}

LFORTRAN_API double _lfortran_dp_rand_num() {
    return rand() / ((double) RAND_MAX + 1.0);
}

// Each rand() draw contributes log2(RAND_MAX + 1) bits (RAND_MAX + 1 is a
// power of two). Enough draws are combined to fill the 113 significand bits;
// rounding the last addition can reach 1.0, so map that to the largest
// real(16) value below 1.0.
LFORTRAN_API void _lfortran_qp_rand_num(lf_float128 *r) {
    const double radix = (double) RAND_MAX + 1.0;
    int bits_per_draw = 0;
    for (double m = radix; m > 1.0; m /= 2.0) bits_per_draw++;
    const int draws = (113 + bits_per_draw - 1) / bits_per_draw;
    const lf_float128 one = _lfortran_f128_from_int64(1);
    lf_float128 v = _lfortran_f128_from_int64(0);
    for (int i = 0; i < draws; i++) {
        v = _lfortran_f128_div(_lfortran_f128_add(v, _lfortran_f128_from_int64(rand())),
            _lfortran_f128_from_double(radix));
    }
    if (_lfortran_f128_cmp(v, one) < 0) {
        *r = v;
    } else {
        *r = _lfortran_f128_sub(one, _lfortran_f128_div(one,
            _lfortran_f128_from_double(ldexp(1.0, 113))));
    }
}

LFORTRAN_API int32_t _lfortran_int32_rand_num() {
    return rand();
}

LFORTRAN_API int64_t _lfortran_int64_rand_num() {
    return rand();
}

static int32_t _lfortran_seed_buffer[8] = {0};
static bool _lfortran_seed_initialized = false;

static void _lfortran_seed_buffer_init_repeatable(void) {
    for (int i = 0; i < 8; i++) {
        _lfortran_seed_buffer[i] = 0;
    }
    _lfortran_seed_initialized = true;
}

static void _lfortran_seed_buffer_init_random(void) {
    for (int i = 0; i < 8; i++) {
        _lfortran_seed_buffer[i] = rand();
    }
    _lfortran_seed_initialized = true;
}

// Seeds `srand()` from a mix of the current time and a call counter, then
// (re)fills `_lfortran_seed_buffer` with fresh values. Used both by
// `_lfortran_random_init(.false., ...)` and to lazily initialize the seed
// buffer the first time it is read (e.g. `random_seed(get=...)` called
// before any prior `put`/bare `random_seed()`), so a GET never observes the
// buffer's initial all-zero state.
static void _lfortran_seed_buffer_seed_from_time(void) {
    static unsigned int call_count = 0;
    unsigned int seed;
#if defined(_WIN32)
    seed = (unsigned int)clock() ^ (++call_count * 2654435761u);
#else
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) == 0) {
        seed = (unsigned int)(ts.tv_nsec) ^ (++call_count * 2654435761u);
    } else {
        seed = (unsigned int)time(NULL) ^ (++call_count * 2654435761u);
    }
#endif
    srand(seed);
    _lfortran_seed_buffer_init_random();
}

LFORTRAN_API bool _lfortran_random_init(bool repeatable, bool image_distinct) {
    if (repeatable) {
        srand(0);
        _lfortran_seed_buffer_init_repeatable();
    } else {
        _lfortran_seed_buffer_seed_from_time();
    }
    return false;
}

LFORTRAN_API int64_t _lfortran_random_seed(unsigned seed)
{
    srand(seed);
    // The seed array size is typically 8 elements because Fortran's RNG often uses a seed with a fixed length of 8 integers to ensure sufficient randomness and repeatability in generating sequences of random numbers.
    return 8;

}

LFORTRAN_API void _lfortran_random_seed_put_i32(int32_t value, int32_t index)
{
    if (index >= 1 && index <= 8) {
        _lfortran_seed_buffer[index - 1] = value;
    }
    if (index == 1) {
        srand((unsigned)value);
    }
    _lfortran_seed_initialized = true;
}

LFORTRAN_API int32_t _lfortran_random_seed_get_i32(int32_t index)
{
    if (!_lfortran_seed_initialized) {
        _lfortran_seed_buffer_seed_from_time();
    }
    if (index >= 1 && index <= 8) {
        return _lfortran_seed_buffer[index - 1];
    }
    return 0;
}

LFORTRAN_API int64_t _lpython_open(char *path, char *flags)
{
    FILE *fd;
    fd = fopen(path, flags);
    if (!fd)
    {
        printf("Error in opening the file!\n");
        perror(path);
        error_exit();
    }
    return (int64_t)fd;
}

#define MAXUNITS 1000

struct UNIT_FILE {
    int32_t unit;
    char* filename;
    FILE* filep;
    bool unit_file_bin;
    int access_id;
    bool read_access;
    bool write_access;
    int delim;
    bool blank_zero;  // true for 'blank="zero"', false for 'blank="null"'
    int32_t record_length;
    int sign_mode;  // 0=processor_defined, 1=plus, 2=suppress
    int decimal_mode; // 0=point, 1=comma
    int encoding; // 0=unknown, 1=UTF-8, 2=default
    int round_mode; // 0=processor_defined, 1=up, 2=down, 3=zero, 4=nearest, 5=compatible
    int pad_mode; // 1=YES (default), 0=NO
    // Pending bytes for sequential unformatted records (shared by all types).
    int32_t seq_unf_pending;
    int32_t seq_unf_record_len;
    bool seq_unf_in_record;
    // Set by ENDFILE or a READ that hit end of file: the unit is after the end-of-file record.
    bool after_endfile;
    // Set by a formatted non-advancing WRITE: its record is still open. The
    // record is completed by an advancing WRITE, or terminated when the unit
    // is repositioned (REWIND, BACKSPACE), reaches ENDFILE or is closed.
    bool pending_record;
    // Pending blank positions left by trailing positional edit descriptors
    // (nX, TR, T) in a non-advancing formatted WRITE. Written as spaces before
    // the next character transmitted to the same record; cleared when the
    // record ends without further content (F2018 13.8.1.1).
    int64_t pending_spaces;
    // The repeat r*c or r* (F2023 13.10.3.1) that the items of the current
    // list-directed READ are taking: the number of its values still to be
    // transferred, and its constant c, or NULL for the null values of r*.
    int64_t lf_list_dir_repeat_remaining;
    char *lf_list_dir_repeat_text;
    int64_t lf_list_dir_repeat_len;
    // The items an unformatted WRITE wrote to a record that a later WRITE of
    // the same statement completes (see _lfortran_file_write): only the call
    // that completes the record knows the length its record markers hold.
    char* unf_write_pending;
    size_t unf_write_pending_len;
    size_t unf_write_pending_cap;
    // Child I/O mode (for DTIO: suppress record terminators in child writes
    // and treat child formatted reads as nonadvancing).
    int32_t lf_child_io_mode;
    bool lf_child_consumed_newline;
    // See file_is_rereadable.
    bool rereadable;
    // Set by a CONVERT= that differs from the host byte order: unformatted
    // transfers reverse the bytes of every element and record marker.
    bool swap_bytes;
    // INQUIRE(POS=) on a formatted sequential unit counts the record
    // terminators before the position. When pos_nl_valid, the first
    // pos_nl_offset bytes hold pos_nl_count of them and end with a record
    // terminator (or pos_nl_offset is 0), so the next INQUIRE only scans the
    // bytes from there. Any statement that moves the unit backwards across
    // records (REWIND, BACKSPACE, ENDFILE, POS=, OPEN) clears it. The cache
    // assumes the prefix changes only through this unit: if another unit or
    // FILE* rewrites it, INQUIRE does not see that change.
    bool pos_nl_valid;
    int64_t pos_nl_offset;
    int64_t pos_nl_count;
    bool may_have_trailing_data;
    // Set by get_file_pointer_from_unit for a READ, cleared by the next WRITE:
    // C needs a file positioning call between the two.
    bool read_since_write;
};

static int32_t last_index_used = -1;

static struct UNIT_FILE unit_to_file[MAXUNITS];

// Locate the UNIT_FILE entry for a given unit number. Returns NULL if not
// connected.
static inline struct UNIT_FILE* find_unit(int32_t unit_num) {
    for (int i = 0; i <= last_index_used; i++) {
        if (unit_to_file[i].unit == unit_num) return &unit_to_file[i];
    }
    return NULL;
}

static void swap_element_bytes(void *p, size_t elem_size, size_t n) {
    unsigned char *b = (unsigned char *)p;
    for (size_t i = 0; i < n; i++, b += elem_size) {
        for (size_t lo = 0, hi = elem_size - 1; lo < hi; lo++, hi--) {
            unsigned char t = b[lo];
            b[lo] = b[hi];
            b[hi] = t;
        }
    }
}

static inline bool unit_swaps_bytes(int32_t unit_num) {
    struct UNIT_FILE *uf = find_unit(unit_num);
    return uf && uf->swap_bytes;
}

// fread() for unformatted data: n elements of elem_size bytes, converted from
// the byte order the unit was opened with. Character data must not use it.
static size_t unf_fread(void *p, size_t elem_size, size_t n, FILE *filep,
        int32_t unit_num) {
    size_t got = input_read(p, elem_size, n, filep);
    // Never true; it lets GCC see that p holds at most n elements.
    if (got > n) got = n;
    if (elem_size > 1 && unit_swaps_bytes(unit_num)) {
        swap_element_bytes(p, elem_size, got);
    }
    return got;
}

static inline void pos_nl_reset(struct UNIT_FILE *uf) {
    if (uf) uf->pos_nl_valid = false;
}

// Terminate the record a formatted non-advancing WRITE left open. A preceding
// BACKSPACE can leave the stream in read mode with the old record in its
// buffer, while the file has been truncated behind that buffer. Position the
// stream first: C11 7.21.5.3p7 requires a file positioning call between
// reading and writing an update stream, and the call also drops the stale
// input buffer and clears the end-of-file indicator, so the terminator cannot
// be followed by a read of the deleted record.
static void terminate_pending_record(struct UNIT_FILE *uf, FILE *filep) {
    if (uf) uf->pending_spaces = 0;
    if (!uf || !uf->pending_record || !filep) return;
    uf->pending_record = false;
    fseek(filep, 0, SEEK_CUR);
    fputc('\n', filep);
    fflush(filep);
    long pos = ftell(filep);
    if (pos >= 0) {
        (void)!ftruncate(lfortran_fileno(filep), pos);
        uf->may_have_trailing_data = false;
    }
    pos_nl_reset(uf);
}

// Prepare the file of a unit for a WRITE. Call this before the first byte is
// written.
//
// A WRITE to a sequential file makes its record the last one of the file
// (F2018 12.3.4.3), and an advancing WRITE to a formatted stream file does the
// same: `ends_file` is true for them. If the unit was positioned since the last
// WRITE, records can follow, and they are removed. An unformatted stream file
// keeps what follows.
//
// A READ can have left the stream in read mode with the following data in its
// buffer, so position the stream first (see terminate_pending_record). This
// writes out the buffer, so it is not done when no READ came since the last
// WRITE and there is nothing to remove.
static void begin_file_write(int32_t unit_num, FILE *filep, bool ends_file) {
    struct UNIT_FILE *uf = find_unit(unit_num);
    if (!uf || uf->filep != filep || uf->access_id == 2) return;
    if (filep == stdout || filep == stderr) return;
    bool unformatted_stream = uf->access_id == 1 && uf->unit_file_bin;
    bool truncate = ends_file && !unformatted_stream
        && uf->may_have_trailing_data;
    if (!truncate && !uf->read_since_write) return;
    fseek(filep, 0, SEEK_CUR);
    uf->read_since_write = false;
    if (!truncate) return;
    long pos = ftell(filep);
    if (pos >= 0) {
        (void)!ftruncate(lfortran_fileno(filep), pos);
    }
    uf->may_have_trailing_data = false;
}

static void unf_write_pending_free(struct UNIT_FILE *uf) {
    internal_free(uf->unf_write_pending);
    uf->unf_write_pending = NULL;
    uf->unf_write_pending_len = 0;
    uf->unf_write_pending_cap = 0;
}

// Discard the items of a record that an unformatted WRITE left open, when an
// error condition terminates the statement or the unit is repositioned, so
// that they can never become part of a later record.
static void unf_write_pending_discard(int32_t unit_num) {
    struct UNIT_FILE *uf = find_unit(unit_num);
    if (uf) unf_write_pending_free(uf);
}

static inline void seq_unf_state_reset(struct UNIT_FILE *uf) {
    if (!uf) return;
    uf->seq_unf_pending = 0;
    uf->seq_unf_record_len = 0;
    uf->seq_unf_in_record = false;
    uf->after_endfile = false;
}

// Begin reading from a sequential unformatted record if not already in one.
// All the items of a READ statement come from this record, which
// _lfortran_empty_read finishes at the end of the statement.
// Returns 0 on success, -1 on EOF, 1 on error.
static inline int seq_unf_begin_record(int32_t unit_num, FILE* filep) {
    struct UNIT_FILE *uf = find_unit(unit_num);
    if (!uf) return 1;
    if (!uf->seq_unf_in_record) {
        int32_t marker = 0;
        if (unf_fread(&marker, sizeof(int32_t), 1, filep, unit_num) != 1) {
            if (!input_eof(filep)) return 1;
            uf->after_endfile = true;
            return -1;
        }
        if (marker < 0) return 1;
        uf->seq_unf_pending = marker;
        uf->seq_unf_record_len = marker;
        uf->seq_unf_in_record = true;
    }
    return 0;
}

static inline void list_dir_state_reset(struct UNIT_FILE *uf) {
    if (!uf) return;
    uf->lf_list_dir_repeat_remaining = 0;
    internal_free(uf->lf_list_dir_repeat_text);
    uf->lf_list_dir_repeat_text = NULL;
    uf->lf_list_dir_repeat_len = 0;
}

// The list-directed state of READ(*, *), which reads the standard input
// without a unit_to_file entry.
static struct UNIT_FILE stdin_list_dir_state;

// The entry that holds the list-directed state of the READs on `unit_num`.
static struct UNIT_FILE *list_dir_unit(int32_t unit_num) {
    return unit_num == -1 ? &stdin_list_dir_state : find_unit(unit_num);
}

// Whether a record can be read again by seeking back to its start, which
// formatted READ does to measure the record and to tab within it (T, TL).
// Only a regular file can: a terminal on macOS reports a successful ftell
// and fseek, but the seek discards the line stdio has buffered and the
// terminal cannot send it again.
static bool file_is_rereadable(FILE *file)
{
    if (!file) return false;
#if defined(_WIN32)
    struct _stat st;
    return _fstat(_fileno(file), &st) == 0 && (st.st_mode & _S_IFMT) == _S_IFREG;
#else
    struct stat st;
    return fstat(fileno(file), &st) == 0 && S_ISREG(st.st_mode);
#endif
}

// stdin is checked once: what it is connected to does not change.
static bool stdin_is_rereadable(void)
{
    if (stdin_provider) return false;
    static int rereadable = -1;
    if (rereadable < 0) rereadable = file_is_rereadable(stdin);
    return rereadable;
}

// Pre-connect standard Fortran units at program startup.
// The Fortran standard requires INPUT_UNIT, OUTPUT_UNIT, ERROR_UNIT to be
// pre-connected, but their values are processor-dependent. Units 5/6/0 are
// a widely-used convention (gfortran, ifort, etc.) for legacy compatibility.
static bool _lfortran_standard_units_initialized = false;

static void reset_stdin_units(void) {
    list_dir_state_reset(&stdin_list_dir_state);
    if (!_lfortran_standard_units_initialized) return;
    for (int i = 0; i <= last_index_used; i++) {
        if (unit_to_file[i].filep == stdin) {
            list_dir_state_reset(&unit_to_file[i]);
            unit_to_file[i].after_endfile = false;
        }
    }
}

static void _lfortran_init_standard_units(void) {
    if (_lfortran_standard_units_initialized) return;
    _lfortran_standard_units_initialized = true;
    // Unit 5: stdin (read-only, formatted, sequential)
    unit_to_file[0].unit = 5;
    unit_to_file[0].filename = NULL;
    unit_to_file[0].filep = stdin;
    unit_to_file[0].unit_file_bin = false;
    unit_to_file[0].access_id = 0;  // sequential
    unit_to_file[0].read_access = true;
    unit_to_file[0].write_access = false;
    unit_to_file[0].delim = 0;
    unit_to_file[0].blank_zero = false;
    unit_to_file[0].sign_mode = 0;  // processor_defined
    unit_to_file[0].decimal_mode = 0; // point
    unit_to_file[0].encoding = 0; // unknown
    unit_to_file[0].round_mode = 0; // processor_defined
    unit_to_file[0].pad_mode = 1;
    unit_to_file[0].rereadable = stdin_provider
        ? file_is_rereadable(stdin) : stdin_is_rereadable();

    // Unit 6: stdout (write-only, formatted, sequential)
    unit_to_file[1].unit = 6;
    unit_to_file[1].filename = NULL;
    unit_to_file[1].filep = stdout;
    unit_to_file[1].unit_file_bin = false;
    unit_to_file[1].access_id = 0;  // sequential
    unit_to_file[1].read_access = false;
    unit_to_file[1].write_access = true;
    unit_to_file[1].delim = 0;
    unit_to_file[1].blank_zero = false;
    unit_to_file[1].sign_mode = 0;  // processor_defined
    unit_to_file[1].decimal_mode = 0; // point
    unit_to_file[1].encoding = 0; // unknown
    unit_to_file[1].round_mode = 0; // processor_defined
    unit_to_file[1].pad_mode = 1;

    // Unit 0: stderr (write-only, formatted, sequential)
    unit_to_file[2].unit = 0;
    unit_to_file[2].filename = NULL;
    unit_to_file[2].filep = stderr;
    unit_to_file[2].unit_file_bin = false;
    unit_to_file[2].access_id = 0;  // sequential
    unit_to_file[2].read_access = false;
    unit_to_file[2].write_access = true;
    unit_to_file[2].delim = 0;
    unit_to_file[2].blank_zero = false;
    unit_to_file[2].sign_mode = 0;  // processor_defined
    unit_to_file[2].decimal_mode = 0; // point
    unit_to_file[2].encoding = 0; // unknown
    unit_to_file[2].round_mode = 0; // processor_defined
    unit_to_file[2].pad_mode = 1;

    last_index_used = 2;
}

static void write_spaces_to_file(FILE* filep, int64_t count) {
    if (!filep || count <= 0) return;
    static const char spaces[] =
        "                                                                ";
    const size_t chunk_cap = sizeof(spaces) - 1;
    while (count > 0) {
        size_t chunk = (count > (int64_t)chunk_cap) ? chunk_cap : (size_t)count;
        fwrite(spaces, 1, chunk, filep);
        count -= (int64_t)chunk;
    }
}

static void flush_pending_spaces_before_write(int32_t unit_num, FILE* filep,
        bool has_data, bool starts_with_newline) {
    if (!has_data) return;
    _lfortran_init_standard_units();
    struct UNIT_FILE *uf = find_unit(unit_num);
    if (!uf || uf->filep != filep || uf->pending_spaces <= 0) return;
    int64_t spaces = uf->pending_spaces;
    uf->pending_spaces = 0;
    if (!starts_with_newline) {
        write_spaces_to_file(filep, spaces);
    }
}

static void update_pending_spaces_after_write(int32_t unit_num, FILE* filep,
        bool record_terminated, int64_t trailing_spaces) {
    _lfortran_init_standard_units();
    struct UNIT_FILE *uf = find_unit(unit_num);
    if (!uf || uf->filep != filep) return;
    if (record_terminated) {
        uf->pending_spaces = 0;
    } else if (trailing_spaces > 0) {
        uf->pending_spaces += trailing_spaces;
    }
}

LFORTRAN_API void _lfortran_set_child_io(int32_t unit_num, int32_t is_child) {
    _lfortran_init_standard_units();
    struct UNIT_FILE *uf = find_unit(unit_num);
    if (!uf) return;
    if (is_child) {
        uf->lf_child_io_mode++;
    } else if (uf->lf_child_io_mode > 0) {
        uf->lf_child_io_mode--;
    }
}

LFORTRAN_API void _lfortran_file_write_newline(int32_t unit_num) {
    if (dtio_find_capture_frame(unit_num) != NULL) {
        // A child data transfer statement does not end the record of its
        // parent statement.
        return;
    }
    _lfortran_init_standard_units();
    bool unit_file_bin;
    int access_id;
    bool write_access;
    int delim;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin,
        &access_id, NULL, &write_access, &delim, NULL, NULL, NULL,
        NULL, NULL, NULL, NULL);
    struct UNIT_FILE *uf = find_unit(unit_num);
    if (uf && uf->lf_child_io_mode > 0) {
        // Still inside an enclosing parent DTIO statement.
        return;
    }
    if (unit_file_bin) {
        if (filep && access_id == 0 && uf) {
            bool swap = unit_swaps_bytes(unit_num);
            size_t pending_len = uf->unf_write_pending_len;
            int32_t record_marker = (int32_t)pending_len;
            if (swap) {
                swap_element_bytes(&record_marker, sizeof(record_marker), 1);
            }
            begin_file_write(unit_num, filep, true);
            fwrite(&record_marker, sizeof(record_marker), 1, filep);
            if (pending_len > 0) {
                fwrite(uf->unf_write_pending, 1, pending_len, filep);
            }
            unf_write_pending_free(uf);
            fwrite(&record_marker, sizeof(record_marker), 1, filep);
        } else if (uf) {
            unf_write_pending_free(uf);
        }
        return;
    }
    if (!filep) {
        filep = stdout;
    }
    if (uf) {
        uf->pending_record = false;
        uf->pending_spaces = 0;
    }
    begin_file_write(unit_num, filep, true);
    fprintf(filep, "\n");
}

// Count the record terminators in [start, end_pos) of fp, adding them to
// *count and setting *last_end to the offset just after the last one.
// Returns false if fewer than end_pos - start bytes could be read.
static bool count_newlines_from(FILE *fp, long start, long end_pos,
        int64_t *count, int64_t *last_end) {
    for (long i = start; i < end_pos; i++) {
        int ch = input_getc(fp);
        if (ch == EOF) return false;
        if (ch == '\n') {
            (*count)++;
            *last_end = i + 1;
        }
    }
    return true;
}

// Number of record terminators before end_pos. uf caches the count up to the
// last terminator found, so that INQUIRE(POS=) after every WRITE of a loop
// does not rescan the whole file each time.
static int32_t count_newlines_up_to(struct UNIT_FILE *uf, FILE *fp, long end_pos) {
    long saved = ftell(fp);
    bool cacheable = uf != NULL && !provided_stdin(fp);
    if (cacheable && uf->pos_nl_valid && end_pos >= uf->pos_nl_offset
            && fseek(fp, (long)uf->pos_nl_offset, SEEK_SET) == 0) {
        int64_t count = uf->pos_nl_count, last_end = uf->pos_nl_offset;
        if (count_newlines_from(fp, (long)uf->pos_nl_offset, end_pos,
                &count, &last_end)) {
            uf->pos_nl_offset = last_end;
            uf->pos_nl_count = count;
            fseek(fp, saved, SEEK_SET);
            return (int32_t)count;
        }
    }
    pos_nl_reset(uf);
    bool seek_ok = fseek(fp, 0, SEEK_SET) == 0;
    int64_t count = 0, last_end = 0;
    if (count_newlines_from(fp, 0, end_pos, &count, &last_end)
            && cacheable && seek_ok && end_pos >= 0) {
        uf->pos_nl_valid = true;
        uf->pos_nl_offset = last_end;
        uf->pos_nl_count = count;
    }
    fseek(fp, saved, SEEK_SET);
    return (int32_t)count;
}

static void store_unit_file(int32_t unit_num, char* filename, FILE* filep, bool unit_file_bin, int access_id, bool read_access, bool write_access, int delim, bool blank_zero, int32_t record_length, int sign_mode, int decimal_mode, int encoding, int round_mode, int pad_mode) {
    _lfortran_init_standard_units();
    for( int i = 0; i <= last_index_used; i++ ) {
        if( unit_to_file[i].unit == unit_num ) {
            // Update existing entry - only update filename if explicitly provided (not NULL)
            if (filename != NULL) {
                unit_to_file[i].filename = filename;
            }
            unit_to_file[i].filep = filep;
            unit_to_file[i].unit_file_bin = unit_file_bin;
            unit_to_file[i].access_id = access_id;
            unit_to_file[i].read_access = read_access;
            unit_to_file[i].write_access = write_access;
            unit_to_file[i].delim = delim;
            unit_to_file[i].blank_zero = blank_zero;
            unit_to_file[i].record_length = record_length;
            unit_to_file[i].sign_mode = sign_mode;
            unit_to_file[i].decimal_mode = decimal_mode;
            unit_to_file[i].encoding = encoding;
            unit_to_file[i].round_mode = round_mode;
            unit_to_file[i].pad_mode = pad_mode;
            unit_to_file[i].rereadable = file_is_rereadable(filep);
            unit_to_file[i].swap_bytes = false;
            unit_to_file[i].pending_record = false;
            unit_to_file[i].pending_spaces = 0;
            unit_to_file[i].may_have_trailing_data = true;
            unit_to_file[i].lf_child_io_mode = 0;
            unit_to_file[i].lf_child_consumed_newline = false;
            unf_write_pending_free(&unit_to_file[i]);
            seq_unf_state_reset(&unit_to_file[i]);
            list_dir_state_reset(&unit_to_file[i]);
            pos_nl_reset(&unit_to_file[i]);
            return;  // Don't add duplicate entry
        }
    }
    // Add new entry
    last_index_used += 1;
    if( last_index_used >= MAXUNITS ) {
        printf("Only %d units can be opened for now\n.", MAXUNITS);
        error_exit();
    }
    unit_to_file[last_index_used].unit = unit_num;
    unit_to_file[last_index_used].filename = filename;
    unit_to_file[last_index_used].filep = filep;
    unit_to_file[last_index_used].unit_file_bin = unit_file_bin;
    unit_to_file[last_index_used].access_id = access_id;
    unit_to_file[last_index_used].read_access = read_access;
    unit_to_file[last_index_used].write_access = write_access;
    unit_to_file[last_index_used].delim = delim;
    unit_to_file[last_index_used].blank_zero = blank_zero;
    unit_to_file[last_index_used].record_length = record_length;
    unit_to_file[last_index_used].sign_mode = sign_mode;
    unit_to_file[last_index_used].decimal_mode = decimal_mode;
    unit_to_file[last_index_used].encoding = encoding;
    unit_to_file[last_index_used].round_mode = round_mode;
    unit_to_file[last_index_used].pad_mode = pad_mode;
    unit_to_file[last_index_used].rereadable = file_is_rereadable(filep);
    unit_to_file[last_index_used].may_have_trailing_data = true;
    unit_to_file[last_index_used].swap_bytes = false;
    unit_to_file[last_index_used].pending_record = false;
    unit_to_file[last_index_used].pending_spaces = 0;
    unit_to_file[last_index_used].unf_write_pending = NULL;
    unit_to_file[last_index_used].unf_write_pending_len = 0;
    unit_to_file[last_index_used].unf_write_pending_cap = 0;
    unit_to_file[last_index_used].lf_child_io_mode = 0;
    unit_to_file[last_index_used].lf_child_consumed_newline = false;
    seq_unf_state_reset(&unit_to_file[last_index_used]);
    list_dir_state_reset(&unit_to_file[last_index_used]);
    pos_nl_reset(&unit_to_file[last_index_used]);
}

// Emscripten's stdin is a character device whose read() keeps filling the
// caller's buffer (up to 1024 bytes), so a buffered stdio stream swallows
// the newline that terminates the Fortran record: any stdio operation on
// stdin (fgets, fgetc, scanf) pays for it, interactive READ statements
// then ask for more input and only finish at end of file (a browser then
// re-prompts forever).  Line buffering does not fix it: for an input
// stream it still fills the whole buffer before returning.  Read stdin
// one character at a time instead.  Every standard-input read path must
// call this before touching stdin.  The call sites are lazy on purpose:
// a runtime-startup hook would also work, but it would force character
// mode on every program, including those that never do an interactive
// read and could otherwise keep bulk reads buffered.
static void use_stdin_char_mode(void)
{
    if (stdin_provider) return;
#if defined(__EMSCRIPTEN__)
    static int done;
    // The runtime is not threaded, but an atomic exchange documents and
    // future-proofs the one-shot initialization of setvbuf().
    if (!__atomic_exchange_n(&done, 1, __ATOMIC_RELAXED)) {
        setvbuf(stdin, NULL, _IONBF, 0);
    }
    // A 0-byte read on this target is not necessarily end of file:
    // Emscripten reports end-of-line this way when stdin is served one
    // line per read() (interactive use), and the next line simply has
    // not arrived yet.  But stdio latches the EOF indicator, so the
    // following READ would then fail without asking for more input.
    // Drop any stale latch here, at the start of every stdin transfer:
    // genuine EOF re-reports on the next read.
    clearerr(stdin);
#endif
}

// The connection of a unit. Pass `read_access` for a READ, which must check it:
// the unit then counts as read (see read_since_write). A WRITE and an INQUIRE
// pass NULL.
static FILE* get_file_pointer_from_unit(int32_t unit_num, bool *unit_file_bin, int *access_id, bool *read_access, bool *write_access, int *delim, bool *blank_zero, int32_t *recl, int *sign_mode, int *decimal_mode, int *encoding_mode, int *round_mode, int *pad_mode) {
    _lfortran_init_standard_units();
    // Initialize all output params to safe defaults for unconnected units
    if (unit_file_bin) *unit_file_bin = false;
    if (access_id) *access_id = -1;
    if (read_access) *read_access = true;
    if (write_access) *write_access = true;
    if (delim) *delim = 0;
    if (blank_zero) *blank_zero = false;
    if (recl) *recl = 0;
    if (sign_mode) *sign_mode = 0;
    if (decimal_mode) *decimal_mode = 0;
    if (encoding_mode) *encoding_mode = 0;
    if (round_mode) *round_mode = 0;
    if (pad_mode) *pad_mode = 1;
    for( int i = 0; i <= last_index_used; i++ ) {
        if( unit_to_file[i].unit == unit_num ) {
            if (unit_file_bin) *unit_file_bin = unit_to_file[i].unit_file_bin;
            if (access_id) *access_id = unit_to_file[i].access_id;
            if (read_access) {
                *read_access = unit_to_file[i].read_access;
                unit_to_file[i].read_since_write = true;
            }
            if (write_access) *write_access = unit_to_file[i].write_access;
            if (delim) *delim =  unit_to_file[i].delim;
            if (blank_zero) *blank_zero = unit_to_file[i].blank_zero;
            if (recl) *recl = unit_to_file[i].record_length;
            if (sign_mode) *sign_mode = unit_to_file[i].sign_mode;
            if (decimal_mode) *decimal_mode = unit_to_file[i].decimal_mode;
            if (encoding_mode) *encoding_mode = unit_to_file[i].encoding;
            if (round_mode) *round_mode = unit_to_file[i].round_mode;
            if (pad_mode) *pad_mode = unit_to_file[i].pad_mode;
            FILE *connected_file = unit_to_file[i].filep;
            if (connected_file == stdin) {
                // The preconnected input unit (5) reads through stdin.
                use_stdin_char_mode();
            }
            return connected_file;
        }
    }
    return NULL;
}

static char* get_file_name_from_unit(int32_t unit_num, bool *unit_file_bin) {
    _lfortran_init_standard_units();
    *unit_file_bin = false;
    for (int i = 0; i <= last_index_used; i++) {
        if (unit_to_file[i].unit == unit_num) {
            *unit_file_bin = unit_to_file[i].unit_file_bin;
            return unit_to_file[i].filename;
        }
    }
    return NULL;
}

static void remove_from_unit_to_file(int32_t unit_num) {
    int index = -1;
    for( int i = 0; i <= last_index_used; i++ ) {
        if( unit_to_file[i].unit == unit_num ) {
            index = i;
            break;
        }
    }
    if( index == -1 ) {
        return ;
    }
    list_dir_state_reset(&unit_to_file[index]);
    unf_write_pending_free(&unit_to_file[index]);
    for( int i = index; i < last_index_used; i++ ) {
        unit_to_file[i] = unit_to_file[i + 1];
    }
    // The last entry was copied down, and the copy owns its repeat text.
    unit_to_file[last_index_used].lf_list_dir_repeat_text = NULL;
    last_index_used -= 1;
}

// Connects a new unit to a temporary file, for reading and writing, and
// returns it in `unit`. A READ from an internal file that calls a defined
// input procedure copies the records of the internal file to it, for the
// child READ statements of the procedure to read them through the unit
// (F2023 12.6.4.8.3).
LFORTRAN_API void _lfortran_dtio_internal_read_connect(int32_t* unit) {
    _lfortran_init_standard_units();
    // Below the units that NEWUNIT= returns (-10 to -1000)
    int32_t u = -1001;
    while (find_unit(u) != NULL) u--;
    FILE* filep = tmpfile();
    if (filep == NULL) {
        fprintf(stderr, "Error: cannot create the temporary file through "
            "which a defined input procedure reads an internal file\n");
        exit(1);
    }
    store_unit_file(u, NULL, filep, false, 0, true, true, 0, false, 0, 0,
        0, 0, 0, 1);
    *unit = u;
}

// Rewinds the unit of `_lfortran_dtio_internal_read_connect` once the records
// are copied to it, for the child READ statements to read them.
LFORTRAN_API void _lfortran_dtio_internal_read_rewind(int32_t* unit) {
    _lfortran_rewind(*unit, NULL, NULL, 0);
}

// Skips leading blanks (including blank records) on `unit` before a
// list-directed defined input procedure is called (F2023 13.10.3.1).
// `report_flags` bit 0 allows returning EOF (`*iostat = -1`, i.e. IOSTAT=/END=);
// bit 1 allows returning error (`*iostat = 1`, i.e. IOSTAT=/ERR=). Otherwise
// EOF or error stops with a runtime error. Sets `*iostat = 0` when ready.
LFORTRAN_API void _lfortran_dtio_list_directed_skip_blanks(
        int32_t* unit, int32_t* iostat, int32_t* report_flags) {
    int32_t unit_num = *unit;
    bool report_eof = (*report_flags & 1) != 0;
    bool report_err = (*report_flags & 2) != 0;
    FILE* filep = NULL;
    bool read_access = true;
    if (unit_num == -1) {
        _lfortran_init_standard_units();
        use_stdin_char_mode();
        filep = stdin;
    } else {
        filep = get_file_pointer_from_unit(unit_num, NULL, NULL, &read_access,
            NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    }
    if (filep == NULL || !read_access) {
        if (report_err) {
            *iostat = 1;
            return;
        }
        fprintf(stderr, "Runtime error: Unit %d is not connected for reading\n",
            unit_num);
        error_exit();
    }
    int c;
    while ((c = input_getc(filep)) != EOF && isspace((unsigned char)c)) {}
    if (c == EOF) {
        if (input_eof(filep)) {
            if (report_eof) {
                *iostat = -1;
                return;
            }
            fprintf(stderr, "Runtime error: End of file\n");
            error_exit();
        }
        if (report_err) {
            *iostat = 1;
            return;
        }
        fprintf(stderr, "Runtime error: Error reading from unit %d\n", unit_num);
        error_exit();
    }
    input_ungetc(c, filep);
    *iostat = 0;
}

static void _lfortran_close_all_units(void) {
    const size_t scratch_prefix_len = strlen(scratch_prefix);
    for (int i = 0; i <= last_index_used; i++) {
        // Close first. remove() of a file that is still open fails on Windows.
        if (unit_to_file[i].filep != NULL &&
            unit_to_file[i].filep != stdin &&
            unit_to_file[i].filep != stdout &&
            unit_to_file[i].filep != stderr) {
            fclose(unit_to_file[i].filep);
            unit_to_file[i].filep = NULL;
        }
        if (unit_to_file[i].filename != NULL) {
            // Delete scratch files at program termination
            if (strncmp(unit_to_file[i].filename, scratch_prefix,
                        scratch_prefix_len) == 0) {
                remove(unit_to_file[i].filename);
            }
            internal_free(unit_to_file[i].filename);
            unit_to_file[i].filename = NULL;
        }
        list_dir_state_reset(&unit_to_file[i]);
    }
    list_dir_state_reset(&stdin_list_dir_state);
}

// Mersenne Twister (MT19937) for generating unique file IDs.
// Separate from the C rand()/srand() used by Fortran random_number().
#define MT_N 624
#define MT_M 397
#define MT_MATRIX_A   0x9908b0dfUL
#define MT_UPPER_MASK 0x80000000UL
#define MT_LOWER_MASK 0x7fffffffUL

static uint32_t mt_state[MT_N];
static int mt_index = MT_N + 1;

static void mt_seed(uint32_t seed) {
    mt_state[0] = seed;
    for (int i = 1; i < MT_N; i++) {
        mt_state[i] = 1812433253UL * (mt_state[i-1] ^ (mt_state[i-1] >> 30)) + i;
    }
    mt_index = MT_N;
}

static uint32_t mt_rand(void) {
    if (mt_index >= MT_N) {
        if (mt_index > MT_N) {
            // Seed from clock XORed with a stack address for cross-process uniqueness
            uintptr_t addr = (uintptr_t)&addr;
            mt_seed((uint32_t)clock() ^ (uint32_t)(addr >> 4));
        }
        for (int i = 0; i < MT_N; i++) {
            uint32_t y = (mt_state[i] & MT_UPPER_MASK) | (mt_state[(i+1) % MT_N] & MT_LOWER_MASK);
            mt_state[i] = mt_state[(i + MT_M) % MT_N] ^ (y >> 1);
            if (y & 1) mt_state[i] ^= MT_MATRIX_A;
        }
        mt_index = 0;
    }
    uint32_t y = mt_state[mt_index++];
    y ^= (y >> 11);
    y ^= (y <<  7) & 0x9d2c5680UL;
    y ^= (y << 15) & 0xefc60000UL;
    y ^= (y >> 18);
    return y;
}

// Note: The length 25 was chosen to be at least as good as UUID
//       which has 32 hex digits (36^24 < 16^32 < 36^25).
#define ID_LEN 25
static void get_unique_ID(char buffer[ID_LEN + 1]) {
    const char v[36] = "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789";
    for (int i = 0; i < ID_LEN; i++) {
        int index = mt_rand() % 36;
        buffer[i] = v[index];
    }
    buffer[ID_LEN] = '\0';
}

static void
trim_trailing_spaces(char** str, int64_t* len, bool init)
{
    if (!init)
        return;  // If the string is initialized manually, we do not trim it
    int64_t i = 0;
    int64_t last_non_space = -1;
    while (i < *len && (*str)[i] != '\0') {
        if (!isspace((unsigned char) (*str)[i])) {
            last_non_space = i;
        }
        i++;
    }
    *len = last_non_space + 1;
}

/*
    -- Converts (Fortran-style string) INTO (C-style string). --
    Simply adds a null-character at the end.
*/
static char* to_c_string(const fchar* src, int64_t len)
{   
    lfortran_assert(!(len < 0), "Invalid Length")
    char* buf = (char*) internal_malloc(len + 1);
    if (!buf) lfortran_error("Compiler Internal Error : Couldn't allocate memory");
    memcpy(buf, src, len);
    buf[len] = '\0';
    return buf;
}

static void
pad_with_spaces(char* dest, int64_t orig_len, int64_t total_len)
{
    for (int64_t i = orig_len; i < total_len; i++) {
        dest[i] = ' ';
    }
}

// Fortran STATUS/FILE strings are not terminated and may be blank-padded.
// `word` must already be lowercase.
static bool fortran_str_eq(const char *s, int64_t len, const char *word)
{
    if (s == NULL || word == NULL || len < 0) {
        return false;
    }
    while (len > 0 && isspace((unsigned char)s[len - 1])) {
        len--;
    }
    size_t word_len = strlen(word);
    if ((size_t)len != word_len) {
        return false;
    }
    for (int64_t i = 0; i < len; i++) {
        if (tolower((unsigned char)s[i]) != (unsigned char)word[i]) {
            return false;
        }
    }
    return true;
}

#ifdef LFORTRAN_READAHEAD
/*
 A stream file opened for reading only is read through a window of segments
 that helper threads fill ahead of the reader, once the reader has read
 sequentially for a while. A program that reads a large file in small pieces
 (a model of many gigabytes, in 64 KiB pieces, say) then copies from the page
 cache on several cores while the reader works on the pieces it has, instead
 of waiting for one core to copy everything and one system call for every
 piece. A file that is read in a few small reads costs no thread.
*/
enum { RA_SEGMENT_BYTES = 1 << 18, RA_SEGMENTS = 32, RA_WORKERS = 4,
    RA_ENGAGE_BYTES = 1 << 20 };
enum { RA_FREE = 0, RA_QUEUED, RA_FILLING, RA_READY };

typedef struct ra_segment {
    int64_t start;
    int64_t length;
    int state;
} ra_segment;

typedef struct ra_file {
    int fd;
    int64_t size;
    int64_t pos;
    // The bytes read one after the other so far.
    int64_t sequential;
    // The segment the last read copied from, which is ready and which only
    // the reader frees: a read inside it needs no lock.
    int64_t cur_start;
    int64_t cur_end;
    int cur_segment;
    char *memory;
    ra_segment segments[RA_SEGMENTS];
    // The window holds the segments from `first`, `count` of them, which
    // follow each other in the file; the next one starts at `next_start`.
    int first;
    int count;
    int64_t next_start;
    int active;
    FILE *fp;
} ra_file;

// The helper threads serve every file with a window, and live until the
// program ends. `ra_lock` guards the windows and the list of those files.
enum { RA_MAX_FILES = 64 };
static pthread_mutex_t ra_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t ra_work = PTHREAD_COND_INITIALIZER;
static pthread_cond_t ra_done = PTHREAD_COND_INITIALIZER;
static ra_file *ra_files[RA_MAX_FILES];
static int ra_workers = 0;
// Memory of a window whose file was closed, kept for the next one.
static char *ra_spare = NULL;

static ssize_t ra_pread(int fd, char *buffer, int64_t length, int64_t offset)
{
    int64_t done = 0;
    while (done < length) {
        ssize_t n = pread(fd, buffer + done, (size_t)(length - done),
            (off_t)(offset + done));
        if (n < 0) {
            if (errno == EINTR) continue;
            return -1;
        }
        if (n == 0) break;
        done += n;
    }
    return (ssize_t)done;
}

static void *ra_worker(void *arg)
{
    (void)arg;
    pthread_mutex_lock(&ra_lock);
    for (;;) {
        ra_file *f = NULL;
        int found = -1;
        for (int j = 0; j < RA_MAX_FILES && found < 0; j++) {
            if (!ra_files[j]) continue;
            for (int i = 0; i < ra_files[j]->count && found < 0; i++) {
                int k = (ra_files[j]->first + i) % RA_SEGMENTS;
                if (ra_files[j]->segments[k].state == RA_QUEUED) {
                    found = k;
                    f = ra_files[j];
                }
            }
        }
        if (found < 0) {
            pthread_cond_wait(&ra_work, &ra_lock);
            continue;
        }
        ra_segment *seg = &f->segments[found];
        seg->state = RA_FILLING;
        int64_t start = seg->start, length = seg->length;
        pthread_mutex_unlock(&ra_lock);
        ssize_t n = ra_pread(f->fd, f->memory + (size_t)found*RA_SEGMENT_BYTES,
            length, start);
        pthread_mutex_lock(&ra_lock);
        seg->length = n < 0 ? 0 : n;
        seg->state = RA_READY;
        pthread_cond_broadcast(&ra_done);
    }
    return NULL;
}


// A read of at least PAR_READ_BYTES goes straight to the caller's buffer with
// PAR_READ_THREADS threads, each reading its own part of the range: a single
// core copies from the page cache at 5-10 GB/s, and into memory that is not
// yet mapped (the first touch of a managed GPU array, say) at less. The
// number of threads is LFORTRAN_READ_THREADS (1 turns this off).
enum { PAR_READ_BYTES = 1 << 20, PAR_READ_PART = 512 << 10,
    PAR_READ_THREADS = 8, PAR_READ_MAX = 64 };

typedef struct par_read_part {
    int fd;
    char *buffer;
    int64_t length;
    int64_t offset;
    ssize_t result;
} par_read_part;

static void *par_read_main(void *arg)
{
    par_read_part *p = (par_read_part*)arg;
    p->result = ra_pread(p->fd, p->buffer, p->length, p->offset);
    return NULL;
}

static int par_read_threads(void)
{
    static int threads = 0;
    if (threads == 0) {
        const char *value = getenv("LFORTRAN_READ_THREADS");
        threads = value && value[0] ? atoi(value) : PAR_READ_THREADS;
        if (threads < 1) threads = 1;
        if (threads > PAR_READ_MAX) threads = PAR_READ_MAX;
    }
    return threads;
}

// Reads `length` bytes at `offset` of `fd` into `buffer`; returns the number
// of bytes read, or -1.
static ssize_t par_pread(int fd, char *buffer, int64_t length, int64_t offset)
{
    int threads = par_read_threads();
    if (threads > length / PAR_READ_PART) threads = (int)(length / PAR_READ_PART);
    if (threads < 1) threads = 1;
    int64_t part = (length / threads + 4095) & ~(int64_t)4095;
    par_read_part parts[PAR_READ_MAX];
    pthread_t ids[PAR_READ_MAX];
    int started[PAR_READ_MAX];
    int n = 0;
    for (int64_t start = 0; start < length; start += part, n++) {
        parts[n].fd = fd;
        parts[n].buffer = buffer + start;
        parts[n].length = length - start < part ? length - start : part;
        parts[n].offset = offset + start;
        parts[n].result = -1;
    }
    for (int i = 1; i < n; i++) {
        started[i] = pthread_create(&ids[i], NULL, par_read_main, &parts[i]) == 0;
    }
    par_read_main(&parts[0]);
    int64_t total = 0;
    int failed = parts[0].result < 0;
    for (int i = 1; i < n; i++) {
        if (started[i]) pthread_join(ids[i], NULL);
        else par_read_main(&parts[i]);
        if (parts[i].result < 0) failed = 1;
    }
    for (int i = 0; i < n; i++) {
        if (parts[i].result < 0) break;
        total += parts[i].result;
        if (parts[i].result < parts[i].length) break;
    }
    return failed && total == 0 ? -1 : (ssize_t)total;
}


typedef struct par_fill_context {
    int fd;
    int64_t offset;
} par_fill_context;

// The reader the GPU runtime fills an array with (lfortran_gpu_cuda.c).
static int64_t par_fill(void *context, char *buffer, int64_t n, int64_t offset)
{
    par_fill_context *c = (par_fill_context*)context;
    return par_pread(c->fd, buffer, n, c->offset + offset);
}

typedef int64_t (*gpu_fill_function)(void *dst, int64_t length,
    int64_t (*fill)(void *context, char *buffer, int64_t n, int64_t offset),
    void *context);
// Set by the GPU runtime of a program that has one, when it starts.
static gpu_fill_function gpu_fill_managed = NULL;

LFORTRAN_API void _lfortran_set_gpu_fill(gpu_fill_function function)
{
    gpu_fill_managed = function;
}

// Every stream file opened through a window, by its FILE: a big read finds
// the file it reads from here.
static ra_file *ra_open_files[RA_MAX_FILES];

static void ra_register(ra_file *f)
{
    pthread_mutex_lock(&ra_lock);
    for (int j = 0; j < RA_MAX_FILES; j++) {
        if (!ra_open_files[j]) {
            ra_open_files[j] = f;
            break;
        }
    }
    pthread_mutex_unlock(&ra_lock);
}

static void ra_unregister(ra_file *f)
{
    pthread_mutex_lock(&ra_lock);
    for (int j = 0; j < RA_MAX_FILES; j++) {
        if (ra_open_files[j] == f) ra_open_files[j] = NULL;
    }
    pthread_mutex_unlock(&ra_lock);
}

// glibc reads a stream whose file is a cookie in pieces of its buffer (8 KiB)
// however large the fread is, so a program that reads a big array in one
// statement makes as many calls as the array has pieces, each copying from the
// page cache and then into the array. A read of at least PAR_READ_BYTES from
// such a file is made here instead, directly into `buffer` and by several
// threads. Returns the bytes read, or -1 when `file` is not such a file.
static int64_t ra_big_read(FILE *file, void *buffer, size_t bytes)
{
    if (par_read_threads() < 2) return -1;
    ra_file *f = NULL;
    pthread_mutex_lock(&ra_lock);
    for (int j = 0; j < RA_MAX_FILES; j++) {
        if (ra_open_files[j] && ra_open_files[j]->fp == file) {
            f = ra_open_files[j];
            break;
        }
    }
    pthread_mutex_unlock(&ra_lock);
    if (!f) return -1;
    long at = ftell(file);
    if (at < 0 || at > f->size) return -1;
    int64_t want = (int64_t)bytes;
    if (want > f->size - at) want = f->size - at;
    if (want <= 0) return 0;
    ssize_t n = -1;
    // An array in GPU memory that the GPU has not used yet is filled through
    // page-locked buffers by the GPU runtime.
    if (gpu_fill_managed) {
        par_fill_context context = {f->fd, at};
        n = (ssize_t)gpu_fill_managed(buffer, want, par_fill, &context);
    }
    if (n < 0) n = par_pread(f->fd, (char*)buffer, want, at);
    if (n < 0) return -1;
    // Drop what the stream holds and continue after the bytes read.
    if (fseek(file, at + n, SEEK_SET) != 0) return -1;
    return n;
}

// Waits until no helper is filling a segment, and empties the window.
static void ra_reset_window(ra_file *f)
{
    for (;;) {
        int busy = 0;
        for (int i = 0; i < f->count; i++) {
            if (f->segments[(f->first + i) % RA_SEGMENTS].state == RA_FILLING) {
                busy = 1;
            }
        }
        if (!busy) break;
        pthread_cond_wait(&ra_done, &ra_lock);
    }
    for (int i = 0; i < RA_SEGMENTS; i++) f->segments[i].state = RA_FREE;
    f->cur_start = f->cur_end = 0;
    f->count = 0;
    f->first = 0;
}

// Queues segments at the end of the window while there is room.
static void ra_schedule(ra_file *f)
{
    int queued = 0;
    while (f->count < RA_SEGMENTS && f->next_start < f->size) {
        int k = (f->first + f->count) % RA_SEGMENTS;
        int64_t length = f->size - f->next_start;
        if (length > RA_SEGMENT_BYTES) length = RA_SEGMENT_BYTES;
        f->segments[k].start = f->next_start;
        f->segments[k].length = length;
        f->segments[k].state = RA_QUEUED;
        f->next_start += length;
        f->count++;
        queued = 1;
    }
    if (queued) pthread_cond_broadcast(&ra_work);
}

// Gives the file a window and starts the helper threads if they are not
// running. Returns 0 if it cannot.
static int ra_start(ra_file *f)
{
    pthread_mutex_lock(&ra_lock);
    while (ra_workers < RA_WORKERS) {
        pthread_t thread;
        if (pthread_create(&thread, NULL, ra_worker, NULL) != 0) break;
        pthread_detach(thread);
        ra_workers++;
    }
    int slot = -1;
    for (int j = 0; j < RA_MAX_FILES && slot < 0; j++) {
        if (!ra_files[j]) slot = j;
    }
    char *memory = ra_spare;
    ra_spare = NULL;
    if (ra_workers == 0 || slot < 0) {
        pthread_mutex_unlock(&ra_lock);
        if (memory) munmap(memory, (size_t)RA_SEGMENTS*RA_SEGMENT_BYTES);
        return 0;
    }
    pthread_mutex_unlock(&ra_lock);
    if (!memory) {
        void *m = mmap(NULL, (size_t)RA_SEGMENTS*RA_SEGMENT_BYTES,
            PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
        if (m == MAP_FAILED) return 0;
        memory = (char*)m;
    }
    pthread_mutex_lock(&ra_lock);
    f->memory = memory;
    f->active = 1;
    ra_files[slot] = f;
    pthread_mutex_unlock(&ra_lock);
    return 1;
}

static ssize_t ra_read(void *cookie, char *buffer, size_t size)
{
    ra_file *f = (ra_file*)cookie;
    if (f->pos >= f->size || size == 0) return 0;
    int64_t want = (int64_t)size;
    if (want > f->size - f->pos) want = f->size - f->pos;
    int64_t copied = 0;
    if (!f->memory) {
        ssize_t n = ra_pread(f->fd, buffer, want, f->pos);
        if (n < 0) return -1;
        f->pos += n;
        f->sequential += n;
        if (f->sequential < RA_ENGAGE_BYTES || f->pos >= f->size
                || !ra_start(f)) {
            return n;
        }
        pthread_mutex_lock(&ra_lock);
        f->next_start = f->pos;
        ra_schedule(f);
        pthread_mutex_unlock(&ra_lock);
        return n;
    }
    if (f->pos >= f->cur_start && f->pos + want <= f->cur_end) {
        memcpy(buffer, f->memory + (size_t)f->cur_segment*RA_SEGMENT_BYTES
            + (f->pos - f->cur_start), (size_t)want);
        f->pos += want;
        f->sequential += want;
        return (ssize_t)want;
    }
    pthread_mutex_lock(&ra_lock);
    while (copied < want) {
        int hit = -1;
        for (int i = 0; i < f->count; i++) {
            int k = (f->first + i) % RA_SEGMENTS;
            if (f->pos >= f->segments[k].start
                    && f->pos < f->segments[k].start + f->segments[k].length) {
                hit = k;
                break;
            }
        }
        if (hit < 0) {
            // Not in the window: the reader jumped, or a segment failed.
            ra_reset_window(f);
            ssize_t n;
            pthread_mutex_unlock(&ra_lock);
            n = ra_pread(f->fd, buffer + copied, want - copied, f->pos);
            if (n < 0) return copied > 0 ? (ssize_t)copied : -1;
            f->pos += n;
            f->sequential = 0;
            copied += n;
            pthread_mutex_lock(&ra_lock);
            f->next_start = f->pos;
            if (f->pos < f->size) ra_schedule(f);
            break;
        }
        ra_segment *seg = &f->segments[hit];
        while (seg->state != RA_READY) {
            pthread_cond_wait(&ra_done, &ra_lock);
        }
        f->cur_start = seg->start;
        f->cur_end = seg->start + seg->length;
        f->cur_segment = hit;
        int64_t offset = f->pos - seg->start;
        int64_t n = seg->length - offset;
        if (n > want - copied) n = want - copied;
        // Only this thread frees a segment, so it may copy without the lock.
        pthread_mutex_unlock(&ra_lock);
        memcpy(buffer + copied,
            f->memory + (size_t)hit*RA_SEGMENT_BYTES + offset, (size_t)n);
        pthread_mutex_lock(&ra_lock);
        copied += n;
        f->pos += n;
        f->sequential += n;
        // Free the segments the reader has passed, from the front.
        while (f->count > 0) {
            ra_segment *front = &f->segments[f->first];
            if (front->state != RA_READY
                    || f->pos < front->start + front->length) {
                break;
            }
            front->state = RA_FREE;
            f->first = (f->first + 1) % RA_SEGMENTS;
            f->count--;
        }
        ra_schedule(f);
    }
    pthread_mutex_unlock(&ra_lock);
    return (ssize_t)copied;
}

static int ra_seek(void *cookie, off64_t *offset, int whence)
{
    ra_file *f = (ra_file*)cookie;
    int64_t target;
    if (whence == SEEK_SET) target = *offset;
    else if (whence == SEEK_CUR) target = f->pos + *offset;
    else if (whence == SEEK_END) target = f->size + *offset;
    else return -1;
    if (target < 0) return -1;
    f->pos = target;
    *offset = target;
    return 0;
}

static int ra_close(void *cookie)
{
    ra_file *f = (ra_file*)cookie;
    ra_unregister(f);
    if (f->active) {
        pthread_mutex_lock(&ra_lock);
        ra_reset_window(f);
        for (int j = 0; j < RA_MAX_FILES; j++) {
            if (ra_files[j] == f) ra_files[j] = NULL;
        }
        char *memory = f->memory;
        if (!ra_spare) {
            ra_spare = memory;
            memory = NULL;
        }
        pthread_mutex_unlock(&ra_lock);
        if (memory) munmap(memory, (size_t)RA_SEGMENTS*RA_SEGMENT_BYTES);
    }
    close(f->fd);
    internal_free(f);
    return 0;
}

// Opens the regular file `name` for reading through a read-ahead window, or
// returns NULL (the caller opens it with fopen).
static FILE *open_read_ahead(const char *name)
{
    int fd = open(name, O_RDONLY);
    if (fd < 0) return NULL;
    struct stat st;
    if (fstat(fd, &st) != 0 || !S_ISREG(st.st_mode)
            || st.st_size < 4*RA_SEGMENT_BYTES) {
        close(fd);
        return NULL;
    }
    ra_file *f = (ra_file*)internal_calloc(1, sizeof(ra_file));
    if (!f) {
        close(fd);
        return NULL;
    }
    f->fd = fd;
    f->size = st.st_size;
    cookie_io_functions_t functions = {ra_read, NULL, ra_seek, ra_close};
    FILE *fp = fopencookie(f, "r", functions);
    if (!fp) {
        ra_close(f);
        return NULL;
    }
    f->fp = fp;
    ra_register(f);
    return fp;
}
#endif


LFORTRAN_API int64_t
_lfortran_open(int32_t unit_num,
               char* f_name,
               int64_t f_name_len,
               char* status,
               int64_t status_len,
               char* form,
               int64_t form_len,
               char* access,
               int64_t access_len,
               char* iomsg,
               int64_t iomsg_len,
               int32_t* iostat,
               char* action,
               int64_t action_len,
               char* delim,
               int64_t delim_len,
               char* position,
               int64_t position_len,
               char* blank,
               int64_t blank_len,
               char* encoding,
               int64_t encoding_len,
               int32_t* recl,
               char* sign,
               int64_t sign_len,
               char* decimal,
               int64_t decimal_len,
               char* round,
               int64_t round_len,
               char* pad,
               int64_t pad_len,
               char* convert,
               int64_t convert_len)
{
    if (iostat != NULL) {
        *iostat = 0;
    }
    // exit() from a runtime error skips the finalizer emitted at the end of
    // main. Register the closer so scratch files are still deleted. Do not
    // register _lfortran_internal_alloc_finalize(): its leak check calls
    // exit(), which is undefined from an atexit handler.
    static int exit_cleanup_registered = 0;
    if (!exit_cleanup_registered) {
        if (atexit(_lfortran_close_all_units) == 0) {
            exit_cleanup_registered = 1;
        }
    }
    bool ini_encoding = true;
    if (encoding == NULL) {
        encoding = "unknown";
        encoding_len = 7;
        ini_encoding = false;
    }

    trim_trailing_spaces(&encoding, &encoding_len, ini_encoding);
    char* encoding_c = to_c_string((const fchar*)encoding, encoding_len);

    bool ini_sign = true;
    if (sign == NULL) {
        sign = "processor_defined";
        sign_len = 17;
        ini_sign = false;
    }
    trim_trailing_spaces(&sign, &sign_len, ini_sign);
    char* sign_c = to_c_string((const fchar*)sign, sign_len);
    
    // Validate sign specifier
    if (!streql(sign_c, "plus") && !streql(sign_c, "suppress") && !streql(sign_c, "processor_defined")) {
        fprintf(stderr,
            "Warning: SIGN='%s' is not recognized, treated as PROCESSOR_DEFINED\n",
            sign_c
        );
    }
    // Note: The actual sign behavior would be handled during formatted output (WRITE/PRINT)
    // For now, we just validate and store the value but don't use it in this function
    
    bool ini_file = true;
    if (f_name == NULL) {  // Not Provided
        // Unknown, including the default, is fort.<unit> for a nonnegative
        // unit (same name as implicit ENDFILE/READ/WRITE). That name is not
        // removed at shutdown. Negative units, including NEWUNIT, and
        // STATUS='scratch' keep the generated name, which close/atexit
        // delete. fort.<negative> would survive and be reopened by the
        // next NEWUNIT.
        bool use_fort_unit = unit_num >= 0
            && (status == NULL
                || fortran_str_eq(status, status_len, "unknown"));
        if (use_fort_unit) {
            char fort_filename[64];
            snprintf(fort_filename, sizeof(fort_filename), "fort.%d", unit_num);
            f_name_len = (int64_t)strlen(fort_filename);
            f_name = (char*) internal_malloc((size_t)f_name_len + 1);
            memcpy(f_name, fort_filename, (size_t)f_name_len + 1);
        } else {
            char *format = "txt";
            char unique_id[ID_LEN + 1];
            get_unique_ID(unique_id);
            size_t length = ID_LEN + strlen(scratch_prefix) + strlen(format) + 3;
            f_name = (char*) internal_malloc(length);
            snprintf(f_name, length, "%s_%s.%s", scratch_prefix, unique_id, format);
            f_name_len = strlen(f_name);
        }
        ini_file = false;
    }
    bool ini_status = true;
    if (status == NULL) {
        status = "unknown";
        status_len = 7;
        ini_status = false;
    }
    bool ini_access = true;
    if (access == NULL) {
        access = "sequential";
        access_len = 10;
        ini_access = false;
    }
    trim_trailing_spaces(&access, &access_len, ini_access);
    char* access_c = to_c_string((const fchar*)access, access_len);
    bool ini_form = true;
    if (form == NULL) {
        bool is_stream_or_direct = false;
        if (access != NULL) {
            char* access_c_temp = (char*)internal_malloc(access_len + 1);
            if (access_c_temp) {
                memcpy(access_c_temp, access, access_len);
                access_c_temp[access_len] = '\0';                
                if (streql(access_c_temp, "stream") || streql(access_c_temp, "direct")) {
                    is_stream_or_direct = true;
                }
                internal_free(access_c_temp);
            }
        }
        if (is_stream_or_direct) {
            form = "unformatted";
            form_len = 11;
        } else {
            form = "formatted";
            form_len = 9;
        }
        ini_form = false;
    }
    bool ini_action = true;
    if (action == NULL) {
        action = "readwrite";
        action_len = 9;
        ini_action = false;
    }
    bool ini_delim = true;
    if (delim == NULL) {
        delim = "none";
        delim_len = 4;
        ini_delim = false;
    }
    bool ini_blank = true;
    if (blank == NULL) {
        blank = "null";
        blank_len = 4;
        ini_blank = false;
    }

    bool ini_decimal = true;
    if (decimal == NULL) {
        decimal = "point";
        decimal_len = 5;
        ini_decimal = false;
    }

    bool ini_round = true;
    if (round == NULL) {
        round = "processor_defined";
        round_len = 17;
        ini_round = false;
    }
    bool ini_pad = true;
    int pad_mode = 1;
    if (pad == NULL) {
        pad = "yes";
        pad_len = 3;
        ini_pad = false;
    }
    bool file_exists[1] = { false };
    FILE* already_open = get_file_pointer_from_unit(unit_num, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);

    trim_trailing_spaces(&f_name, &f_name_len, ini_file);
    trim_trailing_spaces(&status, &status_len, ini_status);
    trim_trailing_spaces(&form, &form_len, ini_form);
    trim_trailing_spaces(&action, &action_len, ini_action);
    trim_trailing_spaces(&delim, &delim_len, ini_delim);
    trim_trailing_spaces(&blank, &blank_len, ini_blank);
    trim_trailing_spaces(&decimal, &decimal_len, ini_decimal);
    trim_trailing_spaces(&pad, &pad_len, ini_pad);
    // Prepare null-terminated names for C APIs. f_name_c is the copy used
    // below, including the internal INQUIRE. When FILE= is omitted, f_name
    // is the generated name owned by this function; release it now.
    char* f_name_c = to_c_string((const fchar*)f_name, f_name_len);
    if (!ini_file) {
        internal_free(f_name);
        f_name = NULL;
    }

    if (already_open) {
        bool existing_bin;
        char* existing_filename = get_file_name_from_unit(unit_num, &existing_bin);
        if (ini_file && (!existing_filename || !streql(existing_filename, f_name_c))) {
            _lfortran_close(unit_num, NULL, 0, NULL);
            already_open = NULL;
        }
    }

    char* status_c = to_c_string((const fchar*)status, status_len);
    char* form_c = to_c_string((const fchar*)form, form_len);
    char* action_c = to_c_string((const fchar*)action, action_len);
    char* delim_c = to_c_string((const fchar*)delim, delim_len);
    char* blank_c = to_c_string((const fchar*)blank, blank_len);
    char* decimal_c = to_c_string((const fchar*)decimal, decimal_len);
    char* pad_c = to_c_string((const fchar*)pad, pad_len);

    _lfortran_inquire(
        (const fchar*)f_name_c, f_name_len, file_exists, -1, NULL, NULL, NULL,
        NULL, 0, NULL, 0, NULL, 0, NULL, 0, NULL, 0, NULL, 0, NULL, 0, NULL,
        NULL, 0, NULL, 0, NULL, 0, NULL, 0, NULL, 0, NULL, NULL, NULL, 0, NULL, 0, NULL, 0,
        NULL, 0, NULL, 0, NULL, 0, NULL, 0, NULL, NULL, 0, NULL, 0, NULL, 0, NULL, 0);
    char* access_mode = NULL;
    /*
     STATUS=`specifier` in the OPEN statement
     The following are the available specifiers:
     * "old"     (file must already exist)
     * "new"     (file does not exist and will be created)
     * "scratch" (temporary file will be deleted when closed)
     * "replace" (file will be created, replacing any existing file)
     * "unknown" (it is not known whether the file exists)
     */
    if (streql(status_c, "old")) {
        if (!*file_exists) {
            if (iostat != NULL) {
                *iostat = 2;
                if ((iomsg != NULL) && (iomsg_len > 0)) {
                    char* temp
                        = "File `%s` does not exists! Cannot open a file with the `status=old`";
                    snprintf(iomsg, iomsg_len + 1, temp, f_name_c);
                    pad_with_spaces(iomsg, strlen(iomsg), iomsg_len);
                }
            } else {
                printf("Runtime error: File `%s` does not exists!\nCannot open a "
                       "file with the `status=old`\n",
                       f_name_c);
                error_exit();
            }
        }
        access_mode = "r+";
    } else if (streql(status_c, "new")) {
        if (*file_exists) {
            if (iostat != NULL) {
                *iostat = 17;
                if ((iomsg != NULL) && (iomsg_len > 0)) {
                    char* temp = "File `%s` exists! Cannot open a file with the `status=new`";
                    snprintf(iomsg, iomsg_len + 1, temp, f_name_c);
                    pad_with_spaces(iomsg, strlen(iomsg), iomsg_len);
                }
            } else {
                printf("Runtime error: File `%s` exists!\nCannot open a file with "
                       "the `status=new`\n",
                       f_name_c);
                error_exit();
            }
        }
        access_mode = "w+";
    } else if (streql(status_c, "replace") || streql(status_c, "scratch")) {
        access_mode = "w+";
    } else if (streql(status_c, "unknown")) {
        if (!*file_exists && !already_open && !streql(action_c, "read")) {
            FILE* fd = fopen(f_name_c, "w");
            if (fd) {
                fclose(fd);
            }
        }
        access_mode = "r+";
    } else {
        if (iostat != NULL) {
            *iostat = 5002;
            if ((iomsg != NULL) && (iomsg_len > 0)) {
                char* temp = "STATUS specifier in OPEN statement has invalid value.";
                snprintf(iomsg, iomsg_len + 1, "%s", temp);
                pad_with_spaces(iomsg, strlen(iomsg), iomsg_len);
            }
        } else {
            printf("Runtime error: STATUS specifier in OPEN statement has "
                   "invalid value '%s'\n",
                   status_c);
            error_exit();
        }
    }

    bool unit_file_bin;
    int access_id;
    // Set when ACCESS evaluates to the nonstandard value APPEND.
    bool access_positions_at_end = false;
    bool read_access = true;
    bool write_access = true;
    bool blank_zero = false;
    int delim_value = 0;  // 0: default, 1: apostrophe, 2: quote
    int encoding_mode = 0; // 0: unknown, 1: UTF-8, 2: default
    if (streql(form_c, "formatted")) {
        unit_file_bin = false;
    } else if (streql(form_c, "unformatted")) {
        unit_file_bin = true;
    } else {
        if (iostat != NULL) {
            *iostat = 5002;
            if ((iomsg != NULL) && (iomsg_len > 0)) {
                char* temp = "FORM specifier in OPEN statement has invalid value.";
                snprintf(iomsg, iomsg_len, "%s", temp);
                pad_with_spaces(iomsg, strlen(iomsg), iomsg_len);
            }
        } else {
            printf("Runtime error: FORM specifier in OPEN statement has "
                   "invalid value '%s'\n",
                   form_c);
            error_exit();
        }
    }

    // CONVERT= is an extension: the byte order of unformatted data.
    // -1 when it is not given, otherwise whether bytes must be swapped.
    int swap_mode = -1;
    if (convert != NULL) {
        const uint16_t one = 1;
        bool host_big_endian = *(const unsigned char *)&one == 0;
        if (fortran_str_eq(convert, convert_len, "native")) {
            swap_mode = 0;
        } else if (fortran_str_eq(convert, convert_len, "swap")) {
            swap_mode = 1;
        } else if (fortran_str_eq(convert, convert_len, "big_endian")) {
            swap_mode = !host_big_endian;
        } else if (fortran_str_eq(convert, convert_len, "little_endian")) {
            swap_mode = host_big_endian;
        } else if (iostat != NULL) {
            *iostat = 5002;
            if ((iomsg != NULL) && (iomsg_len > 0)) {
                char* temp = "CONVERT specifier in OPEN statement has invalid value.";
                snprintf(iomsg, iomsg_len, "%s", temp);
                pad_with_spaces(iomsg, strlen(iomsg), iomsg_len);
            }
        } else {
            printf("Runtime error: CONVERT specifier in OPEN statement has "
                   "invalid value '%.*s'\n",
                   (int)convert_len, convert);
            error_exit();
        }
    }

    if (streql(access_c, "stream")) {
        access_id = 1;
    } else if (streql(access_c, "sequential")) {
        access_id = 0;
    } else if (streql(access_c,
                      "direct")) {  // TODO: Handle 'direct' as access while reading or writing
        access_id = 2;
    } else if (streql(access_c, "append")) {
        // Sequential access, positioned at end. Constants are rewritten
        // before code generation; a runtime value still arrives here.
        access_id = 0;
        access_positions_at_end = true;
    } else {
        if (iostat != NULL) {
            *iostat = 5002;
            if ((iomsg != NULL) && (iomsg_len > 0)) {
                char* temp = "ACCESS specifier in OPEN statement has invalid value.";
                snprintf(iomsg, iomsg_len, "%s", temp);
                pad_with_spaces(iomsg, strlen(iomsg), iomsg_len);
            }
        } else {
            printf("Runtime error: ACCESS specifier in OPEN statement has "
                   "invalid value '%s'\n",
                   access_c);
            error_exit();
        }
    }
    if (streql(action_c, "readwrite")) {
    } else if (streql(action_c, "write")) {
        read_access = false;
    } else if (streql(action_c, "read")) {
        write_access = false;
        if (access_mode != NULL && strcmp(access_mode, "r+") == 0) {
            access_mode = "r";
        }
    } else {
        if (iostat != NULL) {
            *iostat = 5002;
            if ((iomsg != NULL) && (iomsg_len > 0)) {
                char* temp = "ACTION specifier in OPEN statement has invalid value.";
                snprintf(iomsg, iomsg_len, "%s", temp);
                pad_with_spaces(iomsg, strlen(iomsg), iomsg_len);
            }
        } else {
            printf("Runtime error: ACTION specifier in OPEN statement has "
                   "invalid value '%s'\n",
                   action_c);
            error_exit();
        }
    }

    if (streql(delim_c, "none")) {
    } else if (streql(delim_c, "apostrophe")) {
        delim_value = 1;
    } else if (streql(delim_c, "quote")) {
        delim_value = 2;
    } else {
        // TODO: Throw error
    }

    if (streql(blank_c, "zero")) {
        blank_zero = true;
    }

    int decimal_mode = 0;
    if (streql(decimal_c, "comma")) {
        decimal_mode = 1;
    }

    // Determine round mode: 0=processor_defined, 1=up, 2=down, 3=zero, 4=nearest, 5=compatible
    trim_trailing_spaces(&round, &round_len, ini_round);
    char* round_c = to_c_string((const fchar*)round, round_len);
    int round_mode_val = 0;  // default: processor_defined
    if (streql(round_c, "up")) {
        round_mode_val = 1;
    } else if (streql(round_c, "down")) {
        round_mode_val = 2;
    } else if (streql(round_c, "zero")) {
        round_mode_val = 3;
    } else if (streql(round_c, "nearest")) {
        round_mode_val = 4;
    } else if (streql(round_c, "compatible")) {
        round_mode_val = 5;
    } else if (!streql(round_c, "processor_defined")) {
        fprintf(stderr,
            "Warning: ROUND='%s' is not recognized, treated as PROCESSOR_DEFINED\n",
            round_c
        );
    }

    // Determine sign mode: 0=processor_defined, 1=plus, 2=suppress
    int sign_mode = 0;  // default
    if (streql(sign_c, "plus")) {
        sign_mode = 1;
    } else if (streql(sign_c, "suppress")) {
        sign_mode = 2;
    }

    if (access_mode == NULL
        && iostat != NULL) {  // Case: when iostat is present we don't want to terminate
        access_mode = "r";
    }
    int32_t record_length = 0;
    if (access_id != 1 && recl != NULL) {
        record_length = *recl;
    }
    if (streql(encoding_c, "utf-8")) {
        encoding_mode = 1;
    } else if (streql(encoding_c, "default")) {
        encoding_mode = 2;
    }
    if (streql(pad_c, "no")) {
        pad_mode = 0;
    }
    if (iostat == NULL || (*iostat == 0)) {
        if (already_open) {
            // Unit is already open, but we still need to update its properties like sign_mode
            // Pass NULL for filename to preserve the existing filename
            bool was_swapping = unit_swaps_bytes(unit_num);
            store_unit_file(unit_num, NULL, already_open, unit_file_bin, access_id, read_access, write_access, delim_value, blank_zero, record_length, sign_mode, streql(decimal_c, ",") ? 1 : decimal_mode, encoding_mode, round_mode_val, pad_mode);
            find_unit(unit_num)->swap_bytes = swap_mode == -1 ? was_swapping : swap_mode == 1;
            internal_free(f_name_c);
            internal_free(status_c);
            internal_free(form_c);
            internal_free(access_c);
            internal_free(action_c);
            internal_free(delim_c);
            internal_free(blank_c);
            internal_free(encoding_c);
            internal_free(sign_c);
            internal_free(decimal_c);
            internal_free(round_c);
            internal_free(pad_c);
            return (int64_t) already_open;
        }
        FILE* fd = NULL;
#ifdef LFORTRAN_READAHEAD
        if (access_id == 1 && read_access && !write_access
                && strcmp(access_mode, "r") == 0) {
            fd = open_read_ahead(f_name_c);
        }
#endif
        char fopen_mode[8];
        snprintf(fopen_mode, sizeof(fopen_mode), "%s%s", access_mode,
                 unit_file_bin ? "b" : "");
        if (!fd) fd = fopen(f_name_c, fopen_mode);
        if (!fd && !ini_action && strcmp(access_mode, "r+") == 0
                && (errno == EACCES || errno == EROFS || errno == EPERM)) {
            fd = fopen(f_name_c, unit_file_bin ? "rb" : "r");
            if (fd) {
                write_access = false;
            }
        }
        if (!fd) {
            if (iostat == NULL) {
                printf("Runtime error: Error in opening the file!\n");
                perror(f_name_c);
                error_exit();
            } else {
                *iostat = 2; // file open error
                if ((iomsg != NULL) && (iomsg_len > 0)) {
                    char* temp = "Error in opening the file.";
                    snprintf(iomsg, iomsg_len + 1, "%s", temp);
                    pad_with_spaces(iomsg, strlen(iomsg), iomsg_len);
                }
                internal_free(f_name_c);
                internal_free(status_c);
                internal_free(form_c);
                internal_free(access_c);
                internal_free(action_c);
                internal_free(delim_c);
                internal_free(blank_c);
                internal_free(encoding_c);
                internal_free(sign_c);
                internal_free(decimal_c);
                internal_free(round_c);
                internal_free(pad_c);
                return 0;
            }
        }
        // POSITION='APPEND' seeks to end. ACCESS='APPEND' does too, unless
        // an explicit POSITION other than append says otherwise.
        bool seek_end = access_positions_at_end;
        if (position != NULL && position_len > 0) {
            if (fortran_str_eq(position, position_len, "append")) {
                seek_end = true;
            } else {
                int64_t trimmed = position_len;
                while (trimmed > 0
                        && isspace((unsigned char) position[trimmed - 1])) {
                    trimmed--;
                }
                if (trimmed > 0) {
                    seek_end = false;
                }
            }
        }
        if (fd && seek_end) {
            fseek(fd, 0, SEEK_END);
        }
        // f_name_c is stored in the unit table, do not free it
        store_unit_file(unit_num, f_name_c, fd, unit_file_bin, access_id, read_access, write_access, delim_value, blank_zero, record_length, sign_mode, decimal_mode, encoding_mode, round_mode_val, pad_mode);
        find_unit(unit_num)->swap_bytes = swap_mode == 1;
        internal_free(status_c);
        internal_free(form_c);
        internal_free(access_c);
        internal_free(action_c);
        internal_free(delim_c);
        internal_free(blank_c);
        internal_free(encoding_c);
        internal_free(sign_c);
        internal_free(decimal_c);
        internal_free(round_c);
        internal_free(pad_c);
        return (int64_t) fd;
    }
    internal_free(f_name_c);
    internal_free(status_c);
    internal_free(form_c);
    internal_free(access_c);
    internal_free(action_c);
    internal_free(delim_c);
    internal_free(blank_c);
    internal_free(encoding_c);
    internal_free(sign_c);
    internal_free(decimal_c);
    internal_free(round_c);
    internal_free(pad_c);
    return 0;
}

LFORTRAN_API void _lfortran_flush(int32_t unit_num, int32_t* iostat, char* iomsg, int64_t iomsg_len) 
{
    // special case: flush all open units
    if (iostat != NULL) {
        *iostat = 0;
    }
    if (iomsg != NULL && iomsg_len > 0) {
        // Clear iomsg on entry
        iomsg[0] = '\0';
        pad_with_spaces(iomsg, 0, iomsg_len);
    }
    if (unit_num == -1) {
        for (int i = 0; i <= last_index_used; i++) {
            if (unit_to_file[i].filep != NULL) {
                fflush(unit_to_file[i].filep);
            }
        }
    } else {
        bool unit_file_bin;
        FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
        if( filep == NULL ) {
            if ( unit_num == 6 ) {
                // special case: flush OUTPUT_UNIT
                fflush(stdout);
                return;
            } else if ( unit_num == 5 ) {
                // special case: flush INPUT_UNIT
                fflush(stdin);
                return;
            } else if ( unit_num == 0 ) {
                // special case: flush ERROR_UNIT
                fflush(stderr);
                return;
            }
            if (iostat != NULL) {
                *iostat = -5005;
                if (iomsg != NULL && iomsg_len > 0) {
                    char *msg = "Specified UNIT is not connected.";
                    _lfortran_copy_str_and_pad(iomsg, iomsg_len, msg, strlen(msg), 1);
                }
                return;
            } else {
            printf("Specified UNIT %d in FLUSH is not connected.\n", unit_num);
            error_exit();
            }
        }
        fflush(filep);
    }
}

// The FLUSH subroutine: no error for a unit that is not connected.
LFORTRAN_API void _lfortran_flush_if_connected(int32_t unit_num)
{
    int32_t iostat;
    _lfortran_flush(unit_num, &iostat, NULL, 0);
}

LFORTRAN_API void _lfortran_abort()
{
    abort();
}

LFORTRAN_API void _lfortran_exit(int32_t status)
{
    _lfortran_internal_alloc_finalize();
    exit(status);
}

LFORTRAN_API void _lfortran_sleep(int32_t seconds)
{
#if !defined(_WIN32) && !defined(COMPILE_TO_WASM)
    if (interrupt_armed()) {
        /* No signal wakes this sleep. Look at the request between short
           slices, and stop the cell once it is set. */
        int64_t left_ms = (seconds > 0 ? (int64_t)seconds : 0) * 1000;
        while (left_ms > 0) {
            struct timespec slice;
            int step = left_ms > 10 ? 10 : (int)left_ms;
            if (_lfortran_cell_interrupt_requested()) {
                /* Returns inside a statement that must finish: end the
                   wait there. */
                _lfortran_stop_if_interrupted();
                return;
            }
            slice.tv_sec = 0;
            slice.tv_nsec = (long)step * 1000000L;
            while (nanosleep(&slice, &slice) < 0 && errno == EINTR) {
            }
            left_ms -= step;
        }
        return;
    }
#endif
#if defined(_WIN32)
    Sleep((DWORD)seconds * 1000);
#else
    sleep((unsigned int)seconds);
#endif
}

// The legacy PAUSE statement, after its message is written: wait for a line
// on stdin. "go" resumes execution; any other line, or the end of the
// input, terminates the program normally.
static void lfortran_pause_wait(void)
{
    fprintf(stderr, "To resume execution, type go.  "
        "Other input will terminate the job.\n");
    fflush(stderr);
    use_stdin_char_mode();
    char line[8];
    bool resume = false;
    if (input_gets(line, sizeof(line), stdin) != NULL) {
        size_t len = strlen(line);
        bool complete = len > 0 && line[len - 1] == '\n';
        if (complete) line[--len] = '\0';
        if (len > 0 && line[len - 1] == '\r') line[--len] = '\0';
        resume = strcmp(line, "go") == 0;
        // Consume the rest of a long line.
        int c;
        while (!complete && (c = input_getc(stdin)) != EOF && c != '\n') {
            resume = false;
        }
    }
    if (!resume) {
        _lfortran_internal_alloc_finalize();
        exit(0);
    }
    fprintf(stderr, "RESUMED\n");
}

LFORTRAN_API void _lfortran_pause_string(const char* code, int64_t code_len)
{
    fflush(stdout);
    fprintf(stderr, "PAUSE %.*s\n", (int)code_len, code);
    lfortran_pause_wait();
}

LFORTRAN_API void _lfortran_pause_numeric(int64_t code)
{
    fflush(stdout);
    fprintf(stderr, "PAUSE %" PRId64 "\n", code);
    lfortran_pause_wait();
}

// Decimal edit mode requested by a DECIMAL= specifier on the data transfer
// statement currently being executed. It overrides the connection's mode for
// the duration of that statement only; -1 means "no statement level request".
static int32_t transfer_decimal_mode = -1;

LFORTRAN_API void _lfortran_set_transfer_decimal_mode(int32_t decimal_mode) {
    transfer_decimal_mode = decimal_mode;
}

// Map a DECIMAL= specifier value onto the internal mode (1 = comma, 0 = point).
// The comparison is case insensitive and ignores trailing blanks.
LFORTRAN_API int32_t _lfortran_decimal_mode_from_str(const fchar* value, int64_t value_len) {
    const char* comma = "comma";
    if (value == NULL) return 0;
    while (value_len > 0 && value[value_len - 1] == ' ') value_len--;
    if (value_len != 5) return 0;
    for (int64_t i = 0; i < 5; i++) {
        if (tolower((unsigned char)value[i]) != comma[i]) return 0;
    }
    return 1;
}

LFORTRAN_API int32_t _lfortran_get_decimal_mode(int32_t unit_num) {
    if (transfer_decimal_mode >= 0) {
        return transfer_decimal_mode;
    }
    _lfortran_init_standard_units();
    for( int i = 0; i <= last_index_used; i++ ) {
        if( unit_to_file[i].unit == unit_num && unit_to_file[i].filep != NULL ) {
            return unit_to_file[i].decimal_mode;
        }
    }
    return 0; // point
}

LFORTRAN_API int32_t _lfortran_get_sign_mode(int32_t unit_num) {
    _lfortran_init_standard_units();
    for( int i = 0; i <= last_index_used; i++ ) {
        if( unit_to_file[i].unit == unit_num && unit_to_file[i].filep != NULL ) {
            return unit_to_file[i].sign_mode;
        }
    }
    return 0; // processor_defined
}

LFORTRAN_API int32_t _lfortran_get_round_mode(int32_t unit_num) {
    _lfortran_init_standard_units();
    for( int i = 0; i <= last_index_used; i++ ) {
        if( unit_to_file[i].unit == unit_num && unit_to_file[i].filep != NULL ) {
            return unit_to_file[i].round_mode;
        }
    }
    return 0; // processor_defined
}

// RECL= of an INQUIRE statement: the record length of a unit connected for
// direct access, the maximum one for sequential access (as given to OPEN, or
// else unlimited), -2 for stream access and -1 if there is no connection.
static int32_t inquire_recl(bool is_connected, int access_id, int32_t unit_recl) {
    if (!is_connected) return -1;
    if (access_id == 1) return -2;
    if (access_id == 2 || unit_recl > 0) return unit_recl;
    return INT32_MAX;
}

static int64_t inquire_file_size(FILE *fp)
{
#if defined(_WIN32)
    int64_t current_pos = _ftelli64(fp);
    if (current_pos < 0 || _fseeki64(fp, 0, SEEK_END) != 0) return -1;
    int64_t size = _ftelli64(fp);
    if (_fseeki64(fp, current_pos, SEEK_SET) != 0) return -1;
#elif defined(__linux__) && !defined(COMPILE_TO_WASM)
    int64_t current_pos = ftello64(fp);
    if (current_pos < 0 || fseeko64(fp, 0, SEEK_END) != 0) return -1;
    int64_t size = ftello64(fp);
    if (fseeko64(fp, current_pos, SEEK_SET) != 0) return -1;
#else
    int64_t current_pos = ftello(fp);
    if (current_pos < 0 || fseeko(fp, 0, SEEK_END) != 0) return -1;
    int64_t size = ftello(fp);
    if (fseeko(fp, current_pos, SEEK_SET) != 0) return -1;
#endif
    return size;
}

// Returns whether the file exists. It is not opened: that waits for the other
// end of a named pipe, and it fails without the permission to read the file.
static bool find_file(const char *path, int64_t *size)
{
#if defined(_WIN32)
    struct _stat64 st;
    if (_stat64(path, &st) != 0) return false;
#else
    struct stat st;
    if (stat(path, &st) != 0) return false;
#endif
    *size = st.st_size;
    return true;
}

static int64_t inquire_file_position(FILE *fp)
{
#if defined(_WIN32)
    return _ftelli64(fp);
#elif defined(__linux__) && !defined(COMPILE_TO_WASM)
    return ftello64(fp);
#else
    return ftello(fp);
#endif
}

LFORTRAN_API void _lfortran_inquire(const fchar* f_name_data, int64_t f_name_len, bool *exists, int32_t unit_num,
                                    bool *opened, int64_t *size, int64_t *pos,
                                    char *write, int64_t write_len,
                                    char *read, int64_t read_len,
                                    char *readwrite, int64_t readwrite_len,
                                    char *access, int64_t access_len,
                                    char *name, int64_t name_len,
                                    char *blank, int64_t blank_len,
                                    int32_t *recl, int32_t *number, bool *named,
                                    char* sequential, int64_t sequential_len,
                                    char* direct, int64_t direct_len,
                                    char* form, int64_t form_len,
                                    char* formatted, int64_t formatted_len,
                                    char* unformatted, int64_t unformatted_len,
                                    int32_t *iostat, int32_t *nextrec,
                                    char* decimal, int64_t decimal_len,
                                    char *sign, int64_t sign_len,
                                    char *encoding, int64_t encoding_len,
                                    char *stream, int64_t stream_len,
                                    char *iomsg, int64_t iomsg_len,
                                    char *round, int64_t round_len,
                                    char *pad, int64_t pad_len,
                                    bool *pending,
                                    char *asynchronous, int64_t asynchronous_len,
                                    char *action, int64_t action_len,
                                    char *position, int64_t position_len,
                                    char *delim, int64_t delim_len) {
    if (size != NULL) {
        *size = -1;
    }
    if (f_name_data && unit_num != -1) {
        if (iostat != NULL) {
            *iostat = 1;
            if (iomsg != NULL && iomsg_len > 0) {
                char *msg = "FILE and UNIT must not both be specified in INQUIRE";
                _lfortran_copy_str_and_pad(iomsg, iomsg_len, msg, strlen(msg), 1);
            }
            return;
        }
        printf("File name and file unit number cannot be specified together.\n");
        error_exit();
    }
    if (f_name_data != NULL) {
        bool unit_file_bin;
        int access_id = -1;
        bool read_access = true;
        bool write_access;
        int delim_mode;
        bool blank_zero;
        int sign_mode;
        int decimal_mode;
        int encoding_mode;
        int round_mode_val;
        int pad_mode;
        int32_t unit_recl = 0;
        // Trailing blanks in a file name are not significant
        char *f_name_trimmed = (char *) f_name_data;
        trim_trailing_spaces(&f_name_trimmed, &f_name_len, true);
        char *c_f_name_data = to_c_string(f_name_data, f_name_len);
        if (named != NULL) {
            *named = true;
        }
        if (name != NULL) {
            _lfortran_copy_str_and_pad(name, name_len, c_f_name_data, strlen(c_f_name_data), 1);
        }
        int64_t file_size;
        *exists = find_file(c_f_name_data, &file_size);
        if (*exists && size != NULL) {
            *size = file_size;
        }
        int u_num = -1;
        for(int i=0; i<=last_index_used; i++) {
            char* unit_name = unit_to_file[i].filename;
            if (unit_name != NULL && strcmp(unit_name, c_f_name_data) == 0) {
                u_num = unit_to_file[i].unit;
                unit_file_bin = unit_to_file[i].unit_file_bin;
                break;
            }
        }
        internal_free(c_f_name_data);

        if (number != NULL) {
            *number = u_num;
        }
        
        FILE *fp = get_file_pointer_from_unit(u_num, &unit_file_bin, &access_id, NULL, &write_access, &delim_mode, &blank_zero, &unit_recl, &sign_mode, &decimal_mode, &encoding_mode, &round_mode_val, &pad_mode);
        if (fp) read_access = find_unit(u_num)->read_access;
        bool is_connected = (u_num != -1 && fp != NULL);
        if (write != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(write, write_len, "UNKNOWN", 7, 1);
            } else if (write_access) {
                _lfortran_copy_str_and_pad(write, write_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(write, write_len, "NO", 2, 1);
            }
        } if (read != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(read, read_len, "UNKNOWN", 7, 1);
            } else if (read_access) {
                _lfortran_copy_str_and_pad(read, read_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(read, read_len, "NO", 2, 1);
            }
        } if (readwrite != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(readwrite, readwrite_len, "UNKNOWN", 7, 1);
            } else if (read_access && write_access) {
                _lfortran_copy_str_and_pad(readwrite, readwrite_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(readwrite, readwrite_len, "NO", 2, 1);
            }
        }
        if (access != NULL) {
            char *access_str = "UNDEFINED";
            if (access_id == 0) {
                access_str = "SEQUENTIAL";
            } else if (access_id == 1) {
                access_str = "STREAM";
            } else if (access_id == 2) {
                access_str = "DIRECT";
            }
            _lfortran_copy_str_and_pad(access, access_len, access_str, strlen(access_str), 1);
        }
        if (blank != NULL) {
            if (!is_connected || unit_file_bin) {
                _lfortran_copy_str_and_pad(blank, blank_len, "UNDEFINED", 9, 1);
            } else {
                if (blank_zero) {
                    _lfortran_copy_str_and_pad(blank, blank_len, "ZERO", 4, 1);
                } else {
                    _lfortran_copy_str_and_pad(blank, blank_len, "NULL", 4, 1);
                }
            }
        }
        if (delim != NULL) {
            if (!is_connected || unit_file_bin) {
                _lfortran_copy_str_and_pad(delim, delim_len, "UNDEFINED", 9, 1);
            } else if (delim_mode == 1) {
                _lfortran_copy_str_and_pad(delim, delim_len, "APOSTROPHE", 10, 1);
            } else if (delim_mode == 2) {
                _lfortran_copy_str_and_pad(delim, delim_len, "QUOTE", 5, 1);
            } else {
                _lfortran_copy_str_and_pad(delim, delim_len, "NONE", 4, 1);
            }
        }
        if (pad != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(pad, pad_len, "UNDEFINED", 9, 1);
            } else if (unit_file_bin) {
                _lfortran_copy_str_and_pad(pad, pad_len, "UNDEFINED", 9, 1);
            } else {
                if (pad_mode == 0) {
                    _lfortran_copy_str_and_pad(pad, pad_len, "NO", 2, 1);
                } else {
                    _lfortran_copy_str_and_pad(pad, pad_len, "YES", 3, 1);
                }
            }
        }
        if (opened != NULL) {
            *opened = (fp != NULL);
        }
        if (pos != NULL && fp != NULL) {
            int64_t p = inquire_file_position(fp);
            if (!unit_file_bin && access_id == 0) {
                int32_t nl = count_newlines_up_to(find_unit(u_num), fp, p);
                if (nl > 0) {
                    *pos = p - nl;
                } else {
                    *pos = p + 1;
                }
            } else {
                *pos = p + 1;
            }
        }
        if (size != NULL && fp != NULL) {
            *size = inquire_file_size(fp);
        }
        if (recl != NULL && access_id == 2) {
            *recl = unit_recl;
        }
        if (sequential != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(sequential, sequential_len, "UNKNOWN", 7, 1);
            } else if (access_id == 0) {
                _lfortran_copy_str_and_pad(sequential, sequential_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(sequential, sequential_len, "NO", 2, 1);
            }
        }
        if (direct != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(direct, direct_len, "UNKNOWN", 7, 1);
            } else if (access_id == 2) {
                _lfortran_copy_str_and_pad(direct, direct_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(direct, direct_len, "NO", 2, 1);
            }
        }
        if (form != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(form, form_len, "UNDEFINED", 9, 1);
            } else if (unit_file_bin) {
                _lfortran_copy_str_and_pad(form, form_len, "UNFORMATTED", 11, 1);
            } else {
                _lfortran_copy_str_and_pad(form, form_len, "FORMATTED", 9, 1);
            }
        }
        if (formatted != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(formatted, formatted_len, "UNKNOWN", 7, 1);
            } else if (!unit_file_bin) {
                _lfortran_copy_str_and_pad(formatted, formatted_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(formatted, formatted_len, "NO", 2, 1);
            }
        }
        if (unformatted != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(unformatted, unformatted_len, "UNKNOWN", 7, 1);
            } else if (unit_file_bin) {
                _lfortran_copy_str_and_pad(unformatted, unformatted_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(unformatted, unformatted_len, "NO", 2, 1);
            }
        }
        if (nextrec != NULL && access_id == 2 && fp != NULL) {
            long current_pos = ftell(fp);
            long long nextrec_ll = ((long long)current_pos + (long long)unit_recl - 1) / (long long)unit_recl + 1;
            *nextrec = (int32_t)nextrec_ll;
        }
        if (decimal != NULL) {
            if (unit_file_bin || u_num == -1) {
                _lfortran_copy_str_and_pad(decimal, decimal_len, "UNDEFINED", 9, 1);
            } else {
                // int dm = get_decimal_mode_from_unit(u_num);
                if (decimal_mode == 1) {
                    _lfortran_copy_str_and_pad(decimal, decimal_len, "COMMA", 5, 1);
                } else {
                    _lfortran_copy_str_and_pad(decimal, decimal_len, "POINT", 5, 1);
                }
            }
        }
        if (sign != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(sign, sign_len, "UNDEFINED", 9, 1);
            } else {
                if (sign_mode == 1) {
                    _lfortran_copy_str_and_pad(sign, sign_len, "PLUS", 4, 1);
                } else if (sign_mode == 2) {
                    _lfortran_copy_str_and_pad(sign, sign_len, "SUPPRESS", 8, 1);
                } else {
                    _lfortran_copy_str_and_pad(sign, sign_len, "PROCESSOR_DEFINED", 17, 1);
                }
            }
        }
        if (encoding != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(encoding, encoding_len, "UNKNOWN", 7, 1);
            } else if (unit_file_bin) {
                _lfortran_copy_str_and_pad(encoding, encoding_len, "UNDEFINED", 9, 1);
            } else {
                if (encoding_mode == 1) {
                    _lfortran_copy_str_and_pad(encoding, encoding_len, "UTF-8", 5, 1);
                } else {
                    _lfortran_copy_str_and_pad(encoding, encoding_len, "DEFAULT", 7, 1);
                }
            }
        }
        if (stream != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(stream, stream_len, "UNKNOWN", 7, 1);
            } else if (access_id == 1) {
                _lfortran_copy_str_and_pad(stream, stream_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(stream, stream_len, "NO", 2, 1);
            }
        }
        if (round != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(round, round_len, "UNDEFINED", 9, 1);
            } else {
                if (round_mode_val == 1) {
                    _lfortran_copy_str_and_pad(round, round_len, "UP", 2, 1);
                } else if (round_mode_val == 2) {
                    _lfortran_copy_str_and_pad(round, round_len, "DOWN", 4, 1);
                } else if (round_mode_val == 3) {
                    _lfortran_copy_str_and_pad(round, round_len, "ZERO", 4, 1);
                } else if (round_mode_val == 4) {
                    _lfortran_copy_str_and_pad(round, round_len, "NEAREST", 7, 1);
                } else if (round_mode_val == 5) {
                    _lfortran_copy_str_and_pad(round, round_len, "COMPATIBLE", 10, 1);
                } else {
                    _lfortran_copy_str_and_pad(round, round_len, "PROCESSOR_DEFINED", 17, 1);
                }
            }
        }
        if (pending != NULL) {
            *pending = false;
        }
        if (asynchronous != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(asynchronous, asynchronous_len, "UNDEFINED", 9, 1);
            } else {
                _lfortran_copy_str_and_pad(asynchronous, asynchronous_len, "NO", 2, 1);
            }
        }
        if (iostat != NULL) {
            *iostat = 0;
            // iomsg is left unchanged on success per Fortran standard
        }
        if (action != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(action, action_len, "UNDEFINED", 9, 1);
            } else if (read_access && write_access) {
                _lfortran_copy_str_and_pad(action, action_len, "READWRITE", 9, 1);
            } else if (read_access) {
                _lfortran_copy_str_and_pad(action, action_len, "READ", 4, 1);
            } else if (write_access) {
                _lfortran_copy_str_and_pad(action, action_len, "WRITE", 5, 1);
            } else {
                _lfortran_copy_str_and_pad(action, action_len, "UNDEFINED", 9, 1);
            }
        }
        if (position != NULL) {
            if (fp == NULL || access_id == 2) {
                _lfortran_copy_str_and_pad(position, position_len, "UNDEFINED", 9, 1);
            } else {
                long current_pos = ftell(fp);
                if (current_pos < 0) {
                    _lfortran_copy_str_and_pad(position, position_len, "UNDEFINED", 9, 1);
                } else if (fseek(fp, 0, SEEK_END) != 0) {
                    _lfortran_copy_str_and_pad(position, position_len, "UNDEFINED", 9, 1);
                } else {
                    long end_pos = ftell(fp);
                    (void)fseek(fp, current_pos, SEEK_SET);
                    if (end_pos < 0) {
                        _lfortran_copy_str_and_pad(position, position_len, "UNDEFINED", 9, 1);
                    } else if (current_pos == 0) {
                        _lfortran_copy_str_and_pad(position, position_len, "REWIND", 6, 1);
                    } else if (current_pos == end_pos) {
                        _lfortran_copy_str_and_pad(position, position_len, "APPEND", 6, 1);
                    } else {
                        _lfortran_copy_str_and_pad(position, position_len, "ASIS", 4, 1);
                    }
                }
            }
        }
        if (recl != NULL) {
            *recl = inquire_recl(is_connected, access_id, unit_recl);
        }
    }
    if (unit_num != -1) {
        bool unit_file_bin;
        int access_id = -1;
        bool read_access = true;
        bool write_access;
        int delim_mode;
        bool blank_zero;
        int decimal_mode;
        int sign_mode;
        int encoding_mode;
        int round_mode_val;
        int pad_mode;
        int32_t unit_recl = 0;
        FILE *fp = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, NULL, &write_access, &delim_mode, &blank_zero, &unit_recl, &sign_mode, &decimal_mode, &encoding_mode, &round_mode_val, &pad_mode);
        if (fp) read_access = find_unit(unit_num)->read_access;
        
        if (exists != NULL) {
            *exists = (unit_num >= 0 || fp != NULL);
        }

        if (number != NULL) {
            if (fp != NULL) {
                *number = unit_num;
            } else {
                *number = -1;
            }
        }
        bool is_connected = (fp != NULL);
        if (write != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(write, write_len, "UNKNOWN", 7, 1);
            } else if (write_access) {
                _lfortran_copy_str_and_pad(write, write_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(write, write_len, "NO", 2, 1);
            }
        } if (read != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(read, read_len, "UNKNOWN", 7, 1);
            } else if (read_access) {
                _lfortran_copy_str_and_pad(read, read_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(read, read_len, "NO", 2, 1);
            }
        } if (readwrite != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(readwrite, readwrite_len, "UNKNOWN", 7, 1);
            } else if (read_access && write_access) {
                _lfortran_copy_str_and_pad(readwrite, readwrite_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(readwrite, readwrite_len, "NO", 2, 1);
            }
        }
        if (access != NULL) {
            char *access_str = "UNDEFINED";
            if (access_id == 0) {
                access_str = "SEQUENTIAL";
            } else if (access_id == 1) {
                access_str = "STREAM";
            } else if (access_id == 2) {
                access_str = "DIRECT";
            }
            _lfortran_copy_str_and_pad(access, access_len, access_str, strlen(access_str), 1);
        }
        if (named != NULL || name != NULL) {
            bool dummy_unit_file_bin;
            char *unit_name = is_connected
                ? get_file_name_from_unit(unit_num, &dummy_unit_file_bin)
                : NULL;
            bool is_named = is_connected && unit_name != NULL
                && !is_scratch_filename(unit_name);
            if (named != NULL) {
                *named = is_named;
            }
            if (name != NULL && is_connected) {
                if (is_named) {
                    _lfortran_copy_str_and_pad(name, name_len, unit_name, strlen(unit_name), 1);
                } else {
                    _lfortran_copy_str_and_pad(name, name_len, "", 0, 1);
                }
            }
        }
        if (blank != NULL) {
            // For formatted files only
            if (unit_file_bin || fp == NULL) {
                _lfortran_copy_str_and_pad(blank, blank_len, "UNDEFINED", 9, 1);
            } else {
                if (blank_zero) {
                    _lfortran_copy_str_and_pad(blank, blank_len, "ZERO", 4, 1);
                } else {
                    _lfortran_copy_str_and_pad(blank, blank_len, "NULL", 4, 1);
                }
            }
        }
        if (delim != NULL) {
            if (unit_file_bin || fp == NULL) {
                _lfortran_copy_str_and_pad(delim, delim_len, "UNDEFINED", 9, 1);
            } else if (delim_mode == 1) {
                _lfortran_copy_str_and_pad(delim, delim_len, "APOSTROPHE", 10, 1);
            } else if (delim_mode == 2) {
                _lfortran_copy_str_and_pad(delim, delim_len, "QUOTE", 5, 1);
            } else {
                _lfortran_copy_str_and_pad(delim, delim_len, "NONE", 4, 1);
            }
        }
        if (pad != NULL) {
            if (unit_file_bin || !is_connected) {
                _lfortran_copy_str_and_pad(pad, pad_len, "UNDEFINED", 9, 1);
            } else {
                if (pad_mode == 0) {
                    _lfortran_copy_str_and_pad(pad, pad_len, "NO", 2, 1);
                } else {
                    _lfortran_copy_str_and_pad(pad, pad_len, "YES", 3, 1);
                }
            }
        }
        if (opened != NULL) {
            *opened = (fp != NULL);
        }
        if (pos != NULL && fp != NULL) {
            int64_t p = inquire_file_position(fp);
            if (!unit_file_bin && access_id == 0) {
                int32_t nl = count_newlines_up_to(find_unit(unit_num), fp, p);
                if (nl > 0) {
                    *pos = p - nl;
                } else {
                    *pos = p + 1;
                }
            } else {
                *pos = p + 1;
            }
        }
        if (size != NULL && fp != NULL) {
            *size = inquire_file_size(fp);
        }
        if (recl != NULL) {
            *recl = inquire_recl(is_connected, access_id, unit_recl);
        }
        if (sequential != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(sequential, sequential_len, "UNKNOWN", 7, 1);
             } else
            if (access_id == 0) {
                _lfortran_copy_str_and_pad(sequential, sequential_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(sequential, sequential_len, "NO", 2, 1);
            }
        }
        if (direct != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(direct, direct_len, "UNKNOWN", 7, 1);
            } else if (access_id == 2) {
                _lfortran_copy_str_and_pad(direct, direct_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(direct, direct_len, "NO", 2, 1);
            }
        }
        if (form != NULL) {
            if (fp == NULL) {
                _lfortran_copy_str_and_pad(form, form_len, "UNDEFINED", 9, 1);
            } else if (unit_file_bin) {
                _lfortran_copy_str_and_pad(form, form_len, "UNFORMATTED", 11, 1);
            } else {
                _lfortran_copy_str_and_pad(form, form_len, "FORMATTED", 9, 1);
            }
        }
        if (formatted != NULL) {
            if (fp == NULL) {
                _lfortran_copy_str_and_pad(formatted, formatted_len, "UNKNOWN", 7, 1);
            } else if (!unit_file_bin) {
                _lfortran_copy_str_and_pad(formatted, formatted_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(formatted, formatted_len, "NO", 2, 1);
            }
        }
        if (unformatted != NULL) {
            if (fp == NULL) {
                _lfortran_copy_str_and_pad(unformatted, unformatted_len, "UNKNOWN", 7, 1);
            } else if (unit_file_bin) {
                _lfortran_copy_str_and_pad(unformatted, unformatted_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(unformatted, unformatted_len, "NO", 2, 1);
            }
        }
        if (nextrec != NULL && access_id == 2 && fp != NULL) {
            long current_pos = ftell(fp);
            long long nextrec_ll = ((long long)current_pos + (long long)unit_recl - 1) / (long long)unit_recl + 1;
            *nextrec = (int32_t)nextrec_ll;
        }
        if (decimal != NULL) {
            if (unit_file_bin || fp == NULL) {
                _lfortran_copy_str_and_pad(decimal, decimal_len, "UNDEFINED", 9, 1);
            } else {
                if (decimal_mode == 1) {
                    _lfortran_copy_str_and_pad(decimal, decimal_len, "COMMA", 5, 1);
                } else {
                    _lfortran_copy_str_and_pad(decimal, decimal_len, "POINT", 5, 1);
                }
            }
        }
        if (sign != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(sign, sign_len, "UNDEFINED", 9, 1);
            } else {
                if (sign_mode == 1) {
                    _lfortran_copy_str_and_pad(sign, sign_len, "PLUS", 4, 1);
                } else if (sign_mode == 2) {
                    _lfortran_copy_str_and_pad(sign, sign_len, "SUPPRESS", 8, 1);
                } else {
                    _lfortran_copy_str_and_pad(sign, sign_len, "PROCESSOR_DEFINED", 17, 1);
                }
            }
        }
        if (encoding != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(encoding, encoding_len, "UNKNOWN", 7, 1);
            } else if (unit_file_bin) {
                _lfortran_copy_str_and_pad(encoding, encoding_len, "UNDEFINED", 9, 1);
            } else {
                if (encoding_mode == 1) {
                    _lfortran_copy_str_and_pad(encoding, encoding_len, "UTF-8", 5, 1);
                } else {
                    _lfortran_copy_str_and_pad(encoding, encoding_len, "DEFAULT", 7, 1);
                }
            }
        }
        if (stream != NULL) {
            if (fp == NULL) {
                _lfortran_copy_str_and_pad(stream, stream_len, "UNKNOWN", 7, 1);
             } else
            if (access_id == 1) {
                _lfortran_copy_str_and_pad(stream, stream_len, "YES", 3, 1);
            } else {
                _lfortran_copy_str_and_pad(stream, stream_len, "NO", 2, 1);
            }
        }
        if (round != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(round, round_len, "UNDEFINED", 9, 1);
            } else {
                if (round_mode_val == 1) {
                    _lfortran_copy_str_and_pad(round, round_len, "UP", 2, 1);
                } else if (round_mode_val == 2) {
                    _lfortran_copy_str_and_pad(round, round_len, "DOWN", 4, 1);
                } else if (round_mode_val == 3) {
                    _lfortran_copy_str_and_pad(round, round_len, "ZERO", 4, 1);
                } else if (round_mode_val == 4) {
                    _lfortran_copy_str_and_pad(round, round_len, "NEAREST", 7, 1);
                } else if (round_mode_val == 5) {
                    _lfortran_copy_str_and_pad(round, round_len, "COMPATIBLE", 10, 1);
                } else {
                    _lfortran_copy_str_and_pad(round, round_len, "PROCESSOR_DEFINED", 17, 1);
                }
            }
        }
        if (pending != NULL) {
            *pending = false;
        }
        if (asynchronous != NULL) {
            if (!fp) {
                _lfortran_copy_str_and_pad(asynchronous, asynchronous_len, "UNDEFINED", 9, 1);
            } else {
                _lfortran_copy_str_and_pad(asynchronous, asynchronous_len, "NO", 2, 1);
            }
        }
        if (iostat != NULL) {
            *iostat = 0;
            // iomsg is left unchanged on success per Fortran standard
        }
        if (action != NULL) {
            if (!is_connected) {
                _lfortran_copy_str_and_pad(action, action_len, "UNDEFINED", 9, 1);
            } else if (read_access && write_access) {
                _lfortran_copy_str_and_pad(action, action_len, "READWRITE", 9, 1);
            } else if (read_access) {
                _lfortran_copy_str_and_pad(action, action_len, "READ", 4, 1);
            } else if (write_access) {
                _lfortran_copy_str_and_pad(action, action_len, "WRITE", 5, 1);
            } else {
                _lfortran_copy_str_and_pad(action, action_len, "UNDEFINED", 9, 1);
            }
        }
        if (position != NULL) {
            if (fp == NULL || access_id == 2) {
                _lfortran_copy_str_and_pad(position, position_len, "UNDEFINED", 9, 1);
            } else {
                long current_pos = ftell(fp);
                if (current_pos < 0) {
                    _lfortran_copy_str_and_pad(position, position_len, "UNDEFINED", 9, 1);
                } else if (fseek(fp, 0, SEEK_END) != 0) {
                    _lfortran_copy_str_and_pad(position, position_len, "UNDEFINED", 9, 1);
                } else {
                    long end_pos = ftell(fp);
                    (void)fseek(fp, current_pos, SEEK_SET);
                    if (end_pos < 0) {
                        _lfortran_copy_str_and_pad(position, position_len, "UNDEFINED", 9, 1);
                    } else if (current_pos == 0) {
                        _lfortran_copy_str_and_pad(position, position_len, "REWIND", 6, 1);
                    } else if (current_pos == end_pos) {
                        _lfortran_copy_str_and_pad(position, position_len, "APPEND", 6, 1);
                    } else {
                        _lfortran_copy_str_and_pad(position, position_len, "ASIS", 4, 1);
                    }
                }
            }
        }
    }
}

LFORTRAN_API void _lfortran_rewind(int32_t unit_num, int32_t* iostat, char* iomsg, int64_t iomsg_len)
{
    if (iostat != NULL) {
        *iostat = 0;
    }
    bool unit_file_bin;
    int access_id = -1;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if( filep == NULL ) {
        // Per Fortran standard, REWIND on a unit not connected has no effect
        return;
    }
    if (access_id == 2) {
        if (iostat != NULL) {
            *iostat = 5002;
            if (iomsg != NULL && iomsg_len > 0) {
                char msg[100];
                snprintf(msg, sizeof(msg), "REWIND cannot be used on UNIT %d opened with DIRECT access.", unit_num);
                _lfortran_copy_str_and_pad(iomsg, iomsg_len, msg, strlen(msg), 1);
            }
            return;
        } else {
            printf("REWIND cannot be used on UNIT %d opened with DIRECT access.\n", unit_num);
            error_exit();
        }
    }
    terminate_pending_record(find_unit(unit_num), filep);
    unf_write_pending_discard(unit_num);
    if (fseek(filep, 0, SEEK_SET) != 0) {
        if (iostat != NULL) {
            *iostat = -1;
            if (iomsg != NULL && iomsg_len > 0) {
                char *msg = strerror(errno);
                _lfortran_copy_str_and_pad(iomsg, iomsg_len, msg, strlen(msg), 1);
            }
            return;
        } else {
            printf("REWIND failed for UNIT %d.\n", unit_num);
            error_exit();
        }
    }
    rewind(filep);
    struct UNIT_FILE *uf = find_unit(unit_num);
    if (uf) uf->may_have_trailing_data = true;
    seq_unf_state_reset(uf);
    list_dir_state_reset(uf);
    pos_nl_reset(uf);
}

LFORTRAN_API void _lfortran_endfile(int32_t unit_num, int32_t *iostat, char *iomsg, int64_t iomsg_len)
{
    if (iostat != NULL) {
        *iostat = 0;
    }
    if (iomsg != NULL && iomsg_len > 0) {
        iomsg[0] = '\0';
        pad_with_spaces(iomsg, 0, iomsg_len);
    }
    bool unit_file_bin;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if( filep == NULL ) {
        // Implicit open: ENDFILE on an unconnected unit opens "fort.<unit>"
        char fort_filename[64];
        snprintf(fort_filename, sizeof(fort_filename), "fort.%d", unit_num);
        filep = fopen(fort_filename, "w+");
        if (!filep) {
            if (iostat != NULL) {
                *iostat = 5001;
                if (iomsg != NULL && iomsg_len > 0) {
                    char *msg = "Cannot open implicit file for ENDFILE.";
                    _lfortran_copy_str_and_pad(iomsg, iomsg_len, msg, strlen(msg), 1);
                }
                return;
            }
            fprintf(stderr, "Runtime Error: Cannot open file '%s' for implicit unit %d.\n",
                fort_filename, unit_num);
            error_exit();
        }
        char* fname = (char*)internal_malloc(strlen(fort_filename) + 1);
        strcpy(fname, fort_filename);
        store_unit_file(unit_num, fname, filep, false, 0, true, true, 0, false, 0, 0, 0, 0, 0, 1);
    }
    struct UNIT_FILE *uf = find_unit(unit_num);
    terminate_pending_record(uf, filep);
    unf_write_pending_discard(unit_num);
    fflush(filep);
    long pos = ftell(filep);
    if (pos >= 0) {
        (void)!ftruncate(lfortran_fileno(filep), pos);
        if (uf) uf->may_have_trailing_data = false;
    }
    if (uf) uf->after_endfile = true;
    pos_nl_reset(uf);
}

LFORTRAN_API void _lfortran_backspace(int32_t unit_num, int32_t *iostat, char *iomsg,  int64_t iomsg_len)
{
    if (iostat != NULL) {
        *iostat = 0;
    }
    if (iomsg != NULL && iomsg_len > 0) {
        iomsg[0] = '\0';
        pad_with_spaces(iomsg, 0, iomsg_len);
    }
    bool unit_file_bin;
    int access_id = -1;
    FILE* fd = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (fd == NULL) {
        if (iostat != NULL) {
            *iostat = 5001;
            if (iomsg != NULL && iomsg_len > 0) {
                char *msg = "Specified UNIT is not created or connected.";
                _lfortran_copy_str_and_pad(iomsg, iomsg_len, msg, strlen(msg), 1);
            }
            return;
        }
        fprintf(stderr, "Specified UNIT %d in BACKSPACE is not created or connected.\n", unit_num);
        error_exit();
    }
    struct UNIT_FILE *uf = find_unit(unit_num);
    pos_nl_reset(uf);

    if (unit_file_bin && access_id == 0) {
        bool after_endfile = uf->after_endfile;
        uf->may_have_trailing_data = true;
        seq_unf_state_reset(uf);
        // Only step back over the end-of-file record
        if (after_endfile) {
            clearerr(fd);
            return;
        }
        long pos = ftell(fd);
        if (pos == 0) {
            return;
        }
        int32_t marker = -1;
        long marker_size = (long)sizeof(int32_t);
        if (pos < 2 * marker_size
                || fseek(fd, pos - marker_size, SEEK_SET) != 0
                || unf_fread(&marker, sizeof(int32_t), 1, fd, unit_num) != 1
                || marker < 0 || (long)marker > pos - 2 * marker_size
                || fseek(fd, pos - 2 * marker_size - (long)marker, SEEK_SET) != 0) {
            if (iostat != NULL) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid record marker in BACKSPACE on unit %d.\n", unit_num);
            error_exit();
        }
        return;
    }

    list_dir_state_reset(uf);
    terminate_pending_record(uf, fd);
    unf_write_pending_discard(unit_num);
    if (uf) uf->may_have_trailing_data = true;
    if (uf && uf->after_endfile) {
        uf->after_endfile = false;
        clearerr(fd);
        fseek(fd, 0, SEEK_CUR);
        return;
    }
    fflush(fd);
    long pos = ftell(fd);
    if (pos <= 0) {
        rewind(fd);
        return;
    }

    int ch;
    pos--;  // Step back from EOF
    while (pos > 0) {
        fseek(fd, --pos, SEEK_SET);
        ch = input_getc(fd);
        if (ch == '\n') {
            fseek(fd, pos + 1, SEEK_SET);  // Move to just after the previous newline
            return;
        }
    }

    // If no newline found, rewind to beginning
    rewind(fd);
}

LFORTRAN_API void _lfortran_seek_record(int32_t unit_num, int32_t rec, int32_t *iostat)
{
    if (iostat != NULL) {
        *iostat = 0;
    }

    bool unit_file_bin;
    int access_id = -1;
    bool read_access = false, write_access = false;
    int delim = 0;
    bool blank_zero = false;
    int32_t unit_recl = 0;

    FILE* fp = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, 
                                          &read_access, &write_access, &delim, 
                                          &blank_zero, &unit_recl, NULL, NULL, NULL, NULL, NULL);
    if (fp == NULL) {
        if (iostat != NULL) {
            *iostat = 5001; // unit not connected
            return;
        } else {
            fprintf(stderr, "Runtime Error: Specified UNIT %d is not created or connected.\n", unit_num);
            error_exit();
        }
    }

    if (access_id != 2) {  // 2 = DIRECT access
        if (iostat != NULL) {
            *iostat = 5002; // not a direct access file
            return;
        } else {
            fprintf(stderr, "Runtime Error: REC= specified for non-direct access UNIT %d.\n", unit_num);
            error_exit();
        }
    }

    if (unit_recl <= 0) {
        if (iostat != NULL) {
            *iostat = 5003; // RECL not set or invalid
            return;
        } else {
            fprintf(stderr, "Runtime Error: RECL not set or invalid for UNIT %d.\n", unit_num);
            error_exit();
        }
    }

    if (rec <= 0) {
        if (iostat != NULL) {
            *iostat = 5004; // invalid record number
            return;
        } else {
            fprintf(stderr, "Runtime Error: Invalid REC value %lld for UNIT %d (must be > 0).\n", 
                    (long long)rec, unit_num);
            error_exit();
        }
    }
    long long offset_ll = (long long)(rec - 1) * (long long)unit_recl;


    // Seek to the record position
#if defined(_WIN32)
    int seek_result = fseek(fp, (long)offset_ll, SEEK_SET);
#else
    int seek_result = fseeko(fp, (off_t)offset_ll, SEEK_SET);
#endif

    if (seek_result != 0) {
        if (iostat != NULL) {
            if (input_error(fp)) {
                *iostat = 5005; // seek error
            } else if (input_eof(fp)) {
                *iostat = 0;
                return;
            } else {
                *iostat = 5006; // unknown seek error
            }
            return;
        } else {
            int err = errno;
            if (err != 0) {
                fprintf(stderr, "Runtime Error: Cannot seek to record %lld on UNIT %d: %s\n",
                        (long long)rec, unit_num, strerror(err));
            } else {
                fprintf(stderr, "Runtime Error: Cannot seek to record %lld on UNIT %d.\n",
                        (long long)rec, unit_num);
            }
            error_exit();
        }
    }
}

// IOSTAT= of a READ of a record that a direct access file does not have
enum { LFORTRAN_IOSTAT_NO_RECORD = 5030 };

// Position a unit connected for direct access at record `rec` for a READ. It is
// an error, not an end-of-file condition, if the file has no such record.
LFORTRAN_API void _lfortran_seek_record_for_read(int32_t unit_num, int32_t rec, int32_t *iostat)
{
    _lfortran_seek_record(unit_num, rec, iostat);
    if (iostat != NULL && *iostat != 0) return;
    FILE* fp = get_file_pointer_from_unit(unit_num, NULL, NULL, NULL, NULL, NULL,
                                          NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    int c = input_getc(fp);
    if (c != EOF) {
        input_ungetc(c, fp);
        return;
    }
    if (!input_eof(fp)) return; // not readable: reported by the data transfer
    if (iostat != NULL) {
        *iostat = LFORTRAN_IOSTAT_NO_RECORD;
        return;
    }
    fprintf(stderr, "Runtime Error: Record %d of UNIT %d does not exist.\n", rec, unit_num);
    error_exit();
}

// In COMMA decimal edit mode the decimal symbol of a numeric input field is a
// comma and the list-directed value separator is a semicolon. Rewriting the
// text in place (',' -> '.', ';' -> ',') lets the POINT mode scanners read it;
// the rewrite preserves the length, so record offsets stay valid. It must only
// be applied to numeric input, never to character input.
static void normalize_numeric_input(char* buf, int decimal_mode) {
    if (decimal_mode != 1 || buf == NULL) return;
    for (int64_t i = 0; buf[i] != '\0'; i++) {
        if (buf[i] == ',') {
            buf[i] = '.';
        } else if (buf[i] == ';') {
            buf[i] = ',';
        }
    }
}

// The value separator of a list-directed record is a semicolon when the
// decimal edit mode is COMMA and a comma otherwise (F2018 13.10.2).
static char list_directed_separator(int32_t decimal_mode) {
    return decimal_mode == 1 ? ';' : ',';
}

static int64_t list_directed_repeat_prefix(const char *s, int64_t len,
        int64_t *count);

typedef enum {
    LD_REPEAT_NONE = 0, // The item reads its value from the file.
    LD_REPEAT_NULL,     // A null value: the item keeps its value.
    LD_REPEAT_VALUE     // The item takes the constant c of an r*c.
} list_directed_repeat_kind;

// Takes the next value of the repeat that the items of the current
// list-directed READ on the unit whose repeat state is `uf` are taking.
// For LD_REPEAT_VALUE, `*text` and `*text_len` are its constant c, which
// stays valid until the end of the statement.
static list_directed_repeat_kind list_directed_repeat_next(struct UNIT_FILE *uf,
        const char **text, int64_t *text_len) {
    if (!uf || uf->lf_list_dir_repeat_remaining <= 0) {
        return LD_REPEAT_NONE;
    }
    uf->lf_list_dir_repeat_remaining--;
    if (uf->lf_list_dir_repeat_text == NULL) {
        return LD_REPEAT_NULL;
    }
    *text = uf->lf_list_dir_repeat_text;
    *text_len = uf->lf_list_dir_repeat_len;
    return LD_REPEAT_VALUE;
}

// Starts the repeat r*c or r* when the list-directed value `token` of
// length `len`, just read from the unit whose repeat state is `uf`, is one.
// This item takes its first value: for LD_REPEAT_VALUE, c starts at
// `token + *value_offset`. The following items of the statement take the
// other r - 1 values.
static list_directed_repeat_kind list_directed_repeat_start(struct UNIT_FILE *uf,
        const char *token, int64_t len, int64_t *value_offset) {
    int64_t count = 0;
    int64_t prefix = list_directed_repeat_prefix(token, len, &count);
    if (prefix == 0) {
        return LD_REPEAT_NONE;
    }
    if (uf) {
        list_dir_state_reset(uf);
        if (count > 1) {
            uf->lf_list_dir_repeat_remaining = count - 1;
            if (prefix < len) {
                char *text = (char *)internal_malloc((size_t)(len - prefix) + 1);
                memcpy(text, token + prefix, (size_t)(len - prefix));
                text[len - prefix] = '\0';
                uf->lf_list_dir_repeat_text = text;
                uf->lf_list_dir_repeat_len = len - prefix;
            }
        }
    }
    *value_offset = prefix;
    return prefix < len ? LD_REPEAT_VALUE : LD_REPEAT_NULL;
}

// Where the list-directed items of one READ call take their values from:
// the connection and repeat state of the unit (or of the standard input
// for unit -1), looked up once, so that an array read does not search the
// unit table for each of its elements.
typedef struct {
    FILE *filep;
    int32_t unit_num;
    struct UNIT_FILE *state;
    int decimal_mode;
    char lsep;
} list_directed_input;

static void list_directed_input_init(list_directed_input *in, FILE *filep,
        int32_t unit_num) {
    in->filep = filep;
    in->unit_num = unit_num;
    in->state = list_dir_unit(unit_num);
    in->decimal_mode = _lfortran_get_decimal_mode(unit_num);
    in->lsep = in->decimal_mode == 1 ? ';' : ',';
}

// At the end of the file the end-of-statement processing
// (_lfortran_empty_read) is skipped, so the values of a pending repeat could
// reach the next READ on the unit. They are dropped here as soon as an item
// fails.
// Returns whether the item was read.
static bool list_directed_item_end(const list_directed_input *in,
        int32_t *iostat) {
    if (iostat && *iostat != 0) {
        list_dir_state_reset(in->state);
        if (*iostat == -1 && in->unit_num != -1 && in->state && in->state->access_id == 0) {
            in->state->after_endfile = true;
        }
        return false;
    }
    return true;
}

// The compiler calls a _lfortran_read_* function for each item of a
// list-directed or unformatted READ, with `*iostat` set to 0 before the first
// one. An item that fails ends the statement: the functions called for the
// items after it do nothing, so they keep the values of those items and the
// status of the statement. Without `iostat` a failure stops the program.
static bool read_already_failed(const int32_t *iostat) {
    return iostat && *iostat != 0;
}

static void skip_trailing_comma(FILE *filep, char lsep);

typedef enum {
    LD_TOKEN_OK = 0,
    LD_TOKEN_EARLY,
    LD_TOKEN_REPEAT,
    LD_TOKEN_NULL
} list_directed_token_status;

// Reads the next list-directed value of the unit into `buffer`. A value
// longer than the buffer is consumed whole; with an `overflow_message` it is
// an error, without one it is truncated to fit the buffer.
static list_directed_token_status read_list_directed_token(
        const list_directed_input *in, int32_t *iostat, char *buffer,
        size_t buffer_len, const char *eof_message,
        const char *overflow_message, int *out_delim) {
    FILE *filep = in->filep;
    char lsep = in->lsep;
    const char *text = NULL;
    int64_t text_len = 0;
    switch (list_directed_repeat_next(in->state, &text, &text_len)) {
        case LD_REPEAT_NULL:
            return LD_TOKEN_REPEAT;
        case LD_REPEAT_VALUE:
            if ((size_t)text_len >= buffer_len) {
                if (overflow_message) {
                    if (iostat) { *iostat = 1; return LD_TOKEN_EARLY; }
                    fprintf(stderr, "%s\n", overflow_message);
                    error_exit();
                }
                text_len = (int64_t)buffer_len - 1;
            }
            memcpy(buffer, text, (size_t)text_len);
            buffer[text_len] = '\0';
            // The separator after the value was read with its repeat count.
            if (out_delim) *out_delim = lsep;
            return LD_TOKEN_OK;
        default:
            break;
    }
    int c;
    while ((c = input_getc(filep)) != EOF && isspace(c)) {}
    if (c == EOF) {
        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return LD_TOKEN_EARLY; }
        fprintf(stderr, "%s\n", eof_message);
        error_exit();
    }
    if (c == lsep) {
        if (out_delim) *out_delim = c;
        return LD_TOKEN_EARLY;
    }
    if (c == '/') {
        input_ungetc(c, filep);
        if (out_delim) *out_delim = c;
        return LD_TOKEN_EARLY;
    }

    size_t len = 0;
    bool overflow = false;
    do {
        if (len + 1 < buffer_len) {
            buffer[len++] = (char)c;
        } else if (overflow_message && iostat) {
            // Consume the rest of the value, so that the next READ starts
            // after it, and report the error below.
            overflow = true;
        } else if (overflow_message) {
            fprintf(stderr, "%s\n", overflow_message);
            error_exit();
        }
        c = input_getc(filep);
    } while (c != EOF && !isspace(c) && c != lsep && c != '/');
    buffer[len] = '\0';
    if (c == lsep) {
        // trailing separator consumed
    } else if (c != EOF && c != ' ' && c != '\t') {
        // A blank after the value is not put back: the callers skip the
        // blanks after it, up to an optional separator.
        input_ungetc(c, filep);
    }
    if (out_delim) *out_delim = c;
    if (overflow) {
        *iostat = 1;
        return LD_TOKEN_EARLY;
    }

    int64_t value_offset = 0;
    switch (list_directed_repeat_start(in->state, buffer, (int64_t)len,
            &value_offset)) {
        case LD_REPEAT_NULL:
            // The item keeps its value; consume the separator after r*.
            if (c != lsep) {
                skip_trailing_comma(filep, lsep);
            }
            return LD_TOKEN_REPEAT;
        case LD_REPEAT_VALUE:
            memmove(buffer, buffer + value_offset, len - (size_t)value_offset + 1);
            break;
        default:
            break;
    }
    return LD_TOKEN_OK;
}

// Consume an optional trailing value separator (the separator after a value).
// This positions the stream so the next read call sees the start of its value.
static void skip_trailing_comma(FILE *filep, char lsep) {
    int c;
    while ((c = input_getc(filep)) != EOF && (c == ' ' || c == '\t')) {}
    if (c == lsep) return; // consumed
    if (c != EOF) input_ungetc(c, filep); // not a separator, push back
}

// Reads the next list-directed value of the standard input into `buffer`
// for the scalar token-based reads: the next value of a pending repeat, or a
// value from the input, which can be an r*c or r*. Returns LD_TOKEN_NULL for
// a null value, which leaves the item unchanged, and LD_TOKEN_EARLY with
// `*iostat` set at end of file.
static list_directed_token_status read_stdin_list_directed_token(
        const list_directed_input *in, char *buffer, size_t bufsize,
        int32_t *iostat)
{
    FILE *filep = in->filep;
    use_stdin_char_mode();
    if (bufsize == 0) {
        if (iostat) *iostat = 1;
        return LD_TOKEN_EARLY;
    }
    const char *text = NULL;
    int64_t text_len = 0;
    switch (list_directed_repeat_next(in->state, &text, &text_len)) {
        case LD_REPEAT_NULL:
            return LD_TOKEN_NULL;
        case LD_REPEAT_VALUE:
            snprintf(buffer, bufsize, "%.*s", (int)text_len, text);
            return LD_TOKEN_OK;
        default:
            break;
    }

    int c;
    do {
        c = input_getc(filep);
    } while (c != EOF && isspace((unsigned char)c));
#if defined(__EMSCRIPTEN__)
    // Same spurious-EOF recovery as in read_line: a record boundary
    // (e.g. a blank line) at the start of the whitespace skip looks
    // like end of file on the first read; the retry pulls the next line.
    if (c == EOF && filep == stdin) {
        clearerr(filep);
        do {
            c = input_getc(filep);
        } while (c != EOF && isspace((unsigned char)c));
    }
#endif

    if (c == EOF) {
        if (iostat) *iostat = input_end_status(filep);
        return LD_TOKEN_EARLY;
    }

    char lsep = in->lsep;
    if (c == lsep) {
        return LD_TOKEN_NULL;
    }
    if (c == '/') {
        // A slash ends the statement: this and all later items are null.
        input_ungetc(c, filep);
        return LD_TOKEN_NULL;
    }
    size_t i = 0;
    while (c != EOF && !isspace((unsigned char)c) && c != lsep && c != '/') {
        if (i + 1 < bufsize) {
            buffer[i++] = (char)c;
        }
        c = input_getc(filep);
    }
    buffer[i] = '\0';

    if (c == '/') {
        input_ungetc(c, filep);
    } else if (c != EOF && c != lsep) {
        // Skip the blanks after the value up to an optional separator.
        if (c != ' ' && c != '\t') {
            input_ungetc(c, filep);
        }
        skip_trailing_comma(filep, lsep);
    }

    int64_t value_offset = 0;
    switch (list_directed_repeat_start(in->state, buffer, (int64_t)i,
            &value_offset)) {
        case LD_REPEAT_NULL:
            return LD_TOKEN_NULL;
        case LD_REPEAT_VALUE:
            memmove(buffer, buffer + value_offset, i - (size_t)value_offset + 1);
            break;
        default:
            break;
    }
    return LD_TOKEN_OK;
}

static bool read_next_nonblank_stdin_line(char *buffer, int bufsize, int32_t *iostat)
{
    while (true) {
        if (!input_gets(buffer, bufsize, stdin)) {
            if (iostat) {
                *iostat = input_end_status(stdin);
                return false;
            }
            fprintf(stderr, "Error: Failed to read input.\n");
            error_exit();
        }

        bool nonblank = false;
        for (size_t i = 0; buffer[i] != '\0'; i++) {
            if (!isspace((unsigned char)buffer[i])) {
                nonblank = true;
                break;
            }
        }

        if (nonblank) {
            return true;
        }
    }
}

// The list-directed input of one integer(1) item.
static void read_list_directed_int8(int8_t *p, const list_directed_input *in,
        int32_t *iostat)
{
    char lsep = in->lsep;
    if (in->unit_num == -1) {
        char buffer[100];
        list_directed_token_status token_status = read_stdin_list_directed_token(
            in, buffer, sizeof(buffer), iostat);
        if (token_status == LD_TOKEN_NULL) return;
        if (token_status != LD_TOKEN_OK) {
            if (!iostat) {
                fprintf(stderr, "Error: Failed to read input.\n");
                error_exit();
            }
            return;
        }

        char *token = buffer;
        if (token == NULL) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input for int8_t.\n");
            error_exit();
        }

        char *endptr = NULL;
        errno = 0;
        long long_val = strtol(token, &endptr, 10);

        if (endptr == token || *endptr != '\0') {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input for int8_t.\n");
            error_exit();
        }

        if (errno == ERANGE || long_val < INT8_MIN || long_val > INT8_MAX) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Value %ld is out of integer(1) range.\n", long_val);
            error_exit();
        }

        *p = (int8_t)long_val;
        return;
    }

    FILE *filep = in->filep;
    char buffer[40];
    int c = 0;
    if (read_list_directed_token(in, iostat, buffer,
            sizeof(buffer), "Error: Invalid int8_t input from file (EOF).",
            NULL, &c) != LD_TOKEN_OK) {
        return;
    }
    char *endptr = NULL;
    errno = 0;
    long temp = strtol(buffer, &endptr, 10);
    if (endptr == buffer || *endptr != '\0' || errno == ERANGE) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid input for int8_t from file.\n");
        error_exit();
    }

    if (temp < INT8_MIN || temp > INT8_MAX) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Value %ld is out of integer(1) range (file).\n", temp);
        error_exit();
    }

    *p = (int8_t)temp;
    if (c != lsep) {
        skip_trailing_comma(filep, lsep);
    }
}

LFORTRAN_API void _lfortran_read_int8(int8_t *p, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    list_directed_input in;
    if (unit_num == -1) {
        list_directed_input_init(&in, stdin, -1);
        read_list_directed_int8(p, &in, iostat);
        list_directed_item_end(&in, iostat);
        return;
    }

    bool unit_file_bin;
    int access_mode;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_mode, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_mode == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for int8_t.\n");
                error_exit();
            }
            if (find_unit(unit_num)->seq_unf_pending < (int32_t)sizeof(int8_t)) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Error: Record too short for int8_t.\n");
                error_exit();
            }
            if (input_read(p, sizeof(int8_t), 1, filep) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read int8_t from sequential binary file.\n");
                error_exit();
            }
            find_unit(unit_num)->seq_unf_pending -= (int32_t)sizeof(int8_t);
        } else {
            if (input_read(p, sizeof(*p), 1, filep) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read int8_t from binary file.\n");
                error_exit();
            }
        }
    } else {
        list_directed_input_init(&in, filep, unit_num);
        read_list_directed_int8(p, &in, iostat);
        list_directed_item_end(&in, iostat);
    }
}

// The list-directed input of one integer(2) item.
static void read_list_directed_int16(int16_t *p, const list_directed_input *in,
        int32_t *iostat)
{
    char lsep = in->lsep;
    if (in->unit_num == -1) {
        char buffer[100];
        list_directed_token_status token_status = read_stdin_list_directed_token(
            in, buffer, sizeof(buffer), iostat);
        if (token_status == LD_TOKEN_NULL) return;
        if (token_status != LD_TOKEN_OK) {
            if (!iostat) {
                fprintf(stderr, "Error: Failed to read input.\n");
                error_exit();
            }
            return;
        }

        char *token = buffer;
        if (token == NULL) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input for int16_t.\n");
            error_exit();
        }

        char *endptr = NULL;
        errno = 0;
        long long_val = strtol(token, &endptr, 10);

        if (endptr == token || *endptr != '\0') {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input for int16_t.\n");
            error_exit();
        }

        if (errno == ERANGE || long_val < INT16_MIN || long_val > INT16_MAX) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Value %ld is out of integer(2) range.\n", long_val);
            error_exit();
        }

        *p = (int16_t)long_val;
        return;
    }

    FILE *filep = in->filep;
    // List-directed formatted read: handle null values and n* repeat counts.
    char buffer[40];
    int c = 0;
    if (read_list_directed_token(in, iostat, buffer,
            sizeof(buffer), "Error: Invalid int16_t input from file (EOF).",
            NULL, &c) != LD_TOKEN_OK) {
        return;
    }
    char *endptr = NULL;
    errno = 0;
    long temp = strtol(buffer, &endptr, 10);
    if (endptr == buffer || *endptr != '\0' || errno == ERANGE) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid input for int16_t from file.\n");
        error_exit();
    }

    if (temp < INT16_MIN || temp > INT16_MAX) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Value %ld is out of integer(2) range (file).\n", temp);
        error_exit();
    }

    *p = (int16_t)temp;
    if (c != lsep) {
        skip_trailing_comma(filep, lsep);
    }
}

LFORTRAN_API void _lfortran_read_int16(int16_t *p, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    list_directed_input in;
    if (unit_num == -1) {
        list_directed_input_init(&in, stdin, -1);
        read_list_directed_int16(p, &in, iostat);
        list_directed_item_end(&in, iostat);
        return;
    }

    bool unit_file_bin;
    int access_mode;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_mode, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_mode == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for int16_t.\n");
                error_exit();
            }
            if (find_unit(unit_num)->seq_unf_pending < (int32_t)sizeof(int16_t)) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Error: Record too short for int16_t.\n");
                error_exit();
            }
            if (unf_fread(p, sizeof(int16_t), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read int16_t from sequential binary file.\n");
                error_exit();
            }
            find_unit(unit_num)->seq_unf_pending -= (int32_t)sizeof(int16_t);
        } else {
            if (unf_fread(p, sizeof(*p), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read int16_t from binary file.\n");
                error_exit();
            }
        }
    } else {
        list_directed_input_init(&in, filep, unit_num);
        read_list_directed_int16(p, &in, iostat);
        list_directed_item_end(&in, iostat);
    }
}

// The list-directed input of one integer(4) item.
static void read_list_directed_int32(int32_t *p, const list_directed_input *in,
        int32_t *iostat)
{
    char lsep = in->lsep;
    if (in->unit_num == -1) {
        char buffer[100];
        list_directed_token_status token_status = read_stdin_list_directed_token(
            in, buffer, sizeof(buffer), iostat);
        if (token_status == LD_TOKEN_NULL) return;
        if (token_status != LD_TOKEN_OK) {
            if (!iostat) {
                fprintf(stderr, "Error: Failed to read input.\n");
                error_exit();
            }
            return;
        }

        char *token = buffer;
        if (token == NULL) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input for int32_t.\n");
            error_exit();
        }

        char *endptr = NULL;
        errno = 0;
        long long_val = strtol(token, &endptr, 10);

        if (endptr == token || *endptr != '\0') {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input for int32_t.\n");
            error_exit();
        }

        if (errno == ERANGE || long_val < INT32_MIN || long_val > INT32_MAX) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Value %ld is out of integer(4) range.\n", long_val);
            error_exit();
        }

        *p = (int32_t)long_val;
        return;
    }

    FILE *filep = in->filep;
    // List-directed formatted read: handle null values and n* repeat counts.
    char buffer[40];
    int c = 0;
    if (read_list_directed_token(in, iostat, buffer,
            sizeof(buffer), "Error: Invalid int32_t input from file (EOF).",
            NULL, &c) != LD_TOKEN_OK) {
        return;
    }
    char *endptr = NULL;
    errno = 0;
    long temp = strtol(buffer, &endptr, 10);
    if (endptr == buffer || *endptr != '\0' || errno == ERANGE) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid input for int32_t from file.\n");
        error_exit();
    }

    if (temp < INT32_MIN || temp > INT32_MAX) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Value %ld is out of integer(4) range (file).\n", temp);
        error_exit();
    }

    *p = (int32_t)temp;
    if (c != lsep) {
        skip_trailing_comma(filep, lsep);
    }
}

// Improved input validation for integer reading
// - Prevents auto-casting of invalid inputs to integers
LFORTRAN_API void _lfortran_read_int32(int32_t *p, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    list_directed_input in;
    if (unit_num == -1) {
        list_directed_input_init(&in, stdin, -1);
        read_list_directed_int32(p, &in, iostat);
        list_directed_item_end(&in, iostat);
        return;
    }

    bool unit_file_bin;
    int access_mode;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_mode, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Internal Compiler Error: No file found with given unit number %d.\n", unit_num);
        error_exit();
    }

    if (unit_file_bin) {
        if (access_mode == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Internal Compiler Error: Failed to read record marker for int32_t.\n");
                error_exit();
            }
            if (find_unit(unit_num)->seq_unf_pending < (int32_t)sizeof(int32_t)) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Internal Compiler Error: Record too short for int32_t.\n");
                error_exit();
            }
            if (unf_fread(p, sizeof(int32_t), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Internal Compiler Error: Failed to read int32_t from sequential binary file.\n");
                error_exit();
            }
            find_unit(unit_num)->seq_unf_pending -= (int32_t)sizeof(int32_t);
        } else {
            if (unf_fread(p, sizeof(int32_t), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Internal Compiler Error: Failed to read int32_t from stream file.\n");
                error_exit();
            }
        }
    } else {
        list_directed_input_init(&in, filep, unit_num);
        read_list_directed_int32(p, &in, iostat);
        list_directed_item_end(&in, iostat);
    }
}

// The list-directed input of one integer(8) item.
static void read_list_directed_int64(int64_t *p, const list_directed_input *in,
        int32_t *iostat)
{
    char lsep = in->lsep;
    if (in->unit_num == -1) {
        char buffer[100];
        list_directed_token_status token_status = read_stdin_list_directed_token(
            in, buffer, sizeof(buffer), iostat);
        if (token_status == LD_TOKEN_NULL) return;
        if (token_status != LD_TOKEN_OK) {
            if (!iostat) {
                fprintf(stderr, "Error: Failed to read input.\n");
                error_exit();
            }
            return;
        }

        char *token = buffer;
        if (token == NULL) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input for int64_t.\n");
            error_exit();
        }

        errno = 0;
        char *endptr = NULL;
        long long long_val = strtoll(token, &endptr, 10);

        if (endptr == token || *endptr != '\0') {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input for int64_t.\n");
            error_exit();
        }

        if (errno == ERANGE || long_val < INT64_MIN || long_val > INT64_MAX) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Value %lld is out of integer(8) range.\n", long_val);
            error_exit();
        }

        *p = (int64_t)long_val;
        return;
    }

    FILE *filep = in->filep;
    // List-directed formatted read: handle null values and n* repeat counts.
    char buf64[40];
    int c = 0;
    list_directed_token_status token_status = read_list_directed_token(
        in, iostat, buf64, sizeof(buf64),
        "Error: Invalid int64_t input from file (EOF).",
        "Error: Input token exceeds 39 characters.",
        &c);
    if (token_status != LD_TOKEN_OK) {
        return;
    }
    char *endptr = NULL;
    errno = 0;
    long long temp = strtoll(buf64, &endptr, 10);
    if (endptr == buf64 || *endptr != '\0' || errno == ERANGE) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid input for int64_t from file.\n");
        error_exit();
    }

    *p = (int64_t)temp;
    if (c != lsep) {
        skip_trailing_comma(filep, lsep);
    }
}

LFORTRAN_API void _lfortran_read_int64(int64_t *p, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    list_directed_input in;
    if (unit_num == -1) {
        list_directed_input_init(&in, stdin, -1);
        read_list_directed_int64(p, &in, iostat);
        list_directed_item_end(&in, iostat);
        return;
    }

    bool unit_file_bin;
    int access_mode;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_mode, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_mode == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for int64_t.\n");
                error_exit();
            }
            if (find_unit(unit_num)->seq_unf_pending < (int32_t)sizeof(int64_t)) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Error: Record too short for int64_t.\n");
                error_exit();
            }
            if (unf_fread(p, sizeof(int64_t), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read int64_t from sequential binary file.\n");
                error_exit();
            }
            find_unit(unit_num)->seq_unf_pending -= (int32_t)sizeof(int64_t);
        } else {
            if (unf_fread(p, sizeof(*p), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read int64_t from stream file.\n");
                error_exit();
            }
        }
    } else {
        list_directed_input_init(&in, filep, unit_num);
        read_list_directed_int64(p, &in, iostat);
        list_directed_item_end(&in, iostat);
    }
}

static void read_list_directed_int128(lf_int128 *p, const list_directed_input *in,
        int32_t *iostat)
{
    char lsep = in->lsep;
    if (in->unit_num == -1) {
        char buffer[128];
        list_directed_token_status token_status = read_stdin_list_directed_token(
            in, buffer, sizeof(buffer), iostat);
        if (token_status == LD_TOKEN_NULL) return;
        if (token_status != LD_TOKEN_OK) {
            if (!iostat) {
                fprintf(stderr, "Error: Failed to read input.\n");
                error_exit();
            }
            return;
        }
        lf_int128 val;
        if (lf_i128_from_decimal(buffer, strlen(buffer), &val) != 0) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input for int128.\n");
            error_exit();
        }
        *p = val;
        return;
    }

    FILE *filep = in->filep;
    char buf128[128];
    int c = 0;
    list_directed_token_status token_status = read_list_directed_token(
        in, iostat, buf128, sizeof(buf128),
        "Error: Invalid int128 input from file (EOF).",
        "Error: Input token exceeds 127 characters.",
        &c);
    if (token_status != LD_TOKEN_OK) {
        return;
    }
    lf_int128 val;
    if (lf_i128_from_decimal(buf128, strlen(buf128), &val) != 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid input for int128 from file.\n");
        error_exit();
    }
    *p = val;
    if (c != lsep) {
        skip_trailing_comma(filep, lsep);
    }
}

LFORTRAN_API void _lfortran_read_int128(uint8_t *p, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    lf_int128 *p128 = (lf_int128 *)p;
    list_directed_input in;
    if (unit_num == -1) {
        list_directed_input_init(&in, stdin, -1);
        read_list_directed_int128(p128, &in, iostat);
        list_directed_item_end(&in, iostat);
        return;
    }

    bool unit_file_bin;
    int access_mode;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_mode, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_mode == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for int128.\n");
                error_exit();
            }
            if (find_unit(unit_num)->seq_unf_pending < (int32_t)sizeof(lf_int128)) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Error: Record too short for int128.\n");
                error_exit();
            }
            if (unf_fread(p128, sizeof(lf_int128), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read int128 from sequential binary file.\n");
                error_exit();
            }
            find_unit(unit_num)->seq_unf_pending -= (int32_t)sizeof(lf_int128);
        } else {
            if (unf_fread(p128, sizeof(lf_int128), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read int128 from stream file.\n");
                error_exit();
            }
        }
    } else {
        list_directed_input_init(&in, filep, unit_num);
        read_list_directed_int128(p128, &in, iostat);
        list_directed_item_end(&in, iostat);
    }
}

// The list-directed input of one logical item.
static void read_list_directed_logical(bool *p, const list_directed_input *in,
        int32_t *iostat)
{
    char lsep = in->lsep;
    if (in->unit_num == -1) {
        char buffer[100];
        list_directed_token_status token_status = read_stdin_list_directed_token(
            in, buffer, sizeof(buffer), iostat);
        if (token_status == LD_TOKEN_NULL) return;
        if (token_status != LD_TOKEN_OK) {
            if (!iostat) {
                fprintf(stderr, "Error: Failed to read input.\n");
                error_exit();
            }
            return;
        }

        char *token = buffer;
        if (token == NULL) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input for logical.\n");
            error_exit();
        }

        for (int i = 0; token[i]; ++i) token[i] = tolower((unsigned char) token[i]);

        if (strcmp(token, "t") == 0 || strcmp(token, "true") == 0 ||
            strcmp(token, ".true.") == 0 || strcmp(token, ".true") == 0) {
            *p = true;
        } else if (strcmp(token, "f") == 0 || strcmp(token, "false") == 0 ||
                   strcmp(token, ".false.") == 0 || strcmp(token, ".false") == 0) {
            *p = false;
        } else {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid logical input '%s'. Use T, F, .true., .false., true, false\n", token);
            error_exit();
        }
        return;
    }

    FILE *filep = in->filep;
    char token[100];
    int c = 0;
    list_directed_token_status token_status = read_list_directed_token(
        in, iostat, token, sizeof(token),
        "Error: Invalid logical input from file (EOF).",
        "Error: Input token exceeds 99 characters.",
        &c);
    if (token_status != LD_TOKEN_OK) {
        return;
    }

    for (int i = 0; token[i]; ++i) token[i] = (char)tolower((unsigned char)token[i]);

    // Check token
    char *check_ptr = token;
    if (token[0] == '.') check_ptr++;
    
    if (check_ptr[0] == 't') {
        *p = true;
    } else if (check_ptr[0] == 'f') {
        *p = false;
    } else {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid logical input '%s'. Use T, F, .true., .false., true, false\n", token);
        error_exit();
    }
    if (c != lsep) skip_trailing_comma(filep, lsep);
}

// Logical read API

// The distance, in elements of `size` bytes, of the `count` equally spaced
// elements of an array from `first` to `last`
LFORTRAN_API int64_t _lfortran_element_stride(char *first, char *last, int64_t count, int64_t size)
{
    return count > 1 && size > 0 ? (last - first) / (size * (count - 1)) : 1;
}

LFORTRAN_API void _lfortran_read_array_int8(int8_t *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (stride == 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid zero stride in int8 array read.\n");
        error_exit();
    }

    if (unit_num == -1) {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, stdin, -1);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_int8(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access, write_access;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access, &write_access, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for int8 array.\n");
                error_exit();
            }
            int32_t bytes_needed = (int32_t)(array_size * sizeof(int8_t));
            if (find_unit(unit_num)->seq_unf_pending < bytes_needed) {
                if (iostat) {
                    // The elements in the record are defined
                    _lfortran_read_array_int8(p,
                        (int)(find_unit(unit_num)->seq_unf_pending / (int32_t)sizeof(int8_t)),
                        stride, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for int8 array.\n");
                error_exit();
            }
            if (stride == 1) {
                if (input_read(p, sizeof(int8_t), array_size, filep) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read int8_t array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    int8_t val;
                    if (input_read(&val, sizeof(int8_t), 1, filep) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read int8_t from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
            find_unit(unit_num)->seq_unf_pending -= bytes_needed;
        } else {
            if (stride == 1) {
                if (input_read(p, sizeof(int8_t), array_size, filep) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read int8_t array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    int8_t val;
                    if (input_read(&val, sizeof(int8_t), 1, filep) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read int8_t from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
        }
    } else {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_int8(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
    }
}

LFORTRAN_API void _lfortran_read_array_logical(void *p, int array_size, int kind, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (stride == 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid zero stride in logical array read.\n");
        error_exit();
    }

    if (unit_num == -1) {
        list_directed_input in;
        list_directed_input_init(&in, stdin, -1);
        for (int i = 0; i < array_size; i++) {
            char *elem = (char*)p + (int64_t)i * (int64_t)stride * kind;
            // A null value leaves the element unchanged.
            bool val = false;
            for (int b = 0; b < kind; b++) val = val || elem[b] != 0;
            read_list_directed_logical(&val, &in, iostat);
            if (!list_directed_item_end(&in, iostat)) {
                return;
            }
            memset(elem, 0, kind);
            *elem = val ? 1 : 0;
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access, write_access;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access, &write_access, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for logical array.\n");
                error_exit();
            }
            int32_t bytes_needed = (int32_t)(array_size * kind);
            if (find_unit(unit_num)->seq_unf_pending < bytes_needed) {
                if (iostat) {
                    // The elements in the record are defined
                    _lfortran_read_array_logical(p,
                        (int)(find_unit(unit_num)->seq_unf_pending / (int32_t)kind),
                        kind, stride, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for logical array.\n");
                error_exit();
            }
            if (stride == 1) {
                if (unf_fread(p, kind, array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read logical array from binary file.\n");
                    error_exit();
                }
            } else {
                char tmp[8];
                if (kind > 8) {
                    if (iostat) { *iostat = 1; return; }
                    fprintf(stderr, "Error: Unsupported logical kind size %d in strided read.\n", kind);
                    error_exit();
                }
                for (int i = 0; i < array_size; i++) {
                    if (unf_fread(tmp, kind, 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read logical from binary file.\n");
                        error_exit();
                    }
                    memcpy((char*)p + (int64_t)i * (int64_t)stride * kind, tmp, kind);
                }
            }
            find_unit(unit_num)->seq_unf_pending -= bytes_needed;
        } else {
            if (stride == 1) {
                if (unf_fread(p, kind, array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read logical array from binary file.\n");
                    error_exit();
                }
            } else {
                char tmp[8];
                if (kind > 8) {
                    if (iostat) { *iostat = 1; return; }
                    fprintf(stderr, "Error: Unsupported logical kind size %d in strided read.\n", kind);
                    error_exit();
                }
                for (int i = 0; i < array_size; i++) {
                    if (unf_fread(tmp, kind, 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read logical from binary file.\n");
                        error_exit();
                    }
                    memcpy((char*)p + (int64_t)i * (int64_t)stride * kind, tmp, kind);
                }
            }
        }
    } else {
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            char *elem = (char*)p + (int64_t)i * (int64_t)stride * kind;
            // A null value leaves the element unchanged.
            bool val = false;
            for (int b = 0; b < kind; b++) val = val || elem[b] != 0;
            read_list_directed_logical(&val, &in, iostat);
            if (!list_directed_item_end(&in, iostat)) {
                return;
            }
            memset(elem, 0, kind);
            *elem = val ? 1 : 0;
        }
    }
}


LFORTRAN_API void _lfortran_read_array_int16(int16_t *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (stride == 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid zero stride in int16 array read.\n");
        error_exit();
    }

    if (unit_num == -1) {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, stdin, -1);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_int16(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access, write_access;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access, &write_access, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for int16 array.\n");
                error_exit();
            }
            int32_t bytes_needed = (int32_t)(array_size * sizeof(int16_t));
            if (find_unit(unit_num)->seq_unf_pending < bytes_needed) {
                if (iostat) {
                    // The elements in the record are defined
                    _lfortran_read_array_int16(p,
                        (int)(find_unit(unit_num)->seq_unf_pending / (int32_t)sizeof(int16_t)),
                        stride, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for int16 array.\n");
                error_exit();
            }
            if (stride == 1) {
                if (unf_fread(p, sizeof(int16_t), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read int16_t array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    int16_t val;
                    if (unf_fread(&val, sizeof(int16_t), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read int16_t from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
            find_unit(unit_num)->seq_unf_pending -= bytes_needed;
        } else {
            if (stride == 1) {
                if (unf_fread(p, sizeof(int16_t), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read int16_t array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    int16_t val;
                    if (unf_fread(&val, sizeof(int16_t), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read int16_t from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
        }
    } else {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_int16(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
    }
}

LFORTRAN_API void _lfortran_read_array_int32(int32_t *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;

    if (stride == 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid zero stride in int32 array read.\n");
        error_exit();
    }

    if (unit_num == -1) {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, stdin, -1);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_int32(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access, write_access;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access, &write_access, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for int32 array.\n");
                error_exit();
            }
            int32_t bytes_needed = (int32_t)(array_size * sizeof(int32_t));
            if (find_unit(unit_num)->seq_unf_pending < bytes_needed) {
                if (iostat) {
                    // The elements in the record are defined
                    _lfortran_read_array_int32(p,
                        (int)(find_unit(unit_num)->seq_unf_pending / (int32_t)sizeof(int32_t)),
                        stride, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for int32 array.\n");
                error_exit();
            }
            if (stride == 1) {
                if (unf_fread(p, sizeof(int32_t), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read int32_t array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    int32_t val;
                    if (unf_fread(&val, sizeof(int32_t), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read int32_t from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
            find_unit(unit_num)->seq_unf_pending -= bytes_needed;
        } else {
            if (stride == 1) {
                if (unf_fread(p, sizeof(int32_t), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read int32_t array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    int32_t val;
                    if (unf_fread(&val, sizeof(int32_t), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read int32_t from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
        }
    } else {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_int32(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
    }
}

LFORTRAN_API void _lfortran_read_array_int64(int64_t *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (stride == 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid zero stride in int64 array read.\n");
        error_exit();
    }

    if (unit_num == -1) {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, stdin, -1);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_int64(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access, write_access;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access, &write_access, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for int64 array.\n");
                error_exit();
            }
            int32_t bytes_needed = (int32_t)(array_size * sizeof(int64_t));
            if (find_unit(unit_num)->seq_unf_pending < bytes_needed) {
                if (iostat) {
                    // The elements in the record are defined
                    _lfortran_read_array_int64(p,
                        (int)(find_unit(unit_num)->seq_unf_pending / (int32_t)sizeof(int64_t)),
                        stride, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for int64 array.\n");
                error_exit();
            }
            if (stride == 1) {
                if (unf_fread(p, sizeof(int64_t), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read int64_t array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    int64_t val;
                    if (unf_fread(&val, sizeof(int64_t), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read int64_t from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
            find_unit(unit_num)->seq_unf_pending -= bytes_needed;
        } else {
            if (stride == 1) {
                if (unf_fread(p, sizeof(int64_t), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read int64_t array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    int64_t val;
                    if (unf_fread(&val, sizeof(int64_t), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read int64_t from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
        }
    } else {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_int64(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
    }
}

LFORTRAN_API void _lfortran_read_array_int128(uint8_t *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (stride == 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid zero stride in int128 array read.\n");
        error_exit();
    }
    lf_int128 *p128 = (lf_int128 *)p;

    if (unit_num == -1) {
        list_directed_input in;
        list_directed_input_init(&in, stdin, -1);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_int128(&p128[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access, write_access;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access, &write_access, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for int128 array.\n");
                error_exit();
            }
            int32_t bytes_needed = (int32_t)(array_size * sizeof(lf_int128));
            if (find_unit(unit_num)->seq_unf_pending < bytes_needed) {
                if (iostat) {
                    // The elements in the record are defined
                    _lfortran_read_array_int128(p,
                        (int)(find_unit(unit_num)->seq_unf_pending / (int32_t)sizeof(lf_int128)),
                        stride, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for int128 array.\n");
                error_exit();
            }
            if (stride == 1) {
                if (unf_fread(p128, sizeof(lf_int128), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read int128 array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    lf_int128 val;
                    if (unf_fread(&val, sizeof(lf_int128), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read int128 from binary file.\n");
                        error_exit();
                    }
                    p128[(int64_t)i * (int64_t)stride] = val;
                }
            }
            find_unit(unit_num)->seq_unf_pending -= bytes_needed;
        } else {
            if (stride == 1) {
                if (unf_fread(p128, sizeof(lf_int128), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read int128 array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    lf_int128 val;
                    if (unf_fread(&val, sizeof(lf_int128), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read int128 from binary file.\n");
                        error_exit();
                    }
                    p128[(int64_t)i * (int64_t)stride] = val;
                }
            }
        }
    } else {
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_int128(&p128[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
    }
}

// Reads the list-directed value that starts with the character `c` from
// the file: an optional repeat count r*, followed by a delimited character
// constant or by the characters up to the next blank, value separator or
// slash. Returns the text as read, with its length in `*len`, and the
// character after it in `*end`.
static char *read_list_directed_char_token(FILE *filep, int c, char lsep,
        int64_t *len, int *end) {
    size_t capacity = 64, n = 0, value_start = 0;
    char *text = (char *)internal_malloc(capacity);
    char delim = 0;
    bool digits = true;
    while (c != EOF) {
        if (n + 2 >= capacity) {
            capacity *= 2;
            text = (char *)internal_realloc(text, capacity);
        }
        if (delim) {
            text[n++] = (char)c;
            if (c == delim) {
                c = input_getc(filep);
                if (c != delim) {
                    break;
                }
                // A doubled delimiter stands for one delimiter.
                text[n++] = (char)c;
            }
        } else {
            if (isspace(c) || c == lsep || c == '/') {
                break;
            }
            if (n == value_start && (c == '\'' || c == '"')) {
                delim = (char)c;
            } else if (c == '*' && digits && n > 0) {
                value_start = n + 1;
            }
            digits = digits && isdigit(c);
            text[n++] = (char)c;
        }
        c = input_getc(filep);
    }
    text[n] = '\0';
    *len = (int64_t)n;
    *end = c;
    return text;
}

// Assigns the list-directed character constant `text` of length `len`,
// delimited or not, to the character variable `dest` of length `dest_len`.
static void list_directed_char_value(const char *text, int64_t len,
        char *dest, int64_t dest_len) {
    int64_t n = 0;
    if (len > 0 && (text[0] == '\'' || text[0] == '"')) {
        char delim = text[0];
        for (int64_t i = 1; i < len; i++) {
            if (text[i] == delim) {
                if (i + 1 >= len || text[i + 1] != delim) {
                    break;
                }
                i++;
            }
            if (n < dest_len) dest[n++] = text[i];
        }
    } else {
        n = len < dest_len ? len : dest_len;
        memcpy(dest, text, (size_t)n);
    }
    pad_with_spaces(dest, n, dest_len);
}

// The list-directed input of one character item of length `dest_len`.
static void read_list_directed_char(char *dest, int64_t dest_len,
        const list_directed_input *in, int32_t *iostat)
{
    char lsep = in->lsep;
    FILE *filep = in->filep;
    // Take the next value of a pending repeat first.
    const char *text = NULL;
    int64_t text_len = 0;
    switch (list_directed_repeat_next(in->state, &text, &text_len)) {
        case LD_REPEAT_NULL:
            return;
        case LD_REPEAT_VALUE:
            list_directed_char_value(text, text_len, dest, dest_len);
            return;
        default:
            break;
    }
    int c;
    while ((c = input_getc(filep)) != EOF && isspace(c)) {
    }
#if defined(__EMSCRIPTEN__)
    // Same spurious-EOF recovery as in read_stdin_list_directed_token
    // above, for a record boundary at the start of the skip when
    // reading the standard input.
    if (c == EOF && filep == stdin) {
        clearerr(filep);
        while ((c = input_getc(filep)) != EOF && isspace(c)) {
        }
    }
#endif

    if (c == EOF) {
        if (iostat) { *iostat = input_end_status(filep); return; }
        printf("Runtime error: End of file!\n");
        error_exit();
    }

    if (c == lsep) {
        return;
    }
    if (c == '/') {
        input_ungetc(c, filep);
        return;
    }

    int64_t len = 0;
    int end = EOF;
    char *token = read_list_directed_char_token(filep, c, lsep, &len, &end);
    if (end == '/') {
        input_ungetc(end, filep);
    } else if (end != lsep && end != EOF) {
        input_ungetc(end, filep);
        skip_trailing_comma(filep, lsep);
    }
    int64_t value_offset = 0;
    if (list_directed_repeat_start(in->state, token, len, &value_offset)
            != LD_REPEAT_NULL) {
        list_directed_char_value(token + value_offset, len - value_offset,
            dest, dest_len);
    }
    internal_free(token);
}

LFORTRAN_API void _lfortran_read_char(char **p, int64_t p_len, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;

    bool unit_file_bin;
    int access_id = 0;
    bool read_access = true, write_access = false;
    int delim_value = 0;
    FILE *filep;

    if (unit_num == -1) {
        filep = stdin;
        unit_file_bin = false;
        use_stdin_char_mode();
    } else {
        filep = get_file_pointer_from_unit(unit_num, &unit_file_bin,
                                           &access_id, &read_access, &write_access, &delim_value, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
        if (!filep) {
            if (iostat) { *iostat = 1; return; }
            printf("No file found with given unit\n");
            error_exit();
        }
        if (!read_access) {
            if (iostat) { *iostat = 5007; return; }
            fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
            error_exit();
        }
    }

    if (unit_file_bin) {
        if (access_id == 2 || access_id == 1) {
            int32_t data_length = (int32_t)p_len;
            if (input_read(*p, sizeof(char), data_length, filep) != (size_t)data_length) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                printf("Error reading data from file.\n");
                error_exit();
            }
            pad_with_spaces(*p, data_length, p_len);
        } else {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                printf("Error reading record marker from file.\n");
                error_exit();
            }

            if (find_unit(unit_num)->seq_unf_pending < p_len) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Error: Record too short for character.\n");
                error_exit();
            }
            if (input_read(*p, sizeof(char), (size_t)p_len, filep) != (size_t)p_len) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                printf("Error reading data from file.\n");
                error_exit();
            }
            find_unit(unit_num)->seq_unf_pending -= (int32_t)p_len;
        }

    } else {
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        read_list_directed_char(*p, p_len, &in, iostat);
        list_directed_item_end(&in, iostat);
    }
}


// Helper to convert Fortran D and Q exponent notation to E for C parsing
// Modifies buffer in-place, replacing D/d and Q/q with E
static void convert_fortran_d_exponent(char* buffer) {
    for (int i = 0; buffer[i] != '\0'; i++) {
        if (buffer[i] == 'D' || buffer[i] == 'd'
                || buffer[i] == 'Q' || buffer[i] == 'q') {
            buffer[i] = 'E';
        }
    }
}

// Normalize Fortran real tokens for C parsing.
// Handles D/d and Q/q exponents and legacy exponent shorthand such as `1.-3` -> `1.E-3`.
// Returns 1 if an exponent marker was inserted, 0 otherwise.
static int normalize_fortran_real_token(char* buffer, size_t buffer_capacity) {
    convert_fortran_d_exponent(buffer);

    for (int i = 1; buffer[i] != '\0'; i++) {
        if ((buffer[i] == '+' || buffer[i] == '-') &&
            isdigit((unsigned char)buffer[i + 1]) &&
            (isdigit((unsigned char)buffer[i - 1]) || buffer[i - 1] == '.')) {
            char prev = buffer[i - 1];
            if (prev == 'E' || prev == 'e' || prev == 'D' || prev == 'd') {
                continue;
            }
            size_t len = strlen(buffer);
            if (len + 1 >= buffer_capacity) {
                return 0;
            }
            memmove(&buffer[i + 1], &buffer[i], len - (size_t)i + 1);
            buffer[i] = 'E';
            return 1;
        }
    }
    return 0;
}

static size_t fortran_real_token_length(const char* buffer) {
    size_t len = 0;
    while (buffer[len] != '\0' &&
           !isspace((unsigned char)buffer[len]) &&
           buffer[len] != ',' &&
           buffer[len] != '/') {
        len++;
    }
    return len;
}

// Returns true if `s` starts with a C99 hexadecimal floating-point prefix
// (optional whitespace, optional sign, then "0x" or "0X"). Fortran real
// input does not accept hexadecimal floating-point literals.
static bool starts_with_hex_prefix(const char *s) {
    while (isspace((unsigned char)*s)) s++;
    if (*s == '+' || *s == '-') s++;
    return s[0] == '0' && (s[1] == 'x' || s[1] == 'X');
}

static int parse_fortran_float_token(const char* buffer, float* result, int* consumed_chars) {
    if (consumed_chars) {
        *consumed_chars = 0;
    }
    size_t token_len = fortran_real_token_length(buffer);
    if (token_len == 0) {
        return 0;
    }
    char *temp = (char*)internal_malloc(token_len + 2);
    if (!temp) {
        return 0;
    }
    memcpy(temp, buffer, token_len);
    temp[token_len] = '\0';

    if (starts_with_hex_prefix(temp)) {
        internal_free(temp);
        return 0;
    }

    int inserted_exponent = normalize_fortran_real_token(temp, token_len + 2);
    char* endptr;
    float val = lf_c_strtof(temp, &endptr);
    int ok = (endptr != temp && (*endptr == '\0' || isspace((unsigned char)*endptr)));
    if (ok) {
        *result = val;
        if (consumed_chars) {
            int consumed = (int)(endptr - temp);
            if (inserted_exponent && consumed > 0) {
                consumed -= 1;
            }
            *consumed_chars = consumed;
        }
    }
    internal_free(temp);
    return ok;
}

static int parse_fortran_double_token(const char* buffer, double* result, int* consumed_chars) {
    if (consumed_chars) {
        *consumed_chars = 0;
    }
    size_t token_len = fortran_real_token_length(buffer);
    if (token_len == 0) {
        return 0;
    }
    char *temp = (char*)internal_malloc(token_len + 2);
    if (!temp) {
        return 0;
    }
    memcpy(temp, buffer, token_len);
    temp[token_len] = '\0';

    if (starts_with_hex_prefix(temp)) {
        internal_free(temp);
        return 0;
    }

    int inserted_exponent = normalize_fortran_real_token(temp, token_len + 2);
    char* endptr;
    double val = lf_c_strtod(temp, &endptr);
    int ok = (endptr != temp && (*endptr == '\0' || isspace((unsigned char)*endptr)));
    if (ok) {
        *result = val;
        if (consumed_chars) {
            int consumed = (int)(endptr - temp);
            if (inserted_exponent && consumed > 0) {
                consumed -= 1;
            }
            *consumed_chars = consumed;
        }
    }
    internal_free(temp);
    return ok;
}

// Helper to parse float with D exponent support and error checking
// Returns 1 on success, 0 on failure
static int parse_fortran_float(const char* buffer, float* result) {
    return parse_fortran_float_token(buffer, result, NULL);
}

// Helper to parse double with D exponent support and error checking
// Returns 1 on success, 0 on failure
static int parse_fortran_double(const char* buffer, double* result) {
    return parse_fortran_double_token(buffer, result, NULL);
}

// Extract the trimmed real and imaginary substrings from a parenthesized
// complex constant " (re, im)" at the start of `s`. Returns the number of
// characters consumed (past the closing ')'), or 0 if malformed.
static int split_fortran_complex_token(const char *s,
        const char **re_start, size_t *re_len,
        const char **im_start, size_t *im_len) {
    const char *p = s;
    while (isspace((unsigned char)*p)) p++;
    if (*p != '(') return 0;
    p++;
    while (isspace((unsigned char)*p)) p++;
    const char *r0 = p;
    int paren_depth = 0;
    while (*p != '\0' && (*p != ',' || paren_depth > 0)) {
        if (*p == '(') paren_depth++;
        else if (*p == ')' && paren_depth > 0) paren_depth--;
        else if (*p == ')') return 0;
        p++;
    }
    if (*p != ',') return 0;
    const char *r1 = p;
    while (r1 > r0 && isspace((unsigned char)r1[-1])) r1--;
    if (r1 == r0) return 0;
    p++;
    while (isspace((unsigned char)*p)) p++;
    const char *i0 = p;
    paren_depth = 0;
    while (*p != '\0' && (*p != ')' || paren_depth > 0)) {
        if (*p == '(') paren_depth++;
        else if (*p == ')') paren_depth--;
        p++;
    }
    if (*p != ')') return 0;
    const char *i1 = p;
    while (i1 > i0 && isspace((unsigned char)i1[-1])) i1--;
    if (i1 == i0) return 0;
    *re_start = r0;
    *re_len = (size_t)(r1 - r0);
    *im_start = i0;
    *im_len = (size_t)(i1 - i0);
    return (int)((p + 1) - s);
}

static int parse_fortran_float_exact(const char *s, size_t len, float *result) {
    char *temp = (char*)internal_malloc(len + 1);
    if (!temp) return 0;
    memcpy(temp, s, len);
    temp[len] = '\0';
    int consumed = 0;
    float val = 0.0f;
    int ok = parse_fortran_float_token(temp, &val, &consumed) && consumed == (int)len;
    internal_free(temp);
    if (ok) *result = val;
    return ok;
}

static int parse_fortran_double_exact(const char *s, size_t len, double *result) {
    char *temp = (char*)internal_malloc(len + 1);
    if (!temp) return 0;
    memcpy(temp, s, len);
    temp[len] = '\0';
    int consumed = 0;
    double val = 0.0;
    int ok = parse_fortran_double_token(temp, &val, &consumed) && consumed == (int)len;
    internal_free(temp);
    if (ok) *result = val;
    return ok;
}

static int parse_fortran_complex_float_token(const char *s,
        struct _lfortran_complex_32 *result) {
    const char *re_start = NULL;
    const char *im_start = NULL;
    size_t re_len = 0;
    size_t im_len = 0;
    int consumed = split_fortran_complex_token(s, &re_start, &re_len, &im_start, &im_len);
    if (consumed == 0) return 0;
    float re = 0.0f;
    float im = 0.0f;
    if (!parse_fortran_float_exact(re_start, re_len, &re) ||
            !parse_fortran_float_exact(im_start, im_len, &im)) {
        return 0;
    }
    result->re = re;
    result->im = im;
    return consumed;
}

static int parse_fortran_complex_double_token(const char *s,
        struct _lfortran_complex_64 *result) {
    const char *re_start = NULL;
    const char *im_start = NULL;
    size_t re_len = 0;
    size_t im_len = 0;
    int consumed = split_fortran_complex_token(s, &re_start, &re_len, &im_start, &im_len);
    if (consumed == 0) return 0;
    double re = 0.0;
    double im = 0.0;
    if (!parse_fortran_double_exact(re_start, re_len, &re) ||
            !parse_fortran_double_exact(im_start, im_len, &im)) {
        return 0;
    }
    result->re = re;
    result->im = im;
    return consumed;
}

// Whether `ch` can follow in a parenthesized complex constant, of which `*last`
// is the last character that is not a blank. The record can end only next to
// the separator (or the parentheses); after any other end of record,
// `*record_ended`, the next value is not a part of the constant.
static bool complex_constant_continues(int ch, int *last, bool *record_ended) {
    if (ch == '\n') {
        *record_ended = true;
    } else if (!isspace(ch)) {
        if (*record_ended && !strchr("(,;", *last) && !strchr(",;)", ch)) {
            return false;
        }
        *record_ended = false;
        *last = ch;
    }
    return true;
}

// Read a complete complex number expression from file, handling whitespace
// within parentheses. Fortran list-directed format allows arbitrary whitespace
// inside (real, imag) format, e.g., "( 0.1000E+01, 0.2000E+01)".
// Returns: 1 = success, 0 = EOF/error, -1 = null value. For a value without
// parentheses, `*end` is the character that ended it (EOF, a blank, ',' or
// '/'); only a comma is consumed.
static int read_complex_expr(FILE *filep, char *buffer, size_t bufsize,
        int *end) {
    int ch;
    size_t i = 0;
    int last = '(';
    bool record_ended = false;
    *end = EOF;
    while ((ch = input_getc(filep)) != EOF && isspace(ch));
    if (ch == EOF) return 0;
    // Leading comma = null value
    if (ch == ',') {
        return -1;
    }
    // Slash terminates list-directed input for the current READ statement.
    // Keep it in the stream so subsequent items in the same statement also
    // remain unchanged.
    if (ch == '/') {
        input_ungetc(ch, filep);
        return -1;
    }
    if (ch == '(') {
        buffer[i++] = (char)ch;
        while (i < bufsize - 1 && (ch = input_getc(filep)) != EOF) {
            if (!complex_constant_continues(ch, &last, &record_ended)) {
                input_ungetc(ch, filep);
                return 0;
            }
            buffer[i++] = (char)ch;
            if (ch == ')') break;
        }
        buffer[i] = '\0';
        return (ch == ')') ? 1 : 0;
    } else {
        int paren_depth = (ch == '(') ? 1 : 0;
        buffer[i++] = (char)ch;
        while (i < bufsize - 1 && (ch = input_getc(filep)) != EOF) {
            if (paren_depth == 0 && (isspace(ch) || ch == ',' || ch == '/')) {
                break;
            }
            if (paren_depth > 0 && !complex_constant_continues(ch, &last,
                    &record_ended)) {
                input_ungetc(ch, filep);
                return 0;
            }
            buffer[i++] = (char)ch;
            if (ch == '(') {
                paren_depth++;
            } else if (ch == ')' && paren_depth > 0) {
                paren_depth--;
            }
        }
        buffer[i] = '\0';
        *end = ch;
        // Don't ungetc the comma - it's consumed as trailing separator
        if (ch != EOF && ch != ',') {
            input_ungetc(ch, filep);
        }
        return 1;
    }
}

// Whether the record goes on after the real part of a complex value without
// parentheses, so that its imaginary part is not taken from the next record.
static bool complex_imaginary_follows(FILE *filep) {
    int ch;
    while ((ch = input_getc(filep)) == ' ' || ch == '\t') {}
    if (ch != EOF) input_ungetc(ch, filep);
    return ch != '\n' && ch != '\r';
}

// Reads the next list-directed complex value of the unit into `buffer`: the
// next value of a pending repeat, or a value from the file, which can be an
// r*c or r*. Returns 1 for a value, -1 for a null value, and 0 at end of
// file or for invalid input. Sets `*repeated` when the value belongs to a
// repeat read before, so that the reader consumes nothing after it.
static int read_list_directed_complex_token(const list_directed_input *in,
        char *buffer, size_t bufsize, bool *repeated) {
    const char *text = NULL;
    int64_t text_len = 0;
    *repeated = false;
    switch (list_directed_repeat_next(in->state, &text, &text_len)) {
        case LD_REPEAT_NULL:
            return -1;
        case LD_REPEAT_VALUE:
            *repeated = true;
            break;
        default: {
            int end = EOF;
            int rc = read_complex_expr(in->filep, buffer, bufsize, &end);
            if (rc != 1) {
                return rc;
            }
            int64_t len = (int64_t)strlen(buffer);
            int64_t value_offset = 0;
            switch (list_directed_repeat_start(in->state, buffer, len,
                    &value_offset)) {
                case LD_REPEAT_NONE:
                    return 1;
                case LD_REPEAT_NULL:
                    // The item keeps its value; consume the separator
                    // after r*.
                    if (end != ',') {
                        skip_trailing_comma(in->filep, in->lsep);
                    }
                    return -1;
                default:
                    break;
            }
            text = buffer + value_offset;
            text_len = len - value_offset;
        }
    }
    // The constant c of a repeat is a parenthesized complex constant.
    if (text[0] != '(' || (size_t)text_len >= bufsize) {
        return 0;
    }
    memmove(buffer, text, (size_t)text_len);
    buffer[text_len] = '\0';
    return 1;
}

// The list-directed input of one real(4) item.
static void read_list_directed_float(float *p, const list_directed_input *in,
        int32_t *iostat)
{
    int dmode = in->decimal_mode;
    char lsep = in->lsep;
    if (in->unit_num == -1) {
        char buffer[100];
        list_directed_token_status token_status = read_stdin_list_directed_token(
            in, buffer, sizeof(buffer), iostat);
        if (token_status == LD_TOKEN_NULL) return;
        if (token_status != LD_TOKEN_OK) {
            if (!iostat) {
                fprintf(stderr, "Error: Failed to read input.\n");
                error_exit();
            }
            return;
        }

        normalize_numeric_input(buffer, dmode);
        if (!parse_fortran_float(buffer, p)) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input for float.\n");
            error_exit();
        }
        return;
    }

    FILE *filep = in->filep;
    char buffer[100];
    int c = 0;
    if (read_list_directed_token(in, iostat, buffer,
            sizeof(buffer), "Error: Invalid float input from file (EOF).",
            NULL, &c) != LD_TOKEN_OK) {
        return;
    }
    normalize_numeric_input(buffer, dmode);
    if (!parse_fortran_float(buffer, p)) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid input from file.\n");
        error_exit();
    }
    if (c != lsep) {
        skip_trailing_comma(filep, lsep);
    }
}

// Improved input validation for float reading
LFORTRAN_API void _lfortran_read_float(float *p, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    list_directed_input in;
    if (unit_num == -1) {
        list_directed_input_init(&in, stdin, -1);
        read_list_directed_float(p, &in, iostat);
        list_directed_item_end(&in, iostat);
        return;
    }

    bool unit_file_bin;
    int access_mode;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_mode, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_mode == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for float.\n");
                error_exit();
            }
            if (find_unit(unit_num)->seq_unf_pending < (int32_t)sizeof(float)) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Error: Record too short for float.\n");
                error_exit();
            }
            if (unf_fread(p, sizeof(float), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read float from sequential binary file.\n");
                error_exit();
            }
            find_unit(unit_num)->seq_unf_pending -= (int32_t)sizeof(float);
        } else {
            if (unf_fread(p, sizeof(*p), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read float from binary file.\n");
                error_exit();
            }
        }
    } else {
        list_directed_input_init(&in, filep, unit_num);
        read_list_directed_float(p, &in, iostat);
        list_directed_item_end(&in, iostat);
    }
}

// Read the imaginary-part token for an unparenthesized list-directed complex
// value. Returns true on success with `buffer` populated and `*delim_consumed`
// indicating whether a trailing list separator was already consumed.
static bool read_list_directed_imag_token(const list_directed_input *in,
        char *buffer, size_t bufsize, bool *delim_consumed,
        const char *err_msg, int32_t *iostat)
{
    *delim_consumed = false;
    if (!complex_imaginary_follows(in->filep)) {
        if (iostat) { *iostat = 1; return false; }
        fprintf(stderr, "%s\n", err_msg);
        error_exit();
    }
    if (in->unit_num == -1) {
        list_directed_token_status status = read_stdin_list_directed_token(
            in, buffer, bufsize, iostat);
        if (status == LD_TOKEN_OK) {
            *delim_consumed = true;
            return true;
        }
        if (iostat) {
            if (*iostat == 0) *iostat = 1;
            return false;
        }
        fprintf(stderr, "%s\n", err_msg);
        error_exit();
    }

    int delim = 0;
    list_directed_token_status status = read_list_directed_token(
        in, iostat, buffer, bufsize, err_msg, NULL, &delim);
    if (status == LD_TOKEN_OK) {
        *delim_consumed = (delim == in->lsep);
        return true;
    }
    if (iostat) {
        if (*iostat == 0) *iostat = 1;
        return false;
    }
    fprintf(stderr, "%s\n", err_msg);
    error_exit();
}

// The list-directed input of one complex(4) item.
static void read_list_directed_complex_float(struct _lfortran_complex_32 *p,
        const list_directed_input *in, int32_t *iostat)
{
    int dmode = in->decimal_mode;
    char lsep = in->lsep;
    FILE *filep = in->filep;
    char buffer[200];
    bool repeated = false;
    bool delim_consumed = false;
    int rc = read_list_directed_complex_token(in, buffer, sizeof(buffer),
        &repeated);
    if (rc == -1) {
        return; // null value
    }
    if (rc == 0) {
        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
        fprintf(stderr, "Error: Invalid input for complex float from file.\n");
        error_exit();
    }
    normalize_numeric_input(buffer, dmode);
    if (strchr(buffer, '(') != NULL) {
        struct _lfortran_complex_32 tmp;
        int consumed = parse_fortran_complex_float_token(buffer, &tmp);
        const char *tail = buffer + consumed;
        while (isspace((unsigned char)*tail)) tail++;
        if (consumed == 0 || *tail != '\0') {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid complex float format '%s'.\n", buffer);
            error_exit();
        }
        *p = tmp;
    } else {
        float re_val = 0.0f;
        if (!parse_fortran_float(buffer, &re_val)) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid complex float format '%s'.\n", buffer);
            error_exit();
        }
        char im_buf[200];
        if (!read_list_directed_imag_token(in, im_buf, sizeof(im_buf),
                &delim_consumed,
                "Error: Failed to read imaginary part of complex float.",
                iostat)) {
            return;
        }
        normalize_numeric_input(im_buf, dmode);
        float im_val = 0.0f;
        if (!parse_fortran_float(im_buf, &im_val)) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid complex float format '%s'.\n", im_buf);
            error_exit();
        }
        p->re = re_val;
        p->im = im_val;
    }
    // Consume trailing comma
    if (!repeated && !delim_consumed) {
        skip_trailing_comma(filep, lsep);
    }
}

LFORTRAN_API void _lfortran_read_complex_float(struct _lfortran_complex_32 *p, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;

    bool unit_file_bin = false;
    int access_mode = 0;
    FILE *filep = stdin;
    if (unit_num == -1) {
        use_stdin_char_mode();
    } else {
        bool read_access_flag = true;
        filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_mode, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
        if (filep && !read_access_flag) {
            if (iostat) { *iostat = 5007; return; }
            fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
            error_exit();
        }
        if (!filep) {
            if (iostat) { *iostat = 1; return; }
            printf("No file found with given unit\n");
            error_exit();
        }
    }

    if (unit_file_bin) {
        if (access_mode == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for complex float.\n");
                error_exit();
            }
            if (find_unit(unit_num)->seq_unf_pending < (int32_t)sizeof(struct _lfortran_complex_32)) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Error: Record too short for complex float.\n");
                error_exit();
            }
            if (unf_fread(p, sizeof(float), 2, filep, unit_num) != 2) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read complex float from sequential binary file.\n");
                error_exit();
            }
            find_unit(unit_num)->seq_unf_pending -= (int32_t)sizeof(struct _lfortran_complex_32);
        } else {
            if (unf_fread(p, sizeof(float), 2, filep, unit_num) != 2) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read complex float from binary file.\n");
                error_exit();
            }
        }
    } else {
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        read_list_directed_complex_float(p, &in, iostat);
        list_directed_item_end(&in, iostat);
    }
}

// The list-directed input of one complex(8) item.
static void read_list_directed_complex_double(struct _lfortran_complex_64 *p,
        const list_directed_input *in, int32_t *iostat)
{
    int dmode = in->decimal_mode;
    char lsep = in->lsep;
    FILE *filep = in->filep;
    char buffer[200];
    bool repeated = false;
    bool delim_consumed = false;
    int rc = read_list_directed_complex_token(in, buffer, sizeof(buffer),
        &repeated);
    if (rc == -1) {
        return;
    }
    if (rc == 0) {
        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
        fprintf(stderr, "Error: Invalid input for complex double from file.\n");
        error_exit();
    }
    normalize_numeric_input(buffer, dmode);
    if (strchr(buffer, '(') != NULL) {
        struct _lfortran_complex_64 tmp;
        int consumed = parse_fortran_complex_double_token(buffer, &tmp);
        const char *tail = buffer + consumed;
        while (isspace((unsigned char)*tail)) tail++;
        if (consumed == 0 || *tail != '\0') {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid complex double format '%s'.\n", buffer);
            error_exit();
        }
        *p = tmp;
    } else {
        double re_val = 0.0;
        if (!parse_fortran_double(buffer, &re_val)) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid complex double format '%s'.\n", buffer);
            error_exit();
        }
        char im_buf[200];
        if (!read_list_directed_imag_token(in, im_buf, sizeof(im_buf),
                &delim_consumed,
                "Error: Failed to read imaginary part of complex double.",
                iostat)) {
            return;
        }
        normalize_numeric_input(im_buf, dmode);
        double im_val = 0.0;
        if (!parse_fortran_double(im_buf, &im_val)) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid complex double format '%s'.\n", im_buf);
            error_exit();
        }
        p->re = re_val;
        p->im = im_val;
    }
    if (!repeated && !delim_consumed) {
        skip_trailing_comma(filep, lsep);
    }
}

LFORTRAN_API void _lfortran_read_complex_double(struct _lfortran_complex_64 *p, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;

    bool unit_file_bin = false;
    int access_mode = 0;
    FILE *filep = stdin;
    if (unit_num == -1) {
        use_stdin_char_mode();
    } else {
        bool read_access_flag = true;
        filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_mode, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
        if (filep && !read_access_flag) {
            if (iostat) { *iostat = 5007; return; }
            fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
            error_exit();
        }
        if (!filep) {
            if (iostat) { *iostat = 1; return; }
            printf("No file found with given unit\n");
            error_exit();
        }
    }

    if (unit_file_bin) {
        if (access_mode == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for complex double.\n");
                error_exit();
            }
            if (find_unit(unit_num)->seq_unf_pending < (int32_t)sizeof(struct _lfortran_complex_64)) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Error: Record too short for complex double.\n");
                error_exit();
            }
            if (unf_fread(p, sizeof(double), 2, filep, unit_num) != 2) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read complex double from sequential binary file.\n");
                error_exit();
            }
            find_unit(unit_num)->seq_unf_pending -= (int32_t)sizeof(struct _lfortran_complex_64);
        } else {
            if (unf_fread(p, sizeof(double), 2, filep, unit_num) != 2) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read complex double from binary file.\n");
                error_exit();
            }
        }
    } else {
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        read_list_directed_complex_double(p, &in, iostat);
        list_directed_item_end(&in, iostat);
    }
}

LFORTRAN_API void _lfortran_read_array_complex_float(struct _lfortran_complex_32 *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (stride == 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid zero stride in complex(float) array read.\n");
        error_exit();
    }

    if (unit_num == -1) {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, stdin, -1);
        use_stdin_char_mode();
        for (int i = 0; i < array_size; i++) {
            read_list_directed_complex_float(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for complex float array.\n");
                error_exit();
            }
            int32_t bytes_needed = (int32_t)(array_size * sizeof(struct _lfortran_complex_32));
            if (find_unit(unit_num)->seq_unf_pending < bytes_needed) {
                if (iostat) {
                    // The elements in the record are defined
                    _lfortran_read_array_complex_float(p,
                        (int)(find_unit(unit_num)->seq_unf_pending / (int32_t)sizeof(struct _lfortran_complex_32)),
                        stride, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for complex float array.\n");
                error_exit();
            }
            if (stride == 1) {
                if (unf_fread(p, sizeof(float), 2 * (size_t)array_size, filep, unit_num) != 2 * (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read complex float array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    struct _lfortran_complex_32 val;
                    if (unf_fread(&val, sizeof(float), 2, filep, unit_num) != 2) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read complex float from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
            find_unit(unit_num)->seq_unf_pending -= bytes_needed;
        } else {
            if (stride == 1) {
                if (unf_fread(p, sizeof(float), 2 * (size_t)array_size, filep, unit_num) != 2 * (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read complex float array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    struct _lfortran_complex_32 val;
                    if (unf_fread(&val, sizeof(float), 2, filep, unit_num) != 2) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read complex float from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
        }
    } else {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_complex_float(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
    }
}

LFORTRAN_API void _lfortran_read_array_complex_double(struct _lfortran_complex_64 *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (stride == 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid zero stride in complex(double) array read.\n");
        error_exit();
    }

    if (unit_num == -1) {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, stdin, -1);
        use_stdin_char_mode();
        for (int i = 0; i < array_size; i++) {
            read_list_directed_complex_double(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for complex double array.\n");
                error_exit();
            }
            int32_t bytes_needed = (int32_t)(array_size * sizeof(struct _lfortran_complex_64));
            if (find_unit(unit_num)->seq_unf_pending < bytes_needed) {
                if (iostat) {
                    // The elements in the record are defined
                    _lfortran_read_array_complex_double(p,
                        (int)(find_unit(unit_num)->seq_unf_pending / (int32_t)sizeof(struct _lfortran_complex_64)),
                        stride, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for complex double array.\n");
                error_exit();
            }
            if (stride == 1) {
                if (unf_fread(p, sizeof(double), 2 * (size_t)array_size, filep, unit_num) != 2 * (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read complex double array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    struct _lfortran_complex_64 val;
                    if (unf_fread(&val, sizeof(double), 2, filep, unit_num) != 2) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read complex double from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
            find_unit(unit_num)->seq_unf_pending -= bytes_needed;
        } else {
            if (stride == 1) {
                if (unf_fread(p, sizeof(double), 2 * (size_t)array_size, filep, unit_num) != 2 * (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read complex double array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    struct _lfortran_complex_64 val;
                    if (unf_fread(&val, sizeof(double), 2, filep, unit_num) != 2) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read complex double from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
        }
    } else {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_complex_double(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
    }
}


static int lf_ci_prefix(const char *s, const char *word)
{
    while (*word) {
        unsigned char c = (unsigned char)*s;
        if (c >= 'A' && c <= 'Z') c = (unsigned char)(c - 'A' + 'a');
        if (c != (unsigned char)*word) return 0;
        s++;
        word++;
    }
    return 1;
}

/* List-directed real input accepts nan, inf, and infinity (any case). */
static const char *lf_scan_f128_special(const char *q)
{
    if (lf_ci_prefix(q, "infinity")) return q + 8;
    if (lf_ci_prefix(q, "inf")) return q + 3;
    if (lf_ci_prefix(q, "nan")) {
        q += 3;
        /* NaN may be followed by a parenthesized payload, as in NaN(1).
           The payload is not interpreted. A separator before ')' leaves
           the '(' unconsumed so the field is rejected. */
        if (*q == '(') {
            const char *p = q + 1;
            while (*p != '\0' && *p != ')' && *p != ',' && *p != '/'
                    && !isspace((unsigned char)*p)) {
                p++;
            }
            if (*p == ')') q = p + 1;
        }
        return q;
    }
    return NULL;
}

// Reading binary128 values: the token is parsed with _lfortran_float128_from_str.
// A numeric token has at most LF_F128_TOKEN_MAX characters (binary128 has 36
// significant digits, so this leaves room for leading zeros and an exponent).
// Longer tokens are rejected instead of being truncated. The buffers that
// collect a token hold one more character, so that a longer token is seen.
enum { LF_F128_TOKEN_MAX = 99, LF_F128_TOKEN_BUF = LF_F128_TOKEN_MAX + 2 };

// Parse the number at the start of s into *val and set *endptr past it.
// Returns false (with *endptr == s) if there is no number or it is too long.
static bool lf_strtof128(const char *s, lf_float128 *val, char **endptr)
{
    const char *q = s;
    while (isspace((unsigned char)*q)) q++;
    const char *start = q;
    if (*q == '+' || *q == '-') q++;
    const char *special = lf_scan_f128_special(q);
    if (special) {
        q = special;
    } else {
        while (isdigit((unsigned char)*q) || *q == '.') q++;
        if (q > start && (*q == 'e' || *q == 'E' || *q == 'd' || *q == 'D' ||
                *q == 'q' || *q == 'Q')) {
            const char *e = q + 1;
            if (*e == '+' || *e == '-') e++;
            if (isdigit((unsigned char)*e)) {
                while (isdigit((unsigned char)*e)) e++;
                q = e;
            }
        }
    }
    if (q == start) {
        if (endptr) *endptr = (char*)s;
        return false;
    }
    size_t n = (size_t)(q - start);
    if (n > LF_F128_TOKEN_MAX) {
        if (endptr) *endptr = (char*)s;
        return false;
    }
    char token[LF_F128_TOKEN_BUF];
    memcpy(token, start, n);
    token[n] = '\0';
    if (endptr) *endptr = (char*)q;
    *val = _lfortran_float128_from_str(token);
    return true;
}

static bool parse_fortran_f128(const char *buffer, lf_float128 *val)
{
    char *end;
    lf_float128 v;
    if (!lf_strtof128(buffer, &v, &end)) return false;
    while (isspace((unsigned char)*end)) end++;
    if (*end != '\0') return false;
    *val = v;
    return true;
}

// The list-directed input of one real(16) item.
static void read_list_directed_float128(lf_float128 *p, const list_directed_input *in,
        int32_t *iostat)
{
    int dmode = in->decimal_mode;
    char lsep = in->lsep;
    if (in->unit_num == -1) {
        // Read as string to handle Fortran D exponent notation
        char buffer[LF_F128_TOKEN_BUF];
        list_directed_token_status token_status = read_stdin_list_directed_token(
            in, buffer, sizeof(buffer), iostat);
        if (token_status == LD_TOKEN_NULL) return;
        if (token_status != LD_TOKEN_OK) {
            if (iostat) return;
            fprintf(stderr, "Error: Failed to read double from stdin.\n");
            error_exit();
        }
        normalize_numeric_input(buffer, dmode);
        if (!parse_fortran_f128(buffer, p)) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input from stdin.\n");
            error_exit();
        }
        return;
    }

    FILE *filep = in->filep;
    char buffer[LF_F128_TOKEN_BUF];
    int c = 0;
    if (read_list_directed_token(in, iostat, buffer,
            sizeof(buffer), "Error: Failed to read double from file.",
            NULL, &c) != LD_TOKEN_OK) {
        return;
    }
    normalize_numeric_input(buffer, dmode);
    if (!parse_fortran_f128(buffer, p)) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid input from file.\n");
        error_exit();
    }
    // If we didn't consume a trailing comma in the loop, try now
    if (c != lsep) {
        skip_trailing_comma(filep, lsep);
    }
}

LFORTRAN_API void _lfortran_read_float128(lf_float128 *p, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    list_directed_input in;
    if (unit_num == -1) {
        list_directed_input_init(&in, stdin, -1);
        read_list_directed_float128(p, &in, iostat);
        list_directed_item_end(&in, iostat);
        return;
    }

    bool unit_file_bin;
    int access_mode;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_mode, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_mode == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for double.\n");
                error_exit();
            }
            if (find_unit(unit_num)->seq_unf_pending < (int32_t)sizeof(lf_float128)) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Error: Record too short for double.\n");
                error_exit();
            }
            if (unf_fread(p, sizeof(lf_float128), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read double from sequential binary file.\n");
                error_exit();
            }
            find_unit(unit_num)->seq_unf_pending -= (int32_t)sizeof(lf_float128);
        } else {
            if (unf_fread(p, sizeof(*p), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read double from binary file.\n");
                error_exit();
            }
        }
    } else {
        list_directed_input_init(&in, filep, unit_num);
        read_list_directed_float128(p, &in, iostat);
        list_directed_item_end(&in, iostat);
    }
}

LFORTRAN_API void _lfortran_read_array_float128(lf_float128 *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (stride == 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid zero stride in double array read.\n");
        error_exit();
    }

    if (unit_num == -1) {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, stdin, -1);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_float128(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for double array.\n");
                error_exit();
            }
            int32_t bytes_needed = (int32_t)(array_size * sizeof(lf_float128));
            if (find_unit(unit_num)->seq_unf_pending < bytes_needed) {
                if (iostat) {
                    // The elements in the record are defined
                    _lfortran_read_array_float128(p,
                        (int)(find_unit(unit_num)->seq_unf_pending / (int32_t)sizeof(lf_float128)),
                        stride, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for double array.\n");
                error_exit();
            }
            if (stride == 1) {
                if (unf_fread(p, sizeof(lf_float128), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read double array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    lf_float128 val;
                    if (unf_fread(&val, sizeof(lf_float128), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read double from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
            find_unit(unit_num)->seq_unf_pending -= bytes_needed;
        } else {
            if (stride == 1) {
                if (unf_fread(p, sizeof(lf_float128), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read double array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    lf_float128 val;
                    if (unf_fread(&val, sizeof(lf_float128), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read double from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
        }
    } else {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_float128(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
    }
}

// The list-directed input of one complex(16) item.
static void read_list_directed_complex_float128(struct _lfortran_complex_128 *p,
        const list_directed_input *in, int32_t *iostat)
{
    int dmode = in->decimal_mode;
    char lsep = in->lsep;
    FILE *filep = in->filep;
    char buffer[256];
    bool repeated = false;
    bool delim_consumed = false;
    int rc = read_list_directed_complex_token(in, buffer, sizeof(buffer),
        &repeated);
    if (rc == -1) {
        return;
    }
    if (rc == 0) {
        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
        fprintf(stderr, "Error: Invalid input for complex double from file.\n");
        error_exit();
    }
    convert_fortran_d_exponent(buffer);
    normalize_numeric_input(buffer, dmode);
    char *start = strchr(buffer, '(');
    char *end = strchr(buffer, ')');
    if (start && end && end > start) {
        *end = '\0';
        start++;
        char *comma = strchr(start, ',');
        if (comma) {
            *comma = '\0';
            while (isspace((unsigned char)*start)) start++;
            char *im_start = comma + 1;
            while (isspace((unsigned char)*im_start)) im_start++;
            if (!lf_strtof128(start, &p->re, NULL) || !lf_strtof128(im_start, &p->im, NULL)) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Error: Invalid input from file.\n");
                error_exit();
            }
        } else {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid complex double format '%s'.\n", buffer);
            error_exit();
        }
    } else {
        if (!lf_strtof128(buffer, &p->re, NULL)) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input from file.\n");
            error_exit();
        }
        char im_buf[256];
        if (!read_list_directed_imag_token(in, im_buf, sizeof(im_buf),
                &delim_consumed,
                "Error: Failed to read imaginary part of complex double.",
                iostat)) {
            return;
        }
        convert_fortran_d_exponent(im_buf);
        normalize_numeric_input(im_buf, dmode);
        if (!parse_fortran_f128(im_buf, &p->im)) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input from file.\n");
            error_exit();
        }
    }
    if (!repeated && !delim_consumed) {
        skip_trailing_comma(filep, lsep);
    }
}

LFORTRAN_API void _lfortran_read_complex_float128(struct _lfortran_complex_128 *p, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;

    bool unit_file_bin = false;
    int access_mode = 0;
    FILE *filep = stdin;
    if (unit_num == -1) {
        use_stdin_char_mode();
    } else {
        bool read_access_flag = true;
        filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_mode, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
        if (filep && !read_access_flag) {
            if (iostat) { *iostat = 5007; return; }
            fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
            error_exit();
        }
        if (!filep) {
            if (iostat) { *iostat = 1; return; }
            printf("No file found with given unit\n");
            error_exit();
        }
    }

    if (unit_file_bin) {
        if (access_mode == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for complex double.\n");
                error_exit();
            }
            if (find_unit(unit_num)->seq_unf_pending < (int32_t)sizeof(struct _lfortran_complex_128)) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Error: Record too short for complex double.\n");
                error_exit();
            }
            if (unf_fread(p, sizeof(lf_float128), 2, filep, unit_num) != 2) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read complex double from sequential binary file.\n");
                error_exit();
            }
            find_unit(unit_num)->seq_unf_pending -= (int32_t)sizeof(struct _lfortran_complex_128);
        } else {
            if (unf_fread(p, sizeof(lf_float128), 2, filep, unit_num) != 2) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read complex double from binary file.\n");
                error_exit();
            }
        }
    } else {
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        read_list_directed_complex_float128(p, &in, iostat);
        list_directed_item_end(&in, iostat);
    }
}

LFORTRAN_API void _lfortran_read_array_complex_float128(struct _lfortran_complex_128 *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (stride == 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid zero stride in complex(double) array read.\n");
        error_exit();
    }

    if (unit_num == -1) {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, stdin, -1);
        use_stdin_char_mode();
        for (int i = 0; i < array_size; i++) {
            read_list_directed_complex_float128(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for complex double array.\n");
                error_exit();
            }
            int32_t bytes_needed = (int32_t)(array_size * sizeof(struct _lfortran_complex_128));
            if (find_unit(unit_num)->seq_unf_pending < bytes_needed) {
                if (iostat) {
                    // The elements in the record are defined
                    _lfortran_read_array_complex_float128(p,
                        (int)(find_unit(unit_num)->seq_unf_pending / (int32_t)sizeof(struct _lfortran_complex_128)),
                        stride, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for complex double array.\n");
                error_exit();
            }
            if (stride == 1) {
                if (unf_fread(p, sizeof(lf_float128), 2 * (size_t)array_size, filep, unit_num) != 2 * (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read complex double array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    struct _lfortran_complex_128 val;
                    if (unf_fread(&val, sizeof(lf_float128), 2, filep, unit_num) != 2) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read complex double from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
            find_unit(unit_num)->seq_unf_pending -= bytes_needed;
        } else {
            if (stride == 1) {
                if (unf_fread(p, sizeof(lf_float128), 2 * (size_t)array_size, filep, unit_num) != 2 * (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read complex double array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    struct _lfortran_complex_128 val;
                    if (unf_fread(&val, sizeof(lf_float128), 2, filep, unit_num) != 2) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read complex double from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
        }
    } else {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_complex_float128(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
    }
}

LFORTRAN_API void _lfortran_read_array_float(float *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (stride == 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid zero stride in float array read.\n");
        error_exit();
    }

    if (unit_num == -1) {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, stdin, -1);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_float(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for float array.\n");
                error_exit();
            }
            int32_t bytes_needed = (int32_t)(array_size * sizeof(float));
            if (find_unit(unit_num)->seq_unf_pending < bytes_needed) {
                if (iostat) {
                    // The elements in the record are defined
                    _lfortran_read_array_float(p,
                        (int)(find_unit(unit_num)->seq_unf_pending / (int32_t)sizeof(float)),
                        stride, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for float array.\n");
                error_exit();
            }
            if (stride == 1) {
                if (unf_fread(p, sizeof(float), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read float array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    float val;
                    if (unf_fread(&val, sizeof(float), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read float from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
            find_unit(unit_num)->seq_unf_pending -= bytes_needed;
        } else {
            if (stride == 1) {
                if (unf_fread(p, sizeof(float), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read float array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    float val;
                    if (unf_fread(&val, sizeof(float), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read float from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
        }
    } else {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_float(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
    }
}

static void read_list_directed_double(double *p, const list_directed_input *in,
        int32_t *iostat);

LFORTRAN_API void _lfortran_read_array_double(double *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (stride == 0) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid zero stride in double array read.\n");
        error_exit();
    }

    if (unit_num == -1) {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, stdin, -1);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_double(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for double array.\n");
                error_exit();
            }
            int32_t bytes_needed = (int32_t)(array_size * sizeof(double));
            if (find_unit(unit_num)->seq_unf_pending < bytes_needed) {
                if (iostat) {
                    // The elements in the record are defined
                    _lfortran_read_array_double(p,
                        (int)(find_unit(unit_num)->seq_unf_pending / (int32_t)sizeof(double)),
                        stride, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for double array.\n");
                error_exit();
            }
            if (stride == 1) {
                if (unf_fread(p, sizeof(double), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read double array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    double val;
                    if (unf_fread(&val, sizeof(double), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read double from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
            find_unit(unit_num)->seq_unf_pending -= bytes_needed;
        } else {
            if (stride == 1) {
                if (unf_fread(p, sizeof(double), array_size, filep, unit_num) != (size_t)array_size) {
                    if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                    fprintf(stderr, "Error: Failed to read double array from binary file.\n");
                    error_exit();
                }
            } else {
                for (int i = 0; i < array_size; i++) {
                    double val;
                    if (unf_fread(&val, sizeof(double), 1, filep, unit_num) != 1) {
                        if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                        fprintf(stderr, "Error: Failed to read double from binary file.\n");
                        error_exit();
                    }
                    p[(int64_t)i * (int64_t)stride] = val;
                }
            }
        }
    } else {
        // List-directed: a repeat r*c or r* can continue over the elements
        // and the other items of the statement.
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_double(&p[(int64_t)i * (int64_t)stride], &in, iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
    }
}

// The file ended, or could not be read, within a character array: the
// characters that are not in the file keep their values.
static void end_char_array_read(FILE *filep, int32_t *iostat)
{
    if (!iostat) {
        fprintf(stderr, "Error reading data from file.\n");
        error_exit();
    }
    *iostat = input_eof(filep) ? -1 : 1;
}

LFORTRAN_API void _lfortran_read_array_char(char *p, int64_t length, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;

    if (stride != 1) {
        for (int i = 0; i < array_size; i++) {
            _lfortran_read_array_char(p + (int64_t)i * stride * length, length, 1, 1,
                unit_num, iostat);
            if (iostat && *iostat != 0) return;
        }
        return;
    }

    if (p == NULL) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Runtime Error: Unallocated array memory\n");
        error_exit();
    }

    bool unit_file_bin;
    int access_id;
    bool read_access = true;
    FILE* filep;
    if (unit_num == -1) {
        filep = stdin;
        unit_file_bin = false;
        access_id = -1;
        use_stdin_char_mode();
    } else {
        filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
        if (!filep) {
            if (iostat) { *iostat = 1; return; }
            printf("No file found with given unit\n");
            error_exit();
        }
        if (!read_access) {
            if (iostat) { *iostat = 5007; return; }
            fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
            error_exit();
        }
    }

    if (unit_file_bin) {
        size_t want = (size_t)(length * array_size);
        if (access_id == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for char array.\n");
                error_exit();
            }
            if (find_unit(unit_num)->seq_unf_pending < (int32_t)want) {
                if (iostat) {
                    _lfortran_read_array_char(p, length,
                        (int)(find_unit(unit_num)->seq_unf_pending / length), 1, unit_num, iostat);
                    *iostat = 1;
                    return;
                }
                fprintf(stderr, "Error: Record too short for char array.\n");
                error_exit();
            }
            size_t got = input_read(p, sizeof(char), want, filep);
            if (got != want) end_char_array_read(filep, iostat);
            find_unit(unit_num)->seq_unf_pending -= (int32_t)want;
        } else {
            size_t got = input_read(p, sizeof(char), want, filep);
            if (got != want) end_char_array_read(filep, iostat);
        }
    } else {
        list_directed_input in;
        list_directed_input_init(&in, filep, unit_num);
        for (int i = 0; i < array_size; i++) {
            read_list_directed_char(p + ((int64_t)i * length), length, &in,
                iostat);
            if (!list_directed_item_end(&in, iostat)) return;
        }
    }
}

// The list-directed input of one real(8) item.
static void read_list_directed_double(double *p, const list_directed_input *in,
        int32_t *iostat)
{
    int dmode = in->decimal_mode;
    char lsep = in->lsep;
    if (in->unit_num == -1) {
        // Read as string to handle Fortran D exponent notation
        char buffer[100];
        list_directed_token_status token_status = read_stdin_list_directed_token(
            in, buffer, sizeof(buffer), iostat);
        if (token_status == LD_TOKEN_NULL) return;
        if (token_status != LD_TOKEN_OK) {
            if (iostat) return;
            fprintf(stderr, "Error: Failed to read double from stdin.\n");
            error_exit();
        }
        normalize_numeric_input(buffer, dmode);
        if (!parse_fortran_double(buffer, p)) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Invalid input from stdin.\n");
            error_exit();
        }
        return;
    }

    FILE *filep = in->filep;
    char buffer[100];
    int c = 0;
    if (read_list_directed_token(in, iostat, buffer,
            sizeof(buffer), "Error: Failed to read double from file.",
            NULL, &c) != LD_TOKEN_OK) {
        return;
    }
    normalize_numeric_input(buffer, dmode);
    if (!parse_fortran_double(buffer, p)) {
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error: Invalid input from file.\n");
        error_exit();
    }
    // If we didn't consume a trailing comma in the loop, try now
    if (c != lsep) {
        skip_trailing_comma(filep, lsep);
    }
}

LFORTRAN_API void _lfortran_read_double(double *p, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    list_directed_input in;
    if (unit_num == -1) {
        list_directed_input_init(&in, stdin, -1);
        read_list_directed_double(p, &in, iostat);
        list_directed_item_end(&in, iostat);
        return;
    }

    bool unit_file_bin;
    int access_mode;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_mode, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (filep && !read_access_flag) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }
    if (!filep) {
        if (iostat) { *iostat = 1; return; }
        printf("No file found with given unit\n");
        error_exit();
    }

    if (unit_file_bin) {
        if (access_mode == 0) {
            int rc = seq_unf_begin_record(unit_num, filep);
            if (rc != 0) {
                if (iostat) { *iostat = rc; return; }
                fprintf(stderr, "Error: Failed to read record marker for double.\n");
                error_exit();
            }
            if (find_unit(unit_num)->seq_unf_pending < (int32_t)sizeof(double)) {
                if (iostat) { *iostat = 1; return; }
                fprintf(stderr, "Error: Record too short for double.\n");
                error_exit();
            }
            if (unf_fread(p, sizeof(double), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read double from sequential binary file.\n");
                error_exit();
            }
            find_unit(unit_num)->seq_unf_pending -= (int32_t)sizeof(double);
        } else {
            if (unf_fread(p, sizeof(*p), 1, filep, unit_num) != 1) {
                if (iostat) { *iostat = input_eof(filep) ? -1 : 1; return; }
                fprintf(stderr, "Error: Failed to read double from binary file.\n");
                error_exit();
            }
        }
    } else {
        list_directed_input_init(&in, filep, unit_num);
        read_list_directed_double(p, &in, iostat);
        list_directed_item_end(&in, iostat);
    }
}

/*
    -- Check equality of strings --
- Not case sensitive.
- Not null dependent.
*/
LFORTRAN_API bool _lfortran_is_streql_NCS(char* s1, int64_t s1_len, char* s2, int64_t s2_len){
    if(s1_len != s2_len) return false;
    for(int64_t i = 0; i < s1_len; i++){
        if(tolower(s1[i]) != tolower((s2[i]))) return false;
    }
    return true;
}

typedef enum {
    INPUT_FILE,
    INPUT_STRING
} InputMethod;

typedef struct {
    InputMethod inputMethod;
    union {
        FILE *file;
        struct {
            const fchar *buf;
            int64_t len;
            size_t pos;
            size_t record_start;  // the current element of an internal file
        } str;
    };
    long record_start_pos;  // -1 when records cannot be read again
    long pos_in_record;     // 0-based column position within current record
    long columns_past_end;  // how far X or TR moved past the end of the record
    long record_length;     // length of current record in characters
    int access_id;          // 0=sequential, 1=stream, 2=direct
    int32_t record_len;     // record length for direct access
    int encoding_mode;      // 0=unknown, 1=UTF-8, 2=default
    bool rereadable;        // see file_is_rereadable
    bool single_record;     // a scalar internal file
    bool comma_ends_field;  // for the current data edit descriptor
    bool record_has_comma;  // true if the record cannot be scanned
    // The text of the current record that the statement has read, with the
    // newline that ends it. T and TL tab within it when the file cannot seek
    // back. record_text_pos is the next character to read again.
    bool keep_record_text;
    char *record_text;
    size_t record_text_len, record_text_cap, record_text_pos;
} InputSource;

// Record lengths are stored as long, which is 32-bit on Windows. They clamp
// T/TL and line positions; LONG_MAX is already the "unbounded record" sentinel
// of INPUT_FILE reads. The position of a T is an int, so saturating a longer
// string length cannot change any read result.
static inline long saturate_to_long(int64_t value) {
    if (value > LONG_MAX) return LONG_MAX;
    if (value < LONG_MIN) return LONG_MIN;
    return (long)value;
}

// Shared buffer parsing functions for formatted reads
// These functions parse already-read data from a buffer, allowing code reuse
// between file-based and string-based formatted reads.

// Integer and logical type codes of the formatted read protocol (see
// _lfortran_formatted_read). The code determines the storage size of the item.
static bool is_formatted_read_integer(int32_t type_code)
{
    return type_code == 2 || type_code == 3 || type_code == 9 || type_code == 10 || type_code == 18;
}

static bool is_formatted_read_logical(int32_t type_code)
{
    return type_code == 1 || type_code == 11 || type_code == 12 || type_code == 13;
}

// Items that an L edit reads: logical items, and integer items as an extension
// (T gives 1, F gives 0), as for scalars
static bool is_formatted_read_l_item(int32_t type_code)
{
    return is_formatted_read_logical(type_code) || is_formatted_read_integer(type_code);
}

// Type codes 14 (real(16)) and 15 (complex(16)) are binary128 items, and
// 16 (real(10)) and 17 (complex(10)) items of the storage of kind 10 (see
// load_real10).
static bool is_formatted_read_complex(int32_t type_code)
{
    return type_code == 6 || type_code == 7 || type_code == 15 || type_code == 17;
}

// Items that the numeric edits (F/E/D/G and B/O/Z) read one number per
// component into: integer and real items have one component, complex two
static bool is_formatted_read_numeric(int32_t type_code)
{
    return is_formatted_read_integer(type_code)
        || type_code == 4 || type_code == 5 || type_code == 14 || type_code == 16
        || is_formatted_read_complex(type_code);
}

// Storage size in bytes of one component of a numeric or logical item; 0 for
// a character item
static size_t formatted_read_component_size(int32_t type_code)
{
    switch (type_code) {
        case 9: case 11: return sizeof(int8_t);
        case 10: case 12: return sizeof(int16_t);
        case 1: case 2: return sizeof(int32_t);
        case 3: case 13: return sizeof(int64_t);
        case 4: case 6: return sizeof(float);
        case 5: case 7: return sizeof(double);
        case 14: case 15: return sizeof(lf_float128);
        case 16: case 17: return REAL10_SIZE;
        case 18: return sizeof(lf_int128);
        default: return 0;
    }
}

static bool int64_fits_size(int64_t value, size_t size)
{
    switch (size) {
        case sizeof(int8_t):  return value >= INT8_MIN && value <= INT8_MAX;
        case sizeof(int16_t): return value >= INT16_MIN && value <= INT16_MAX;
        case sizeof(int32_t): return value >= INT32_MIN && value <= INT32_MAX;
        case sizeof(int64_t): return true;
        default: return false;
    }
}

// Store `value` into the component `ptr` of type `type_code`. An integer or
// logical item gets the value, a real component (B/O/Z input) its bit pattern.
static void store_formatted_read_int(void* ptr, int32_t type_code, int64_t value)
{
    if (type_code == 18) {
        lf_int128 v = lf_i128_from_i64(value);
        memcpy(ptr, v.bytes, 16);
        return;
    }
    switch (formatted_read_component_size(type_code)) {
        case sizeof(int8_t): *((int8_t*)ptr) = (int8_t)value; break;
        case sizeof(int16_t): *((int16_t*)ptr) = (int16_t)value; break;
        case sizeof(int32_t): *((int32_t*)ptr) = (int32_t)value; break;
        case sizeof(int64_t): *((int64_t*)ptr) = value; break;
        default: break;
    }
}

// Copy the numeric input field `field` to `out` (which may be `field` itself)
// with its blanks processed, and return the new length. blank_mode: 0 = BN
// (blank null - ignore blanks), 1 = BZ (blank zero - ignore the leading
// blanks, treat the others as zeros, so "  -1 " reads as "-10"). As in
// GFortran, BZ also ignores the blanks between an exponent letter and its sign
// ("1.5E +3") and between a sign and an infinity or NaN
// ("+ inf").
static int process_numeric_field_blanks(const char* field, int field_len,
        char* out, int blank_mode)
{
    int j = 0;
    for (int i = 0; i < field_len; i++) {
        if (field[i] != ' ') {
            out[j++] = field[i];
        } else if (blank_mode == 1 && j > 0) {
            int next = i + 1;
            while (next < field_len && field[next] == ' ') next++;
            char c = (next < field_len) ? field[next] : ' ';
            bool before_exponent_sign = (c == '+' || c == '-')
                && strchr("EeDdQq", out[j - 1]) != NULL;
            bool after_sign = j == 1 && (out[0] == '+' || out[0] == '-')
                && strchr("IiNn", c) != NULL;
            if (!before_exponent_sign && !after_sign) out[j++] = '0';
        }
    }
    out[j] = '\0';
    return j;
}

// blank_mode: 0 = BN (blank null - ignore blanks), 1 = BZ (blank zero - treat blanks as zeros)
static void parse_integer_from_buffer(char* buffer, int field_len,
        void* int_ptr, int32_t type_code, int blank_mode, bool* error)
{
    // Process buffer according to blank mode
    char* processed = (char*)internal_malloc(field_len + 2);
    int j = process_numeric_field_blanks(buffer, field_len, processed,
        blank_mode);
    if (j == 0) {
        processed[0] = '0';
        processed[1] = '\0';
    }
    char *p = processed;
    if (*p == '+' || *p == '-') p++;
    char *digit_start = p;
    while (*p >= '0' && *p <= '9') p++;
    if (p == digit_start || *p != '\0') {
        internal_free(processed);
        *error = true;
        return;
    }
    
    if (type_code == 18) {
        lf_int128 v128;
        if (lf_i128_from_decimal(processed, strlen(processed), &v128) != 0) {
            internal_free(processed);
            *error = true;
            return;
        }
        memcpy(int_ptr, v128.bytes, 16);
        internal_free(processed);
        return;
    }

    errno = 0;
    char *endptr = NULL;
    long long val = strtoll(processed, &endptr, 10);
    if (errno == ERANGE || endptr == processed || *endptr != '\0' ||
            !int64_fits_size((int64_t)val, formatted_read_component_size(type_code))) {
        internal_free(processed);
        *error = true;
        return;
    }
    store_formatted_read_int(int_ptr, type_code, (int64_t)val);

    internal_free(processed);
}

// Parse buffer as a base-`base` non-negative integer (for B/O/Z formatted read).
// base must be 2, 8, or 16. Treats blanks per blank_mode (BN: ignore, BZ: zero).
static void parse_boz_from_buffer(char* buffer, int field_len,
        void* int_ptr, int32_t type_code, int base, int blank_mode, bool* error)
{
    char* processed = (char*)internal_malloc(field_len + 1);
    int j = 0;
    for (int i = 0; i < field_len; i++) {
        if (buffer[i] == ' ') {
            if (blank_mode == 1) processed[j++] = '0';
        } else {
            processed[j++] = buffer[i];
        }
    }
    processed[j] = '\0';
    if (j == 0) {
        // All-blank field reads as zero per Fortran standard.
        store_formatted_read_int(int_ptr, type_code, 0);
        internal_free(processed);
        return;
    }
    // Validate digits for the given base.
    for (int i = 0; processed[i] != '\0'; i++) {
        unsigned char c = (unsigned char)processed[i];
        int digit;
        if (c >= '0' && c <= '9') digit = c - '0';
        else if (c >= 'a' && c <= 'f') digit = 10 + (c - 'a');
        else if (c >= 'A' && c <= 'F') digit = 10 + (c - 'A');
        else { internal_free(processed); *error = true; return; }
        if (digit >= base) { internal_free(processed); *error = true; return; }
    }
    if (type_code == 18) {
        lf_int128 v128;
        if (lf_i128_from_base(processed, (size_t)j, base, &v128) != 0) {
            internal_free(processed);
            *error = true;
            return;
        }
        memcpy(int_ptr, v128.bytes, 16);
        internal_free(processed);
        return;
    }
    uint64_t uval = (uint64_t)strtoull(processed, NULL, base);
    store_formatted_read_int(int_ptr, type_code, (int64_t)uval);
    internal_free(processed);
}

// Whether `field`, a formatted input field after blank processing, has the form
// of a real number (F2023 13.7.2.3.2): a significand with an optional exponent,
// whose letter can be missing before a sign, or an IEEE infinity or NaN. As in
// GFortran, a significand without digits is zero, and an exponent above 9999 is
// an error. A comma ends the field.
static bool is_formatted_real_field(const char *field)
{
    const char *p = field + strspn(field, " \t");
    if (*p == '+' || *p == '-') p++;
    const char *special = lf_scan_f128_special(p);
    if (special) {
        p = special + strspn(special, "0"); // Blanks that BZ made zeros
    } else {
        p += strspn(p, "0123456789");
        if (*p == '.') p++;
        p += strspn(p, "0123456789");
        bool has_letter = *p != '\0' && strchr("EeDdQq", *p) != NULL;
        if (has_letter) p++;
        if (has_letter || *p == '+' || *p == '-') {
            if (*p == '+' || *p == '-') p++;
            size_t n = strspn(p, "0123456789");
            if (n == 0 || n > strspn(p, "0") + 4) return false;
            p += n;
        }
    }
    p += strspn(p, " \t\r\n");
    return *p == '\0' || *p == ',';
}

// Returns false if the field is not a real number, or a real(16) field is too
// long to be a numeric token.
static bool parse_real_from_buffer(char* buffer, int field_len,
        void* real_ptr, int32_t type_code, int scale_factor, int decimal_places)
{
    // Handle integer types
    if (is_formatted_read_integer(type_code)) {
        if (type_code == 18) {
            lf_int128 v128 = lf_i128_zero();
            if (field_len > 0) {
                if (lf_i128_from_decimal(buffer, (size_t)field_len, &v128) != 0) {
                    return false;
                }
            }
            memcpy(real_ptr, v128.bytes, 16);
            return true;
        }
        if (field_len == 0) {
            store_formatted_read_int(real_ptr, type_code, 0);
            return true;
        }
        char* temp = (char*)internal_malloc(field_len + 1);
        if (!temp) return false;
        memcpy(temp, buffer, field_len);
        temp[field_len] = '\0';
        errno = 0;
        char *endptr = NULL;
        long long val = strtoll(temp, &endptr, 10);
        bool ok = (errno != ERANGE && endptr != temp && *endptr == '\0' &&
            int64_fits_size((int64_t)val, formatted_read_component_size(type_code)));
        internal_free(temp);
        if (!ok) return false;
        store_formatted_read_int(real_ptr, type_code, (int64_t)val);
        return true;
    }
    if (!is_formatted_real_field(buffer)) {
        return false;
    }
    // Replace D/d and Q/q with E for parsing, check for exponent/decimal point
    bool has_exponent = false;
    bool has_decimal = false;
    for (int i = 0; i < field_len; i++) {
        if (buffer[i] == '.') {
            has_decimal = true;
        } else if (buffer[i] == 'D' || buffer[i] == 'd'
                || buffer[i] == 'Q' || buffer[i] == 'q') {
            buffer[i] = 'E';
            has_exponent = true;
        } else if (buffer[i] == 'E' || buffer[i] == 'e') {
            has_exponent = true;
        }
    }

    if (!has_exponent) {
        int len = (int)strlen(buffer);
        for (int i = 1; i < len; i++) {
            if (buffer[i] == '+' || buffer[i] == '-') {
                char prev = buffer[i - 1];
                if (prev == 'E' || prev == 'e' || prev == 'D' || prev == 'd') {
                    continue;
                }
                bool has_digit_before = false;
                bool has_digit_after = false;
                for (int j = 0; j < i; j++) {
                    if (isdigit((unsigned char)buffer[j])) {
                        has_digit_before = true;
                        break;
                    }
                }
                for (int j = i + 1; j < len; j++) {
                    if (isdigit((unsigned char)buffer[j])) {
                        has_digit_after = true;
                        break;
                    }
                }
                if (has_digit_before && has_digit_after) {
                    char *expanded = (char*)internal_malloc((size_t)len + 2);
                    if (expanded) {
                        memcpy(expanded, buffer, (size_t)i);
                        expanded[i] = 'E';
                        memcpy(expanded + i + 1, buffer + i, (size_t)(len - i + 1));
                        strcpy(buffer, expanded);
                        internal_free(expanded);
                        has_exponent = true;
                    }
                    break;
                }
            }
        }
    }

    int total_scale = 0;
    if (!has_decimal && decimal_places > 0) {
        total_scale += decimal_places;
    }
    if (!has_exponent) {
        total_scale += scale_factor;
    }
    if (type_code == 14) {
        lf_float128 v128 = _lfortran_f128_from_double(0.0);
        if (!lf_strtof128(buffer, &v128, NULL)) {
            const char *digits = buffer + strspn(buffer, " \t");
            if (strspn(digits, "+-.0123456789EeQq") > LF_F128_TOKEN_MAX) return false;
        }
        if (total_scale != 0) {
            v128 = _lfortran_f128_div(v128, _lfortran_f128_pow(_lfortran_f128_from_double(10.0),
                _lfortran_f128_from_double((double)total_scale)));
        }
        *((lf_float128*)real_ptr) = v128;
        return true;
    }
    if (type_code == 16) {
        long double v10 = lf_c_strtold(buffer, NULL);
        if (total_scale != 0) {
            v10 = v10 / powl(10.0L, (long double)total_scale);
        }
        store_real10_storage(real_ptr, v10);
        return true;
    }
    double v = lf_c_strtod(buffer, NULL);
    if (total_scale != 0) {
        v = v / pow(10.0, (double)total_scale);
    }
    if (type_code == 4) {
        *((float*)real_ptr) = (float)v;
    } else {
        *((double*)real_ptr) = v;
    }
    return true;
}

static void parse_logical_from_buffer(char* buffer, int field_len,
        void* log_ptr, int32_t type_code)
{
    int64_t value = 0;
    for (int i = 0; i < field_len; i++) {
        char c = toupper(buffer[i]);
        if (c == 'T') {
            value = 1;
            break;
        } else if (c == 'F') {
            value = 0;
            break;
        }
    }
    store_formatted_read_int(log_ptr, type_code, value);
}

// A destination of character kind > 1 holds `kind`-wide code units. With
// ENCODING='UTF-8' the field is decoded from UTF-8; otherwise each byte of the
// field is one character, as both GFortran and LLVM Flang do.
static void parse_wide_character_from_buffer(char* buffer, int field_len,
        char* str_data, int64_t str_len, int32_t char_kind, int encoding_mode)
{
    if (encoding_mode == 1) {
        _lfortran_utf8_to_unicode(buffer, field_len, str_data, str_len, char_kind);
        return;
    }
    for (int64_t i = 0; i < str_len; i++) {
        uint32_t cp = (i < field_len) ? (uint32_t)(unsigned char)buffer[i] : (uint32_t)' ';
        for (int32_t b = 0; b < char_kind; b++) {
            str_data[i * char_kind + b] = (char)((cp >> (8 * b)) & 0xff);
        }
    }
}

static void parse_character_from_buffer(char* buffer, int field_len,
        char* str_data, int64_t str_len, int width)
{
    pad_with_spaces(str_data, 0, str_len);
    if (width > (int)str_len) {
        if (field_len >= width) {
            memcpy(str_data, buffer + (width - (int)str_len), (size_t)str_len);
        } else if (field_len >= (int)str_len) {
            memcpy(str_data, buffer + (field_len - (int)str_len), (size_t)str_len);
        } else if (field_len > 0) {
            memcpy(str_data, buffer, (size_t)field_len);
        }
    } else {
        int copy_len = field_len;
        if (copy_len > width) copy_len = width;
        if (copy_len > (int)str_len) copy_len = (int)str_len;
        if (copy_len > 0) memcpy(str_data, buffer, (size_t)copy_len);
    }
}

static void append_record_text(InputSource *inputSource, int c)
{
    if (inputSource->record_text_len == inputSource->record_text_cap) {
        inputSource->record_text_cap = inputSource->record_text_cap
            ? 2 * inputSource->record_text_cap : 128;
        inputSource->record_text = (char*)internal_realloc(
            inputSource->record_text, inputSource->record_text_cap);
    }
    inputSource->record_text[inputSource->record_text_len++] = (char)c;
    inputSource->record_text_pos = inputSource->record_text_len;
}

// Get a character where a record of `file` may start.
static inline int input_getc_record(FILE *file)
{
    int c = input_getc(file);
#if defined(__EMSCRIPTEN__)
    // Recover a spurious EOF on interactive standard input: a record boundary
    // at the very start of a read looks like end of file on the first attempt,
    // because the previous line is fully delivered and the next one has not
    // been requested yet (see use_stdin_char_mode).  The retry pulls the next
    // line.  A second consecutive EOF is a genuine end of file.
    if (c == EOF && file == stdin) {
        clearerr(stdin);
        c = input_getc(stdin);
    }
#endif
    return c;
}

static inline int read_character(InputSource *inputSource)
{
    switch (inputSource->inputMethod) {

    case INPUT_FILE: {
        if (inputSource->record_text_pos < inputSource->record_text_len) {
            int c = (unsigned char)inputSource->record_text[
                inputSource->record_text_pos++];
            if (c != '\n') inputSource->pos_in_record++;
            return c;
        }
        int c = input_getc_record(inputSource->file);
        // CRLF is one external sequential/stream record terminator.
        // A lone CR remains data, as do characters in internal/direct files.
        if (c == '\r' && inputSource->access_id != 2) {
            int next = input_getc(inputSource->file);
            if (next == '\n') {
                c = '\n';
            } else if (next != EOF) {
                input_ungetc(next, inputSource->file);
            }
        }
        if (c != EOF && c != '\n') {
            inputSource->pos_in_record++;
        }
        if (c != EOF && inputSource->keep_record_text) {
            append_record_text(inputSource, c);
        }
        return c;
    }

    case INPUT_STRING:
        if ((int64_t)inputSource->str.pos < inputSource->str.len) {
            return (unsigned char)inputSource->str.buf[inputSource->str.pos++];
        }
        return EOF;
    }

    return EOF;
}

// Put back the end of the record that read_character has just returned
static void unread_record_end(InputSource *inputSource)
{
    if (inputSource->inputMethod == INPUT_STRING) {
        inputSource->str.pos--;
    } else if (inputSource->keep_record_text) {
        inputSource->record_text_pos--;
    } else {
        input_ungetc('\n', inputSource->file);
    }
}

static inline char* read_line(char *buf, int size, InputSource *inputSource)
{
    if (size <= 0) {
        return NULL;
    }

    // A zero-width formatted field calls this with size==1.  input_gets(buf, 1)
    // stores only a NUL and reads no characters.  glibc treats that
    // zero-character result as EOF and returns NULL; other libcs return buf.
    // Peek instead so an empty record is not reported as end-of-file.
    if (size == 1) {
        buf[0] = '\0';
        switch (inputSource->inputMethod) {
        case INPUT_FILE: {
            if (!inputSource->file) {
                return NULL;
            }
            if (inputSource->record_text_pos < inputSource->record_text_len) {
                return buf;
            }
            int c = input_getc(inputSource->file);
            if (c == EOF) {
                return NULL;
            }
            input_ungetc(c, inputSource->file);
            return buf;
        }
        case INPUT_STRING:
            if ((int64_t)inputSource->str.pos >= inputSource->str.len) {
                return NULL;
            }
            return buf;
        }
        return NULL;
    }

    int i = 0;

    switch (inputSource->inputMethod) {
    case INPUT_FILE: {
        if (inputSource->keep_record_text) {
            int c;
            while (i < size - 1 && (c = read_character(inputSource)) != EOF) {
                buf[i++] = (char)c;
                if (c == '\n') break;
            }
            buf[i] = '\0';
            return i ? buf : NULL;
        }
        char *ret = input_gets(buf, size, inputSource->file);
#if defined(__EMSCRIPTEN__)
        // A failed first read here is not necessarily end of file: when
        // stdin is served one line per read() (interactive use), the
        // previous record's line delivery can end exactly where this
        // read starts, and the 0-byte read latches a spurious EOF.
        // Retry once with a clean slate; genuine EOF fails the retry
        // too, so termination still works.
        if (ret == NULL && inputSource->file == stdin) {
            clearerr(inputSource->file);
            ret = input_gets(buf, size, inputSource->file);
        }
#endif
        if (ret == NULL) {
            return NULL;
        }
        size_t n = strlen(buf);
        // CRLF is one external sequential/stream record terminator.
        // A lone CR remains data, as do characters in direct files.
        if (inputSource->access_id != 2 && n > 0) {
            if (n >= 2 && buf[n - 1] == '\n' && buf[n - 2] == '\r') {
                buf[n - 2] = '\n';
                buf[--n] = '\0';
            } else if (buf[n - 1] == '\r') {
                // The LF may follow just past the end of the buffer.
                int next = input_getc(inputSource->file);
                if (next == '\n') {
                    buf[n - 1] = '\n';
                } else if (next != EOF) {
                    input_ungetc(next, inputSource->file);
                }
            }
        }
        // Keep record-local cursor in sync for T/TL/TR editing.
        // Count only non-newline chars consumed from current record.
        char *nl = (char*)memchr(buf, '\n', n);
        inputSource->pos_in_record += (long)(nl ? (size_t)(nl - buf) : n);
        if (inputSource->record_length >= 0 &&
                inputSource->pos_in_record > inputSource->record_length) {
            inputSource->pos_in_record = inputSource->record_length;
        }
        return buf;
    }
    case INPUT_STRING:
        while (i < size - 1 && (int64_t)inputSource->str.pos < inputSource->str.len) {
            char c = inputSource->str.buf[inputSource->str.pos++];
            buf[i++] = c;
            if (c == '\n') break;
        }

        if (i == 0) {
            return NULL;
        }

        buf[i] = '\0';
        return buf;
    }

    return NULL;
}

// Whether a part of the current record of a sequential or stream file was read.
// At the end of the file, this is the last record, and it ends without a newline.
static bool in_unterminated_record(const InputSource *inputSource)
{
    return inputSource->inputMethod == INPUT_FILE && inputSource->access_id != 2
        && inputSource->pos_in_record > 0;
}

// Whether an advancing READ gets blanks after the end of the last record of a
// file. With PAD='NO', and in a stream file, it reaches the end of the file.
static bool pads_unterminated_record(const InputSource *inputSource, bool pad_no)
{
    return !pad_no && inputSource->access_id != 1 && in_unterminated_record(inputSource);
}

// Read a field of at most `width` characters that a comma ends early. The comma
// is skipped and not stored. Returns NULL at the end of the file.
static char* read_field_to_comma(char *buf, int width, InputSource *inputSource,
        bool *ended_by_comma)
{
    int n = 0;
    int c = EOF;
    while (n < width && (c = read_character(inputSource)) != EOF && c != ',') {
        buf[n++] = (char)c;
        if (c == '\n') break;
    }
    buf[n] = '\0';
    *ended_by_comma = c == ',';
    return (n == 0 && c == EOF) ? NULL : buf;
}

static bool read_field(InputSource *inputSource, int read_width, bool advance_no,
        int32_t *iostat, int32_t *chunk, bool *consumed_newline,
        char **buffer, int *field_len, bool pad_no)
{
    *buffer = (char*)internal_malloc((size_t)read_width + 2);
    if (!*buffer) {
        printf("Memory allocation failed\n");
        error_exit();
    }

    if (inputSource->columns_past_end > 0) {
        // X or TR moved the start of the field past the end of the record
        *consumed_newline = read_character(inputSource) == '\n';
        inputSource->columns_past_end = 0;
    }
    // The last record of an internal file ends without a newline
    const bool internal_ended = inputSource->inputMethod == INPUT_STRING
        && inputSource->str.len >= 0
        && (int64_t)inputSource->str.pos >= inputSource->str.len;
    // A field does not continue in the next record of a direct access file: it
    // is padded with blanks as at the end of any other record
    long left = LONG_MAX;
    if (inputSource->inputMethod == INPUT_FILE && inputSource->access_id == 2) {
        left = inputSource->record_len - inputSource->pos_in_record;
    }
    const bool past_record = read_width > left;
    const int line_width = past_record ? (int)left : read_width;
    bool record_ended = *consumed_newline || internal_ended
        || (past_record && left <= 0);
    bool ended_by_comma = false;
    if (!record_ended && (inputSource->comma_ends_field
            && inputSource->record_has_comma && read_width > 0
            ? read_field_to_comma(*buffer, read_width, inputSource, &ended_by_comma)
            : read_line(*buffer, line_width + 1, inputSource)) == NULL) {
        int32_t status = input_end_status(inputSource->inputMethod == INPUT_FILE
            ? inputSource->file : NULL);
        // An earlier field may have taken the rest of a last record without a
        // newline.
        record_ended = status == -1 && !advance_no
            && pads_unterminated_record(inputSource, pad_no);
        if (!record_ended) {
            if (iostat) {
                *iostat = status;
            } else {
                fprintf(stderr, "Runtime Error: End of file\n");
                error_exit();
            }
            internal_free(*buffer);
            *buffer = NULL;
            *field_len = 0;
            return false;
        }
    }
    // The record has ended, so the field is empty and gets blank padding.
    if (record_ended) (*buffer)[0] = '\0';

    char* nl = strchr(*buffer, '\n');
    *field_len = (nl != NULL) ? (int)(nl - *buffer) : (int)strlen(*buffer);
    if (nl != NULL) {
        *nl = '\0';
        *consumed_newline = true;
    }

    record_ended = *consumed_newline || internal_ended || past_record
        || (*field_len < read_width
        && !ended_by_comma && in_unterminated_record(inputSource)
        && input_eof(inputSource->file));
    if (advance_no && record_ended && *field_len != read_width) {
        if (!iostat) {
            fprintf(stderr, "Runtime Error: End of record\n");
            error_exit();
        }
        *iostat = -2;
    }

    // PAD='NO': no blank padding, so a short record is an end-of-record
    // condition, or the end of the file for a last record without a newline.
    // An internal file has no such newline.
    const bool ends_record = *consumed_newline || internal_ended || past_record;
    if (pad_no && record_ended && read_width > 0 && *field_len < read_width) {
        if (iostat) {
            *iostat = ends_record ? -2 : -1;
        } else {
            fprintf(stderr, ends_record ? "Runtime Error: End of record\n"
                : "Runtime Error: End of file\n");
            error_exit();
        }
        internal_free(*buffer);
        *buffer = NULL;
        *field_len = 0;
        return false;
    }

    // SIZE= counts the characters of all the fields, without the padding
    if (chunk) *chunk += *field_len;
    return true;
}

// One scalar target of a formatted READ, collected at run time from the
// implied-do loops of the input list (type codes as in the variadic
// protocol below; for type codes 0 and 8, `ptr` is the character data and
// `len` its length).
typedef struct {
    int32_t type_code;
    void* ptr;
    int64_t len;
    int32_t kind;
} ReadTarget;

typedef struct {
    ReadTarget* items;
    int64_t n;
    int64_t capacity;
} ReadTargetList;

LFORTRAN_API void _lfortran_read_target_list_push(void** list,
    int32_t type_code, void* ptr, int64_t len, int32_t kind)
{
    ReadTargetList* l = (ReadTargetList*)*list;
    if (l == NULL) {
        l = (ReadTargetList*)internal_malloc(sizeof(ReadTargetList));
        l->items = NULL;
        l->n = 0;
        l->capacity = 0;
        *list = l;
    }
    if (l->n == l->capacity) {
        l->capacity = (l->capacity == 0) ? 16 : 2 * l->capacity;
        l->items = (ReadTarget*)internal_realloc(l->items,
            (size_t)l->capacity * sizeof(ReadTarget));
    }
    ReadTarget* t = &l->items[l->n++];
    t->type_code = type_code;
    t->ptr = ptr;
    t->len = len;
    t->kind = kind;
}

LFORTRAN_API void _lfortran_read_target_list_free(void* list)
{
    ReadTargetList* l = (ReadTargetList*)list;
    if (l == NULL) return;
    internal_free(l->items);
    internal_free(l);
}

// Tracks pending array elements for one-element-per-format-item reading.
// In Fortran, each array element consumes its own format edit descriptor,
// so we read one element per handler call and return to the format processor.
typedef struct {
    bool active;
    void* data_ptr;
    int32_t elem_tc;      // component type code (see _lfortran_formatted_read)
    int32_t n_elems;
    int32_t rank;
    int32_t* extents;
    int32_t* strides;
    int32_t current_idx;
    bool is_complex;
    bool reading_imag;    // for complex: true when next read is the imaginary part
    size_t component_sz;
    size_t elem_sz;
    bool is_char;
    int32_t char_kind;
    int64_t char_len;
    // The target list being read, or NULL. Its variadic argument is
    // consumed, but it counts as read (arg_idx) only after its last target.
    ReadTargetList* list;
    int64_t list_pos;      // index of the next target in `list`
} ArrayReadCont;

// If the next variadic read target is a non-empty target list
// (is_descriptor_array == 2, followed by a ReadTargetList*), consume it, so
// that the next scalar targets are taken from it.
static void start_read_target_list(va_list *args, int32_t no_of_args,
        int *arg_idx, ArrayReadCont *arr_cont)
{
    if (arr_cont->active || arr_cont->list != NULL || *arg_idx >= no_of_args) return;
    va_list probe;
    va_copy(probe, *args);
    int32_t is_descriptor_array = va_arg(probe, int32_t);
    va_end(probe);
    if (is_descriptor_array != 2) return;
    (void)va_arg(*args, int32_t);
    arr_cont->list = va_arg(*args, ReadTargetList*);
    arr_cont->list_pos = 0;
}

// Takes the next scalar target of a formatted READ: the next target of the
// target list being read, or else the next variadic argument,
// (0, type code, pointer[, length[, kind]]). Returns false if that argument
// is an array descriptor instead, with its is_descriptor_array consumed.
static bool next_scalar_read_target(va_list *args, int *arg_idx,
        ArrayReadCont *arr_cont, ReadTarget *t)
{
    if (arr_cont->list != NULL) {
        *t = arr_cont->list->items[arr_cont->list_pos++];
        if (arr_cont->list_pos >= arr_cont->list->n) {
            arr_cont->list = NULL;
            (*arg_idx)++;
        }
        return true;
    }
    int32_t is_descriptor_array = va_arg(*args, int32_t);
    if (is_descriptor_array) {
        return false;
    }
    t->type_code = va_arg(*args, int32_t);
    t->ptr = va_arg(*args, void*);
    t->len = 0;
    t->kind = 1;
    if (t->type_code == 0 || t->type_code == 8) {
        char** str_data_ptr = (char**)t->ptr;
        t->ptr = str_data_ptr ? *str_data_ptr : NULL;
        t->len = va_arg(*args, int64_t);
        if (t->type_code == 8) {
            t->kind = va_arg(*args, int32_t);
        }
    }
    (*arg_idx)++;
    return true;
}

static bool skip_empty_descriptor_read_target(va_list *args, int32_t no_of_args,
        int *arg_idx)
{
    if (*arg_idx >= no_of_args) {
        return false;
    }

    va_list probe;
    va_copy(probe, *args);
    int32_t is_descriptor_array = va_arg(probe, int32_t);
    if (!is_descriptor_array) {
        va_end(probe);
        return false;
    }
    if (is_descriptor_array == 2) {
        ReadTargetList* list = va_arg(probe, ReadTargetList*);
        va_end(probe);
        if (list != NULL && list->n > 0) {
            return false;
        }
        (void)va_arg(*args, int32_t);
        (void)va_arg(*args, ReadTargetList*);
        (*arg_idx)++;
        return true;
    }

    int32_t elem_tc = va_arg(probe, int32_t);
    (void)va_arg(probe, void*);
    int32_t n_elems = va_arg(probe, int32_t);
    (void)va_arg(probe, int32_t);
    (void)va_arg(probe, int32_t*);
    (void)va_arg(probe, int32_t*);
    if (elem_tc == 0 || elem_tc == 8) {
        (void)va_arg(probe, int64_t);
        if (elem_tc == 8) {
            (void)va_arg(probe, int32_t);
        }
    }
    va_end(probe);

    if (n_elems > 0) {
        return false;
    }

    (void)va_arg(*args, int32_t);
    (void)va_arg(*args, int32_t);
    (void)va_arg(*args, void*);
    (void)va_arg(*args, int32_t);
    (void)va_arg(*args, int32_t);
    (void)va_arg(*args, int32_t*);
    (void)va_arg(*args, int32_t*);
    if (elem_tc == 0 || elem_tc == 8) {
        (void)va_arg(*args, int64_t);
        if (elem_tc == 8) {
            (void)va_arg(*args, int32_t);
        }
    }
    (*arg_idx)++;
    return true;
}

static bool is_character_read_target(const ReadTarget *t)
{
    return t->type_code == 0 || t->type_code == 8;
}

// A scalar or array target of type `type_code`, which its edit descriptor
// `edit` cannot read, such as a character item for a numeric descriptor, or a
// real item for I. This is an error condition: it sets IOSTAT, or else ends the
// program.
static bool read_target_type_mismatch(int32_t *iostat, int32_t type_code,
        const char *edit)
{
    if (iostat) {
        *iostat = 5010;
        return false;
    }
    fprintf(stderr, "Runtime Error: formatted READ of %s item with %s edit descriptor\n",
        type_code == 0 || type_code == 8 ? "a character"
            : is_formatted_read_logical(type_code) ? "a logical"
            : is_formatted_read_integer(type_code) ? "an integer"
            : is_formatted_read_complex(type_code) ? "a complex" : "a real",
        edit);
    error_exit();
}

static int64_t get_array_read_offset(const ArrayReadCont *arr_cont, int32_t idx)
{
    int64_t offset = 0;
    int32_t remaining = idx;
    for (int32_t d = 0; d < arr_cont->rank; d++) {
        int32_t extent = arr_cont->extents[d];
        if (extent <= 0) return 0;
        int32_t dim_idx = remaining % extent;
        remaining /= extent;
        offset += (int64_t)dim_idx * (int64_t)arr_cont->strides[d];
    }
    return offset;
}

// Expand one array input item into scalar targets, in descriptor element
// order (dimension 0 fastest). A complex element is two component targets.
LFORTRAN_API void _lfortran_read_target_list_push_array(void** list,
        int32_t type_code, void* data, int32_t n_elems, int32_t rank,
        int32_t* extents, int32_t* strides, int64_t elem_len, int32_t char_kind)
{
    if (n_elems <= 0) {
        return;
    }
    bool is_char = (type_code == 0 || type_code == 8);
    bool is_complex = is_formatted_read_complex(type_code);
    size_t component_sz = is_char ? 0 : formatted_read_component_size(type_code);
    size_t elem_bytes = is_char
        ? (size_t)elem_len * (size_t)(char_kind > 0 ? char_kind : 1)
        : (is_complex ? 2 * component_sz : component_sz);
    int32_t component_tc = type_code;
    if (is_complex) {
        component_tc = (type_code == 6) ? 4 : (type_code == 15) ? 14
            : (type_code == 17) ? 16 : 5;
    }
    ArrayReadCont shape = {0};
    shape.rank = rank;
    shape.extents = extents;
    shape.strides = strides;
    for (int32_t i = 0; i < n_elems; i++) {
        char* elem = (char*)data + get_array_read_offset(&shape, i) * (int64_t)elem_bytes;
        if (is_char) {
            _lfortran_read_target_list_push(list, type_code, elem, elem_len,
                char_kind > 0 ? char_kind : 1);
        } else if (is_complex) {
            _lfortran_read_target_list_push(list, component_tc, elem, 0, 1);
            _lfortran_read_target_list_push(list, component_tc, elem + component_sz, 0, 1);
        } else {
            _lfortran_read_target_list_push(list, type_code, elem, 0, 1);
        }
    }
}

// Start reading the numeric or logical descriptor array `data_ptr` of type
// `elem_tc`, one component per edit, resetting all of `arr_cont`. Returns
// false if `accepts` (the item types the edit can read) rejects `elem_tc`.
static bool start_array_read(ArrayReadCont *arr_cont, bool (*accepts)(int32_t),
        int32_t elem_tc, void* data_ptr, int32_t n_elems, int32_t rank,
        int32_t* extents, int32_t* strides)
{
    if (!accepts(elem_tc)) {
        return false;
    }
    bool is_complex = is_formatted_read_complex(elem_tc);
    size_t component_sz = formatted_read_component_size(elem_tc);
    *arr_cont = (ArrayReadCont){0};
    arr_cont->data_ptr = data_ptr;
    arr_cont->elem_tc = is_complex ? ((elem_tc == 6) ? 4 : (elem_tc == 15) ? 14 : (elem_tc == 17) ? 16 : 5) : elem_tc;
    arr_cont->n_elems = n_elems;
    arr_cont->rank = rank;
    arr_cont->extents = extents;
    arr_cont->strides = strides;
    arr_cont->is_complex = is_complex;
    arr_cont->component_sz = component_sz;
    arr_cont->elem_sz = is_complex ? (2 * component_sz) : component_sz;
    arr_cont->active = true;
    return true;
}

// Address of the next component of the numeric or logical array being read
static void* array_read_target(const ArrayReadCont *arr_cont)
{
    int64_t offset = get_array_read_offset(arr_cont, arr_cont->current_idx);
    char* elem_ptr = (char*)arr_cont->data_ptr + offset * (int64_t)arr_cont->elem_sz;
    return (arr_cont->is_complex && arr_cont->reading_imag)
        ? (void*)(elem_ptr + arr_cont->component_sz) : (void*)elem_ptr;
}

// Move past the component of the numeric or logical array just read
static void advance_array_read(ArrayReadCont *arr_cont)
{
    if (arr_cont->is_complex && !arr_cont->reading_imag) {
        arr_cont->reading_imag = true;
        return;
    }
    arr_cont->reading_imag = false;
    arr_cont->current_idx++;
    if (arr_cont->current_idx >= arr_cont->n_elems) arr_cont->active = false;
}

static bool read_character_target(InputSource *inputSource, int width, bool advance_no,
        int32_t *iostat, int32_t *chunk, bool *consumed_newline, bool pad_no,
        char* str_data, int64_t str_len, int32_t char_kind)
{
    if (str_data == NULL) {
        printf("Runtime Error: Unallocated string in formatted read\n");
        error_exit();
    }

    int read_width = (width > 0) ? width : (int)str_len;
    if (read_width < 0) read_width = 0;

    char* buffer = NULL;
    int field_len = 0;
    if (!read_field(inputSource, read_width, advance_no, iostat, chunk,
            consumed_newline, &buffer, &field_len, pad_no)) {
        return false;
    }

    if (char_kind > 1) {
        parse_wide_character_from_buffer(buffer, field_len, str_data, str_len,
            char_kind, inputSource->encoding_mode);
    } else {
        parse_character_from_buffer(buffer, field_len, str_data, str_len, read_width);
    }

    internal_free(buffer);
    return true;
}

static bool handle_read_A(InputSource *inputSource, va_list *args, int width, bool advance_no,
        int32_t *iostat, int32_t *chunk, bool *consumed_newline, bool pad_no, int *arg_idx,
        ArrayReadCont *arr_cont)
{
    if (arr_cont->active) {
        if (arr_cont->is_char) {
            int32_t i = arr_cont->current_idx;
            size_t elem_bytes = (size_t)arr_cont->char_len * (size_t)arr_cont->char_kind;
            int64_t offset = get_array_read_offset(arr_cont, i);
            char* str_data = (char*)arr_cont->data_ptr + offset * (int64_t)elem_bytes;
            if (!read_character_target(inputSource, width, advance_no, iostat, chunk,
                    consumed_newline, pad_no, str_data, arr_cont->char_len,
                    arr_cont->char_kind)) {
                arr_cont->active = false;
                return false;
            }
            arr_cont->current_idx++;
            if (arr_cont->current_idx >= arr_cont->n_elems) arr_cont->active = false;
            return true;
        }
        if (!is_formatted_read_numeric(arr_cont->elem_tc)) {
            arr_cont->active = false;
            return read_target_type_mismatch(iostat, arr_cont->elem_tc, "an A");
        }
        if (!read_character_target(inputSource, width, advance_no, iostat, chunk,
                consumed_newline, pad_no, (char*)array_read_target(arr_cont),
                (int64_t)arr_cont->component_sz, 1)) {
            arr_cont->active = false;
            return false;
        }
        advance_array_read(arr_cont);
        return true;
    }

    ReadTarget t;
    if (!next_scalar_read_target(args, arg_idx, arr_cont, &t)) {
        int32_t type_code = va_arg(*args, int32_t);
        int32_t char_kind = 1;
        char* data_ptr = va_arg(*args, char*);
        int32_t n_elems = va_arg(*args, int32_t);
        int32_t rank = va_arg(*args, int32_t);
        int32_t* extents = va_arg(*args, int32_t*);
        int32_t* strides = va_arg(*args, int32_t*);
        if (type_code == 0 || type_code == 8) {
            int64_t str_len = va_arg(*args, int64_t);
            if (type_code == 8) {
                char_kind = va_arg(*args, int32_t);
            }
            (*arg_idx)++;

            if (data_ptr == NULL) {
                printf("Runtime Error: Unallocated string in formatted read\n");
                error_exit();
            }
            if (n_elems <= 0) {
                return true;
            }
            if (!read_character_target(inputSource, width, advance_no, iostat, chunk,
                    consumed_newline, pad_no, data_ptr, str_len, char_kind)) {
                return false;
            }
            arr_cont->data_ptr = data_ptr;
            arr_cont->elem_tc = type_code;
            arr_cont->n_elems = n_elems;
            arr_cont->rank = rank;
            arr_cont->extents = extents;
            arr_cont->strides = strides;
            arr_cont->current_idx = 1;
            arr_cont->is_complex = false;
            arr_cont->reading_imag = false;
            arr_cont->component_sz = 0;
            arr_cont->elem_sz = (size_t)str_len * (size_t)char_kind;
            arr_cont->is_char = true;
            arr_cont->char_kind = char_kind;
            arr_cont->char_len = str_len;
            arr_cont->active = (n_elems > 1);
            return true;
        }
        (*arg_idx)++;
        if (n_elems <= 0) {
            return true;
        }
        if (!start_array_read(arr_cont, is_formatted_read_numeric, type_code,
                data_ptr, n_elems, rank, extents, strides)) {
            return read_target_type_mismatch(iostat, type_code, "an A");
        }
        if (!read_character_target(inputSource, width, advance_no, iostat, chunk,
                consumed_newline, pad_no, (char*)array_read_target(arr_cont),
                (int64_t)arr_cont->component_sz, 1)) {
            arr_cont->active = false;
            return false;
        }
        advance_array_read(arr_cont);
        return true;
    }

    if (!is_character_read_target(&t)) {
        if (!is_formatted_read_numeric(t.type_code)) {
            return read_target_type_mismatch(iostat, t.type_code, "an A");
        }
        size_t item_bytes = formatted_read_component_size(t.type_code);
        if (item_bytes == 0) {
            return read_target_type_mismatch(iostat, t.type_code, "an A");
        }
        if (!read_character_target(inputSource, width, advance_no, iostat, chunk,
                consumed_newline, pad_no, (char*)t.ptr, (int64_t)item_bytes, 1)) {
            return false;
        }
        if (is_formatted_read_complex(t.type_code)) {
            return read_character_target(inputSource, width, advance_no, iostat, chunk,
                consumed_newline, pad_no, (char*)t.ptr + item_bytes,
                (int64_t)item_bytes, 1);
        }
        return true;
    }
    return read_character_target(inputSource, width, advance_no, iostat, chunk,
        consumed_newline, pad_no, (char*)t.ptr, t.len, t.kind);
}

// Read the next element of the logical or integer array in `arr_cont` with an
// L edit
static bool read_logical_array_component(InputSource *inputSource, int width,
        bool advance_no, int32_t *iostat, int32_t *chunk, bool *consumed_newline,
        bool pad_no, ArrayReadCont *arr_cont)
{
    int read_width = (width > 0) ? width : 1;
    char* buffer = NULL;
    int field_len = 0;
    if (!read_field(inputSource, read_width, advance_no, iostat, chunk,
            consumed_newline, &buffer, &field_len, pad_no)) {
        arr_cont->active = false;
        return false;
    }
    parse_logical_from_buffer(buffer, field_len, array_read_target(arr_cont),
        arr_cont->elem_tc);
    internal_free(buffer);
    advance_array_read(arr_cont);
    return true;
}

static bool handle_read_L(InputSource *inputSource, va_list *args, int width, bool advance_no,
        int32_t *iostat, int32_t *chunk, bool *consumed_newline, bool pad_no, int *arg_idx,
        ArrayReadCont *arr_cont)
{
    if (arr_cont->active) {
        if (arr_cont->is_char || !is_formatted_read_l_item(arr_cont->elem_tc)) {
            arr_cont->active = false;
            return read_target_type_mismatch(iostat, arr_cont->elem_tc, "an L");
        }
        return read_logical_array_component(inputSource, width, advance_no,
            iostat, chunk, consumed_newline, pad_no, arr_cont);
    }

    ReadTarget t;
    if (!next_scalar_read_target(args, arg_idx, arr_cont, &t)) {
        int32_t type_code = va_arg(*args, int32_t);
        void* data_ptr = va_arg(*args, void*);
        int32_t n_elems = va_arg(*args, int32_t);
        int32_t rank = va_arg(*args, int32_t);
        int32_t* extents = va_arg(*args, int32_t*);
        int32_t* strides = va_arg(*args, int32_t*);
        (*arg_idx)++;
        if (n_elems <= 0) {
            return true;
        }
        if (!start_array_read(arr_cont, is_formatted_read_l_item, type_code,
                data_ptr, n_elems, rank, extents, strides)) {
            return read_target_type_mismatch(iostat, type_code, "an L");
        }
        return read_logical_array_component(inputSource, width, advance_no,
            iostat, chunk, consumed_newline, pad_no, arr_cont);
    }
    if (!is_formatted_read_l_item(t.type_code)) {
        return read_target_type_mismatch(iostat, t.type_code, "an L");
    }
    int32_t type_code = t.type_code;
    void* log_ptr = t.ptr;

    int read_width = (width > 0) ? width : 1;
    if (read_width < 0) read_width = 0;

    char* buffer = NULL;
    int field_len = 0;
    if (!read_field(inputSource, read_width, advance_no, iostat, chunk,
            consumed_newline, &buffer, &field_len, pad_no)) {
        return false;
    }

    parse_logical_from_buffer(buffer, field_len, log_ptr, type_code);

    internal_free(buffer);
    return true;
}

// Report the input field `field` that its data edit descriptor cannot read:
// set IOSTAT= to `status`, or stop if the statement has no IOSTAT= or ERR=.
static void report_bad_input_field(const char *field, const char *type,
        int32_t *iostat, int32_t status)
{
    if (iostat) {
        *iostat = status;
        return;
    }
    fprintf(stderr, "Runtime Error: Bad %s value `%s` in formatted read\n", type, field);
    error_exit();
}

// Read the next element of the integer array in `arr_cont` with an I edit
static bool read_integer_array_component(InputSource *inputSource, int width,
        bool advance_no, int32_t *iostat, int32_t *chunk, bool *consumed_newline,
        bool pad_no, int blank_mode, ArrayReadCont *arr_cont)
{
    int read_width = (width > 0) ? width : 10;
    char* buffer = NULL; int field_len = 0;
    if (!read_field(inputSource, read_width, advance_no, iostat, chunk,
                    consumed_newline, &buffer, &field_len, pad_no)) {
        arr_cont->active = false;
        return false;
    }
    bool parse_error = false;
    parse_integer_from_buffer(buffer, field_len, array_read_target(arr_cont),
        arr_cont->elem_tc, blank_mode, &parse_error);
    if (parse_error) report_bad_input_field(buffer, "integer", iostat, 5010);
    internal_free(buffer);
    if (parse_error) { arr_cont->active = false; return false; }
    advance_array_read(arr_cont);
    return true;
}

static bool handle_read_I(InputSource *inputSource, va_list *args, int width, bool advance_no,
        int32_t *iostat, int32_t *chunk, bool *consumed_newline, bool pad_no, int *arg_idx, int blank_mode,
        ArrayReadCont *arr_cont)
{
    if (arr_cont->active) {
        if (arr_cont->is_char || !is_formatted_read_integer(arr_cont->elem_tc)) {
            arr_cont->active = false;
            return read_target_type_mismatch(iostat, arr_cont->elem_tc, "an I");
        }
        return read_integer_array_component(inputSource, width, advance_no,
            iostat, chunk, consumed_newline, pad_no, blank_mode, arr_cont);
    }
    ReadTarget t;
    if (!next_scalar_read_target(args, arg_idx, arr_cont, &t)) {
        int32_t elem_tc  = va_arg(*args, int32_t);
        void*   data_ptr = va_arg(*args, void*);
        int32_t n_elems  = va_arg(*args, int32_t);
        int32_t rank     = va_arg(*args, int32_t);
        int32_t* extents = va_arg(*args, int32_t*);
        int32_t* strides = va_arg(*args, int32_t*);
        (*arg_idx)++;
        if (n_elems <= 0) {
            return true;
        }
        if (!start_array_read(arr_cont, is_formatted_read_integer, elem_tc,
                data_ptr, n_elems, rank, extents, strides)) {
            return read_target_type_mismatch(iostat, elem_tc, "an I");
        }
        return read_integer_array_component(inputSource, width, advance_no,
            iostat, chunk, consumed_newline, pad_no, blank_mode, arr_cont);
    }
    if (!is_formatted_read_l_item(t.type_code)) {
        return read_target_type_mismatch(iostat, t.type_code, "an I");
    }
    int32_t type_code = t.type_code;
    void* int_ptr = t.ptr;

    int read_width = (width > 0) ? width : 10;
    if (read_width < 0) read_width = 0;

    char* buffer = NULL;
    int field_len = 0;
    if (!read_field(inputSource, read_width, advance_no, iostat, chunk,
            consumed_newline, &buffer, &field_len, pad_no)) {
        return false;
    }
    bool parse_error = false;
    parse_integer_from_buffer(buffer, field_len, int_ptr, type_code, blank_mode, &parse_error);
    if (parse_error) report_bad_input_field(buffer, "integer", iostat, 5010);
    internal_free(buffer);
    return !parse_error;
}

// Read the next component of the array in `arr_cont` with a B/O/Z edit
static bool read_boz_array_component(InputSource *inputSource, int width,
        bool advance_no, int32_t *iostat, int32_t *chunk, bool *consumed_newline,
        bool pad_no, int blank_mode, int base, ArrayReadCont *arr_cont)
{
    int read_width = (width > 0) ? width : 10;
    char* buffer = NULL; int field_len = 0;
    if (!read_field(inputSource, read_width, advance_no, iostat, chunk,
                    consumed_newline, &buffer, &field_len, pad_no)) {
        arr_cont->active = false;
        return false;
    }
    bool parse_error = false;
    parse_boz_from_buffer(buffer, field_len, array_read_target(arr_cont),
        arr_cont->elem_tc, base, blank_mode, &parse_error);
    if (parse_error) report_bad_input_field(buffer, "B, O or Z", iostat, 5010);
    internal_free(buffer);
    if (parse_error) { arr_cont->active = false; return false; }
    advance_array_read(arr_cont);
    return true;
}

// Handle B/O/Z (binary/octal/hex) descriptors on read: an integer item gets
// the value, a real or complex component its bit pattern.
// `base` is 2, 8, or 16.
static bool handle_read_BOZ(InputSource *inputSource, va_list *args, int width, bool advance_no,
        int32_t *iostat, int32_t *chunk, bool *consumed_newline, bool pad_no, int *arg_idx,
        int blank_mode, int base, ArrayReadCont *arr_cont)
{
    if (arr_cont->active) {
        if (arr_cont->is_char || !is_formatted_read_numeric(arr_cont->elem_tc)) {
            arr_cont->active = false;
            return read_target_type_mismatch(iostat, arr_cont->elem_tc, "a B, O or Z");
        }
        return read_boz_array_component(inputSource, width, advance_no, iostat,
            chunk, consumed_newline, pad_no, blank_mode, base, arr_cont);
    }
    ReadTarget t;
    if (!next_scalar_read_target(args, arg_idx, arr_cont, &t)) {
        int32_t elem_tc  = va_arg(*args, int32_t);
        void*   data_ptr = va_arg(*args, void*);
        int32_t n_elems  = va_arg(*args, int32_t);
        int32_t rank     = va_arg(*args, int32_t);
        int32_t* extents = va_arg(*args, int32_t*);
        int32_t* strides = va_arg(*args, int32_t*);
        (*arg_idx)++;
        if (n_elems <= 0) {
            return true;
        }
        if (!start_array_read(arr_cont, is_formatted_read_numeric, elem_tc,
                data_ptr, n_elems, rank, extents, strides)) {
            return read_target_type_mismatch(iostat, elem_tc, "a B, O or Z");
        }
        return read_boz_array_component(inputSource, width, advance_no, iostat,
            chunk, consumed_newline, pad_no, blank_mode, base, arr_cont);
    }
    if (is_character_read_target(&t)) {
        return read_target_type_mismatch(iostat, t.type_code, "a B, O or Z");
    }
    int32_t type_code = t.type_code;
    void* int_ptr = t.ptr;

    int read_width = (width > 0) ? width : 10;
    if (read_width < 0) read_width = 0;

    char* buffer = NULL;
    int field_len = 0;
    if (!read_field(inputSource, read_width, advance_no, iostat, chunk,
            consumed_newline, &buffer, &field_len, pad_no)) {
        return false;
    }
    bool parse_error = false;
    parse_boz_from_buffer(buffer, field_len, int_ptr, type_code, base, blank_mode, &parse_error);
    if (parse_error) report_bad_input_field(buffer, "B, O or Z", iostat, 5010);
    internal_free(buffer);
    return !parse_error;
}

// The `.d` of a real descriptor. The exponent width `Ee` after it is skipped,
// but `F6.2E9.2` is two descriptors: `E9` is not a width if a `.` follows.
static int parse_decimals(const fchar* fmt, int64_t fmt_len, int64_t *fmt_pos)
{
    int decimals = 0;
    if (*fmt_pos < fmt_len && fmt[*fmt_pos] == '.') {
        (*fmt_pos)++;
        while (*fmt_pos < fmt_len && isdigit((unsigned char)fmt[*fmt_pos])) {
            decimals = decimals * 10 + (fmt[*fmt_pos] - '0');
            (*fmt_pos)++;
        }
    }
    if (*fmt_pos < fmt_len && (toupper(fmt[*fmt_pos]) == 'E' ||
                                toupper(fmt[*fmt_pos]) == 'N')) {
        int64_t end = *fmt_pos + 1;
        while (end < fmt_len && isdigit((unsigned char)fmt[end])) end++;
        if (end > *fmt_pos + 1 && !(end < fmt_len && fmt[end] == '.')) {
            *fmt_pos = end;
        }
    }
    return decimals;
}

static bool read_and_parse_real_field(InputSource *inputSource, void* elem_ptr,
        int32_t type_code, int read_width, bool advance_no,
        int32_t *iostat, int32_t *chunk, bool *consumed_newline, bool pad_no,
        int blank_mode, int scale_factor, int decimal_mode, int decimal_places)
{
    char* buffer = NULL;
    int field_len = 0;
    if (!read_field(inputSource, read_width, advance_no, iostat, chunk,
            consumed_newline, &buffer, &field_len, pad_no)) {
        return false;
    }
    field_len = process_numeric_field_blanks(buffer, field_len, buffer,
        blank_mode);
    if (decimal_mode == 1) {
        for (int ri = 0; ri < field_len; ri++) {
            if (buffer[ri] == ',') { buffer[ri] = '.'; break; }
        }
    }
    bool ok = parse_real_from_buffer(buffer, field_len, elem_ptr, type_code, scale_factor, decimal_places);
    if (!ok) report_bad_input_field(buffer, "numeric", iostat, 1);
    internal_free(buffer);
    return ok;
}

// Read the next component of the array in `arr_cont` with an F/E/D/G edit
static bool read_real_array_component(InputSource *inputSource, int read_width,
        bool advance_no, int32_t *iostat, int32_t *chunk, bool *consumed_newline,
        bool pad_no, int blank_mode, int scale_factor, int decimal_mode,
        int decimal_places, ArrayReadCont *arr_cont)
{
    if (!read_and_parse_real_field(inputSource, array_read_target(arr_cont),
            arr_cont->elem_tc, read_width, advance_no,
            iostat, chunk, consumed_newline, pad_no,
            blank_mode, scale_factor, decimal_mode, decimal_places)) {
        arr_cont->active = false;
        return false;
    }
    advance_array_read(arr_cont);
    return true;
}

static bool handle_read_real(InputSource *inputSource, va_list *args, int width, bool advance_no,
        int32_t *iostat, int32_t *chunk, bool *consumed_newline, bool pad_no, int *arg_idx, int blank_mode, int scale_factor, int decimal_mode,
        ArrayReadCont *arr_cont, int decimal_places)
{
    int read_width = (width > 0) ? width : 15;
    if (read_width < 0) read_width = 0;

    if (arr_cont->active) {
        if (arr_cont->is_char || !is_formatted_read_numeric(arr_cont->elem_tc)) {
            arr_cont->active = false;
            return read_target_type_mismatch(iostat, arr_cont->elem_tc, "an F, E, D or G");
        }
        return read_real_array_component(inputSource, read_width, advance_no,
            iostat, chunk, consumed_newline, pad_no, blank_mode, scale_factor,
            decimal_mode, decimal_places, arr_cont);
    }

    ReadTarget t;
    if (!next_scalar_read_target(args, arg_idx, arr_cont, &t)) {
        int32_t elem_tc  = va_arg(*args, int32_t);
        void*   data_ptr = va_arg(*args, void*);
        int32_t n_elems  = va_arg(*args, int32_t);
        int32_t rank     = va_arg(*args, int32_t);
        int32_t* extents = va_arg(*args, int32_t*);
        int32_t* strides = va_arg(*args, int32_t*);
        (*arg_idx)++;
        if (n_elems <= 0) {
            return true;
        }
        if (!start_array_read(arr_cont, is_formatted_read_numeric, elem_tc,
                data_ptr, n_elems, rank, extents, strides)) {
            return read_target_type_mismatch(iostat, elem_tc, "an F, E, D or G");
        }
        return read_real_array_component(inputSource, read_width, advance_no,
            iostat, chunk, consumed_newline, pad_no, blank_mode, scale_factor,
            decimal_mode, decimal_places, arr_cont);
    }

    // Scalar path
    if (!is_formatted_read_numeric(t.type_code)) {
        return read_target_type_mismatch(iostat, t.type_code, "an F, E, D or G");
    }
    int32_t type_code = t.type_code;
    void* real_ptr = t.ptr;
    bool is_complex = is_formatted_read_complex(type_code);
    if (type_code == 6) type_code = 4;
    if (type_code == 7) type_code = 5;
    if (type_code == 15) type_code = 14;
    if (type_code == 17) type_code = 16;

    if (!read_and_parse_real_field(inputSource, real_ptr, type_code,
            read_width, advance_no,
            iostat, chunk, consumed_newline, pad_no,
            blank_mode, scale_factor, decimal_mode, decimal_places)) {
        return false;
    }
    if (is_complex) {
        void* imag_ptr = (type_code == 4) ? (void*)((float*)real_ptr + 1)
            : (type_code == 14) ? (void*)((lf_float128*)real_ptr + 1)
            : (type_code == 16) ? (void*)((char*)real_ptr + REAL10_SIZE)
            : (void*)((double*)real_ptr + 1);
        if (!read_and_parse_real_field(inputSource, imag_ptr, type_code,
                read_width, advance_no,
                iostat, chunk, consumed_newline, pad_no,
                blank_mode, scale_factor, decimal_mode, decimal_places)) {
            return false;
        }
    }
    
    return true;
}

// The position may be moved past the end of the record. That is an end of
// record only if characters are then read from there (F2018 13.8.1.1).
static void handle_read_X(InputSource *inputSource, int width,
        int32_t *iostat, bool *consumed_newline)
{
    if (*consumed_newline) return;
    int skip = (width > 0) ? width : 1;
    for (int i = 0; i < skip; i++) {
        int c = read_character(inputSource);
        if (c == EOF) {
            int32_t status = input_end_status(
                inputSource->inputMethod == INPUT_FILE ? inputSource->file : NULL);
            // X transmits no characters, so it does not reach the end of the
            // file (F2018 12.11.1). A field that follows does. An array
            // without elements has no record.
            bool in_record = inputSource->inputMethod == INPUT_FILE
                || inputSource->str.len >= 0;
            if (status == -1 && in_record) {
                inputSource->columns_past_end += skip - i;
            } else if (iostat) {
                *iostat = status;
            }
            break;
        }
        if (c == '\n') {
            unread_record_end(inputSource);
            inputSource->columns_past_end += skip - i;
            break;
        }
    }
}

// Position of the record that starts at the current position of the file,
// or -1 if seeking back to it would not read it again.
static long record_start_position(InputSource *inputSource)
{
    return inputSource->rereadable ? ftell(inputSource->file) : -1;
}

// Initialize record state: reset position to column 1 and compute record length
static void init_record_state(InputSource *inputSource)
{
    inputSource->pos_in_record = 0;
    inputSource->columns_past_end = 0;
    inputSource->record_text_len = inputSource->record_text_pos = 0;
    
    if (inputSource->inputMethod == INPUT_FILE && inputSource->file) {
        // For sequential/stream access, scan from record_start_pos to find '\n'
        if (inputSource->access_id != 2) {  // Not direct access
            // Streams that cannot be read again (pipes, terminals) have
            // record_start_pos == -1.  fseek/fgetc would silently consume
            // data that can never be put back, so skip the pre-scan and
            // leave record_length as a large sentinel value instead.
            if (inputSource->record_start_pos < 0) {
                inputSource->record_length = LONG_MAX;
                inputSource->record_has_comma = true;
            } else {
                long saved_pos = ftell(inputSource->file);
                fseek(inputSource->file, inputSource->record_start_pos, SEEK_SET);
                
                inputSource->record_length = 0;
                inputSource->record_has_comma = false;
                int c, previous = EOF;
                while ((c = input_getc(inputSource->file)) != EOF && c != '\n') {
                    inputSource->record_length++;
                    if (c == ',') inputSource->record_has_comma = true;
                    previous = c;
                }
                if (c == '\n' && previous == '\r') {
                    inputSource->record_length--;
                }
                
                // Restore position to start of record
                fseek(inputSource->file, inputSource->record_start_pos, SEEK_SET);
                (void)saved_pos;
            }
        } else {
            // For direct access, record_length is already known from record_len
            inputSource->record_length = inputSource->record_len;
        }
    } else if (inputSource->inputMethod == INPUT_STRING) {
        // For strings, scan from current position to find newline or end of buffer
        inputSource->str.record_start = inputSource->str.pos;
        inputSource->record_length = saturate_to_long(inputSource->str.len - (int64_t)inputSource->str.pos);
        for (size_t i = inputSource->str.pos; i < (size_t)inputSource->str.len; i++) {
            if (inputSource->str.buf[i] == '\n') {
                inputSource->record_length = (long)(i - inputSource->str.pos);
                break;
            }
        }
    }
}

// Move to the 0-based column `target` of a record whose text is kept, or to
// the end of the record if it is shorter.
static void tab_in_record_text(InputSource *inputSource, long target,
        bool *consumed_newline)
{
    size_t len = inputSource->record_text_len;
    bool ended = len > 0 && inputSource->record_text[len - 1] == '\n';
    size_t columns = ended ? len - 1 : len;
    if ((size_t)target <= columns) {
        inputSource->record_text_pos = (size_t)target;
    } else {
        inputSource->record_text_pos = columns;
        while (!ended && inputSource->record_text_pos < (size_t)target) {
            int c = read_character(inputSource);
            if (c == EOF) break;
            if (c == '\n') {
                inputSource->record_text_pos--;
                ended = true;
            }
        }
    }
    inputSource->pos_in_record = (long)inputSource->record_text_pos;
    *consumed_newline = false;
}

// End the use of the kept record text. The characters that a TL or T left
// unread are the next ones that the following statement reads.
static void release_record_text(InputSource *inputSource)
{
    while (inputSource->record_text_pos < inputSource->record_text_len) {
        inputSource->record_text_len--;
        if (input_ungetc((unsigned char)inputSource->record_text[
                inputSource->record_text_len], inputSource->file) == EOF) break;
    }
    internal_free(inputSource->record_text);
    inputSource->record_text = NULL;
}

static void handle_read_TL(InputSource *inputSource, int width, bool *consumed_newline)
{
    int move_left = (width > 0) ? width : 1;
    if (inputSource->columns_past_end >= move_left) {
        inputSource->columns_past_end -= move_left;
        return;
    }
    move_left -= (int)inputSource->columns_past_end;
    inputSource->columns_past_end = 0;

    if (inputSource->inputMethod == INPUT_STRING) {
        // The newline that ended the record is not a column of it
        size_t start = inputSource->str.record_start;
        size_t column = inputSource->str.pos - start;
        if (*consumed_newline && column > 0) column--;
        inputSource->str.pos = start
            + (column > (size_t)move_left ? column - move_left : 0);
        *consumed_newline = false;
    } else if (inputSource->inputMethod == INPUT_FILE) {
        if (inputSource->file) {
            if (provided_stdin(inputSource->file)) {
                if (stdin_record_pos == stdin_record_length && !*consumed_newline) {
                    int c = input_getc(inputSource->file);
                    if (c == EOF) return;
                    input_ungetc(c, inputSource->file);
                }
                size_t pos = stdin_record_pos;
                if (*consumed_newline && pos) pos--;
                stdin_record_pos = pos > (size_t)move_left ? pos - move_left : 0;
                inputSource->pos_in_record = stdin_record_pos > (size_t)LONG_MAX
                    ? LONG_MAX : (long)stdin_record_pos;
                *consumed_newline = false;
                return;
            }
            // Move within current record, never crossing record boundary
            long new_pos = inputSource->pos_in_record - move_left;
            if (new_pos < 0) new_pos = 0;
            if (inputSource->keep_record_text) {
                tab_in_record_text(inputSource, new_pos, consumed_newline);
                return;
            }
            
            inputSource->pos_in_record = new_pos;
            if (inputSource->record_start_pos >= 0 && fseek(inputSource->file,
                    inputSource->record_start_pos + new_pos,
                    SEEK_SET) == 0) {
                *consumed_newline = false;
            }
        }
    }
}

static void handle_read_T(InputSource *inputSource, int position, bool *consumed_newline)
{
    if (position < 1) position = 1;
    inputSource->columns_past_end = 0;
    
    if (inputSource->inputMethod == INPUT_STRING) {
        long column = position - 1;
        if (column > inputSource->record_length) {
            column = inputSource->record_length;
        }
        inputSource->str.pos = inputSource->str.record_start + (size_t)column;
        *consumed_newline = false;
    } else if (inputSource->inputMethod == INPUT_FILE) {
        if (inputSource->file) {
            if (provided_stdin(inputSource->file)) {
                if (stdin_record_pos == stdin_record_length && !*consumed_newline) {
                    int c = input_getc(inputSource->file);
                    if (c == EOF) return;
                    input_ungetc(c, inputSource->file);
                }
                size_t target = (size_t)(position - 1);
                size_t end = stdin_record_length ? stdin_record_length - 1 : 0;
                stdin_record_pos = target < end ? target : end;
                inputSource->pos_in_record = stdin_record_pos > (size_t)LONG_MAX
                    ? LONG_MAX : (long)stdin_record_pos;
                *consumed_newline = false;
                return;
            }
            // Convert 1-based position to 0-based offset
            long target = position - 1;
            
            // Clamp to record boundaries
            if (target < 0) target = 0;
            if (inputSource->keep_record_text) {
                tab_in_record_text(inputSource, target, consumed_newline);
                return;
            }
            if (target > inputSource->record_length)
                target = inputSource->record_length;
            
            inputSource->pos_in_record = target;
            if (inputSource->record_start_pos >= 0 && fseek(inputSource->file,
                    inputSource->record_start_pos + target,
                    SEEK_SET) == 0) {
                *consumed_newline = false;
            }
        }
    }
}

// Move to the next record. Returns false if there is none.
static bool handle_read_slash(InputSource *inputSource, int32_t *iostat, bool *consumed_newline)
{
    // For direct access files, advance to the next record boundary
    if (inputSource->inputMethod == INPUT_FILE && inputSource->file &&
        inputSource->access_id == 2 && inputSource->record_len > 0) {
        // Calculate the next record boundary from record_start_pos
        long next_record = inputSource->record_start_pos + inputSource->record_len;
        fseek(inputSource->file, next_record, SEEK_SET);
        inputSource->record_start_pos = next_record;
        init_record_state(inputSource);
        *consumed_newline = false;
        return true;
    }

    if (!*consumed_newline) {
        int c = 0;
        do {
            c = read_character(inputSource);
        } while (c != '\n' && c != EOF);
        if (c == EOF) {
            // No record follows the last one
            inputSource->pos_in_record = 0;
            if (iostat) {
                *iostat = input_end_status(
                    inputSource->inputMethod == INPUT_FILE ? inputSource->file : NULL);
            } else {
                fprintf(stderr, "Runtime Error: End of file\n");
                error_exit();
            }
            return false;
        }
    }
    if (inputSource->inputMethod == INPUT_FILE && inputSource->file) {
        inputSource->record_start_pos = record_start_position(inputSource);
        init_record_state(inputSource);
    } else if (inputSource->inputMethod == INPUT_STRING) {
        inputSource->pos_in_record = 0;
        init_record_state(inputSource);
    }
    *consumed_newline = false;
    return true;
}


// Format control continues after the last item (F2018 13.4), so that the
// control edit descriptors that follow it are processed.
typedef struct {
    bool finished;          // no items left at a data edit descriptor or colon
    bool slash_after_items; // a slash edit after the last item began a record
} FormatControl;

// The place in a parenthesized group of the format: the format item that comes
// next, and how many of its repetitions are done.
typedef struct {
    int64_t pos;
    int rep;
} FormatPosition;

// A formatted READ between its begin and its end. The items can be given in
// several steps. A step stops when its items are used up, before the next
// repetition of a format item: whether more items follow decides what an edit
// descriptor does. The next step or the end goes on from there.
typedef struct {
    InputSource input;
    fchar *records;             // copy of the records of an internal array file
    int32_t unit_num;
    int32_t *iostat;
    int32_t *chunk;
    bool advance_no;
    bool pad_no;
    bool is_child;              // inside a defined input procedure
    fchar *fmt;                 // must stay valid until the end of the READ
    char *cleaned_fmt;          // owns `fmt`, or NULL
    int64_t start_pos;          // of the format items after the outer `(`
    int64_t inner_len;          // up to the outer `)`
    int64_t reversion_pos;
    int blank_mode;             // 0 = BN: ignore blanks, 1 = BZ: blanks are zeros
    int scale_factor;
    int decimal_mode;
    bool consumed_newline;
    ArrayReadCont arr_cont;
    FormatControl control;
    FormatPosition *positions;  // one for each level of parentheses
    FormatPosition position_buffer[8];
    bool has_items;
    bool items_ended;           // no step follows
    bool suspended;             // stopped inside the format, for more items
    bool first_cycle;           // the format has not reverted yet
    bool cycle_done;            // stopped at the end of the format
    bool cycle_progress;        // an item was read since the start or reversion
    bool stopped;               // the format has no edit descriptor for an item
} FormattedRead;

static void start_formatted_read(FormattedRead *r,
    int32_t* iostat, int32_t* chunk,
    fchar* advance, int64_t advance_length,
    fchar* fmt, int64_t fmt_len,
    bool blank_zero, bool pad_no, int decimal_mode);
static void read_formatted_items(FormattedRead *r, int32_t no_of_args, va_list *args);
static void finish_formatted_read(FormattedRead *r);

static bool is_pad_no(char* pad, int64_t pad_len)
{
    return pad && pad_len > 0 && fortran_str_eq(pad, pad_len, "no");
}

static void start_string_formatted_read(FormattedRead *r,
    fchar* src_data, int64_t src_len,
    int32_t* iostat, int32_t* chunk,
    fchar* advance, int64_t advance_length,
    fchar* fmt, int64_t fmt_len,
    char* pad, int64_t pad_len)
{
    *r = (FormattedRead){.input = {INPUT_STRING, .str = {src_data, src_len, 0}, .record_length = saturate_to_long(src_len), .single_record = true}, .unit_num = -1};
    // Internal files have no connection, so only a DECIMAL= specifier on the
    // data transfer statement itself can select the decimal edit mode.
    start_formatted_read(r, iostat, chunk, advance, advance_length, fmt, fmt_len,
        false, is_pad_no(pad, pad_len), _lfortran_get_decimal_mode(-1));
}

LFORTRAN_API void _lfortran_string_formatted_read(
    fchar* src_data, int64_t src_len,
    int32_t* iostat, int32_t* chunk,
    fchar* advance, int64_t advance_length,
    fchar* fmt, int64_t fmt_len,
    int32_t no_of_args,
    char* pad, int64_t pad_len,
    ...) {
    FormattedRead r;
    start_string_formatted_read(&r, src_data, src_len, iostat, chunk,
        advance, advance_length, fmt, fmt_len, pad, pad_len);
    va_list args;
    va_start(args, pad_len);
    read_formatted_items(&r, no_of_args, &args);
    va_end(args);
    finish_formatted_read(&r);
}

static void start_string_array_formatted_read(FormattedRead *r,
    fchar* data, int64_t elem_len, int64_t n_elems,
    int32_t* iostat, int32_t* chunk,
    fchar* advance, int64_t advance_length,
    fchar* fmt, int64_t fmt_len,
    char* pad, int64_t pad_len)
{
    // Build a newline-separated buffer from the character array elements.
    // Each element is a fixed-length record; inserting '\n' between them
    // lets existing record-boundary logic (/, format reversion) work as-is.
    int64_t buf_len = n_elems * elem_len + (n_elems - 1);
    fchar* buf = (fchar*)internal_malloc((size_t)buf_len + 1);
    int64_t pos = 0;
    for (int64_t i = 0; i < n_elems; i++) {
        if (i > 0) {
            buf[pos++] = '\n';
        }
        memcpy(buf + pos, data + i * elem_len, (size_t)elem_len);
        pos += elem_len;
    }
    if (buf_len >= 0) buf[buf_len] = '\0';

    *r = (FormattedRead){.input = {INPUT_STRING, .str = {buf, buf_len, 0}, .record_length = saturate_to_long(elem_len)}, .records = buf, .unit_num = -1};
    start_formatted_read(r, iostat, chunk, advance, advance_length, fmt, fmt_len,
        false, is_pad_no(pad, pad_len), _lfortran_get_decimal_mode(-1));
}

LFORTRAN_API void _lfortran_string_array_formatted_read(
    fchar* data, int64_t elem_len, int64_t n_elems,
    int32_t* iostat, int32_t* chunk,
    fchar* advance, int64_t advance_length,
    fchar* fmt, int64_t fmt_len,
    int32_t no_of_args,
    char* pad, int64_t pad_len,
    ...) {
    FormattedRead r;
    start_string_array_formatted_read(&r, data, elem_len, n_elems, iostat, chunk,
        advance, advance_length, fmt, fmt_len, pad, pad_len);
    va_list args;
    va_start(args, pad_len);
    read_formatted_items(&r, no_of_args, &args);
    va_end(args);
    finish_formatted_read(&r);
}

// Type codes for _lfortran_formatted_read:
// 0 = character (followed by ptr, str_len). For scalar strings, `ptr` is `char**`
// (pointer to the data pointer inside a string descriptor).
// 1 = logical(4) (followed by ptr)
// 2 = int32 (followed by ptr)
// 3 = int64 (followed by ptr)
// 4 = float (followed by ptr)
// 5 = double (followed by ptr)
// 8 = wide character (same as character, followed by char kind after str_len)
// 9 = int8, 10 = int16 (followed by ptr)
// 11 = logical(1), 12 = logical(2), 13 = logical(8) (followed by ptr)
// 14 = real(16), 15 = complex(16), 16 = real(10), 17 = complex(10), 18 = int128 (followed by ptr)
// Variadic protocol for _lfortran_formatted_read / _lfortran_string_formatted_read:
// Each read target is introduced by a bool flag `is_descriptor_array` (passed as int32_t):
//
// Scalar (is_descriptor_array == 0):
//     int32_t is_descriptor_array = 0
//     int32_t type_code   (0=char/ptr+len, 1=logical(4), 2=int32, 3=int64, 4=float, 5=double,
//                          6=complex4, 7=complex8, 8=wide char, 9=int8, 10=int16,
//                          11=logical(1), 12=logical(2), 13=logical(8))
//     void*   ptr          (char** + int64_t str_len for type_code 0)
//
// Descriptor array (is_descriptor_array == 1):
//     int32_t is_descriptor_array = 1
//     int32_t elem_type_code  (same codes as above)
//     void*   data_ptr        (i8* / void* to first element)
//     int32_t n_elems         (total number of elements)
//     int32_t rank
//     int32_t* extents        (rank extents; dim 0 varies fastest)
//     int32_t* strides        (rank stride multipliers in elements)
//     int64_t elem_len        (character only)
//     int32_t char_kind       (wide character only)
//
// Target list (is_descriptor_array == 2), the items of an implied-do loop:
//     int32_t is_descriptor_array = 2
//     ReadTargetList* list    (NULL if empty; see _lfortran_read_target_list_push)
// Returns false if the unit cannot be read, with `iostat` set.
static bool start_unit_formatted_read(FormattedRead *r,
    int32_t unit_num, int32_t* iostat, int32_t* chunk,
    fchar* advance, int64_t advance_length,
    fchar* fmt, int64_t fmt_len,
    char* pad, int64_t pad_len)
{
    InputSource inputSource = {};
    bool unit_file_bin = false, blank_zero = false;
    int pad_mode;
    inputSource.access_id = 0;
    inputSource.record_len = 0;
    inputSource.encoding_mode = 0;

    if (unit_num != -1) {
        int access_id = 0;
        int32_t unit_recl = 0;
        bool read_access = true;
        int encoding_mode = 0;
        inputSource.inputMethod = INPUT_FILE;
        inputSource.file = get_file_pointer_from_unit(unit_num, &unit_file_bin,
            &access_id, &read_access, NULL, NULL, &blank_zero, &unit_recl, NULL, NULL, &encoding_mode, NULL, &pad_mode);
        inputSource.access_id = access_id;
        inputSource.record_len = unit_recl;
        inputSource.encoding_mode = encoding_mode;
        if (!inputSource.file) {
            if (iostat) { *iostat = 1; return false; }
            printf("No file found with given unit\n");
            error_exit();
        }
        inputSource.rereadable = !provided_stdin(inputSource.file)
            && find_unit(unit_num)->rereadable;
        if (!read_access) {
            if (iostat) { *iostat = 5007; return false; }
            fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
            error_exit();
        }
    } else {
        // External formatted reads from stdin must not depend on stdio
        // buffering: on some targets (see use_stdin_char_mode) a buffered
        // read swallows the record-terminating newline.
        use_stdin_char_mode();
        inputSource.inputMethod = INPUT_FILE;
        inputSource.file = stdin;
        inputSource.rereadable = stdin_is_rereadable();
    }

    bool pad_no = false;
    if (pad && pad_len > 0) {
        if (fortran_str_eq(pad, pad_len, "no")) {
            pad_no = true;
        }
    } else if (unit_num != -1) {
        int unit_pad_mode = 1;
        if (pad_mode == 0) {
            pad_no = true;
        }
    }

    int decimal_mode = 0;
    bool is_child = false;
    if (unit_num != -1) {
        decimal_mode = _lfortran_get_decimal_mode(unit_num);
        struct UNIT_FILE *uf = find_unit(unit_num);
        is_child = uf && uf->lf_child_io_mode > 0;
    }
    
    *r = (FormattedRead){.input = inputSource, .unit_num = unit_num,
        .is_child = is_child};
    start_formatted_read(r, iostat, chunk, is_child ? (fchar*)"no" : advance,
        is_child ? 2 : advance_length, fmt, fmt_len,
        blank_zero, pad_no, decimal_mode);
    return true;
}

LFORTRAN_API void _lfortran_formatted_read(
    int32_t unit_num, int32_t* iostat, int32_t* chunk,
    fchar* advance, int64_t advance_length,
    fchar* fmt, int64_t fmt_len,
    int32_t no_of_args,
    char* pad, int64_t pad_len,
    ...)
{
    FormattedRead r;
    if (!start_unit_formatted_read(&r, unit_num, iostat, chunk,
            advance, advance_length, fmt, fmt_len, pad, pad_len)) {
        return;
    }
    va_list args;
    va_start(args, pad_len);
    read_formatted_items(&r, no_of_args, &args);
    va_end(args);
    finish_formatted_read(&r);
}

// A formatted READ in steps, which gives the same result as one call with all
// the items. The begin functions return the state for the others, or NULL if
// the unit cannot be read. After an error a step does nothing.
LFORTRAN_API void* _lfortran_formatted_read_begin(
    int32_t unit_num, int32_t* iostat, int32_t* chunk,
    fchar* advance, int64_t advance_length,
    fchar* fmt, int64_t fmt_len,
    char* pad, int64_t pad_len)
{
    FormattedRead *r = (FormattedRead*)internal_malloc(sizeof(FormattedRead));
    if (!start_unit_formatted_read(r, unit_num, iostat, chunk,
            advance, advance_length, fmt, fmt_len, pad, pad_len)) {
        internal_free(r);
        return NULL;
    }
    return r;
}

LFORTRAN_API void* _lfortran_string_formatted_read_begin(
    fchar* src_data, int64_t src_len,
    int32_t* iostat, int32_t* chunk,
    fchar* advance, int64_t advance_length,
    fchar* fmt, int64_t fmt_len,
    char* pad, int64_t pad_len)
{
    FormattedRead *r = (FormattedRead*)internal_malloc(sizeof(FormattedRead));
    start_string_formatted_read(r, src_data, src_len, iostat, chunk,
        advance, advance_length, fmt, fmt_len, pad, pad_len);
    return r;
}

LFORTRAN_API void* _lfortran_string_array_formatted_read_begin(
    fchar* data, int64_t elem_len, int64_t n_elems,
    int32_t* iostat, int32_t* chunk,
    fchar* advance, int64_t advance_length,
    fchar* fmt, int64_t fmt_len,
    char* pad, int64_t pad_len)
{
    FormattedRead *r = (FormattedRead*)internal_malloc(sizeof(FormattedRead));
    start_string_array_formatted_read(r, data, elem_len, n_elems, iostat, chunk,
        advance, advance_length, fmt, fmt_len, pad, pad_len);
    return r;
}

// The items are given as in _lfortran_formatted_read.
LFORTRAN_API void _lfortran_formatted_read_items(void* state, int32_t no_of_args, ...)
{
    if (state == NULL) return;
    va_list args;
    va_start(args, no_of_args);
    read_formatted_items((FormattedRead*)state, no_of_args, &args);
    va_end(args);
}

LFORTRAN_API void _lfortran_formatted_read_end(void* state)
{
    if (state == NULL) return;
    finish_formatted_read((FormattedRead*)state);
    internal_free(state);
}

// Whether the input list has items left. Empty targets (a zero-size array or
// an empty implied-do list) are no items: the ones that come next are skipped.
static bool read_items_left(va_list *args, int32_t no_of_args, int *arg_idx,
    const ArrayReadCont *arr_cont)
{
    while (!arr_cont->active && arr_cont->list == NULL && *arg_idx < no_of_args &&
            skip_empty_descriptor_read_target(args, no_of_args, arg_idx)) {
    }
    return *arg_idx < no_of_args || arr_cont->active;
}

// Process a slash edit after the last item. Returns false at end of file.
static bool handle_read_slash_after_items(InputSource *inputSource,
    int32_t *iostat, bool *consumed_newline, FormatControl *control)
{
    if (inputSource->single_record) {
        // The only record of the internal file ends the READ
        control->finished = true;
        return true;
    }
    bool in_record = in_unterminated_record(inputSource);
    int32_t status = 0;
    handle_read_slash(inputSource, &status, consumed_newline);
    if (in_record && status == -1) {
        // The slash ends that record. The next one does not exist, which is an
        // end of file only if it is read.
        inputSource->record_start_pos = record_start_position(inputSource);
        init_record_state(inputSource);
    } else if (status != 0) {
        if (!iostat) {
            fprintf(stderr, "Runtime Error: End of file\n");
            error_exit();
        }
        *iostat = status;
        return false;
    }
    control->slash_after_items = true;
    return true;
}

// Process the group `fmt` of format items at the parenthesis level `level`.
static void process_fmt_items_read(FormattedRead *r, int level,
    fchar* fmt, int64_t fmt_len,
    int32_t no_of_args, va_list *args, int *arg_idx)
{
    InputSource *inputSource = &r->input;
    int32_t *iostat = r->iostat, *chunk = r->chunk;
    const bool advance_no = r->advance_no, pad_no = r->pad_no;
    int *blank_mode = &r->blank_mode, *scale_factor = &r->scale_factor;
    int *decimal_mode = &r->decimal_mode;
    bool *consumed_newline = &r->consumed_newline;
    ArrayReadCont *arr_cont = &r->arr_cont;
    FormatControl *control = &r->control;
    // Go on where the last step stopped, else at the start
    FormatPosition *position = &r->positions[level];
    int64_t fmt_pos = position->pos;
    int first_rep = position->rep;
    *position = (FormatPosition){0};
    r->suspended = false;

    while (fmt_pos < fmt_len) {
        while (fmt_pos < fmt_len && (fmt[fmt_pos] == ' ' || fmt[fmt_pos] == ',')) {
            fmt_pos++;
        }
        if (fmt_pos >= fmt_len || fmt[fmt_pos] == ')') break;
        const int64_t item_pos = fmt_pos;
        const int start_rep = first_rep;
        first_rep = 0;
        if (fmt[fmt_pos] == '"' || fmt[fmt_pos] == '\'') {
            // The characters of a string are no edit descriptors
            const char quote = fmt[fmt_pos++];
            while (fmt_pos < fmt_len && fmt[fmt_pos] != quote) fmt_pos++;
            fmt_pos++;
            continue;
        }
        bool is_unlimited = false;
        if (fmt_pos < fmt_len && fmt[fmt_pos] == '*'){
            is_unlimited = true;
            fmt_pos++;  // add '*'
        }

        int repeat_count = 0;
        bool has_repeat_count = false;
        while (fmt_pos < fmt_len && isdigit((unsigned char)fmt[fmt_pos])) {
            has_repeat_count = true;
            repeat_count = repeat_count * 10 + (fmt[fmt_pos] - '0');
            fmt_pos++;
        }
        if (!has_repeat_count) repeat_count = 1;
        if (fmt_pos < fmt_len && fmt[fmt_pos] == '(') {
            // Parenthesized group: N(...) or *(...)
            int64_t group_start = fmt_pos + 1; // position after '('
            // Find matching ')'
            int paren_depth = 1;
            int64_t pos = fmt_pos + 1;
            while (pos < fmt_len && paren_depth > 0) {
                if (fmt[pos] == '(') paren_depth++;
                else if (fmt[pos] == ')') paren_depth--;
                pos++;
            }
            int64_t group_end = pos - 1; // position of matching ')'
            int64_t group_len = group_end - group_start;
            fmt_pos = pos; // advance past ')'
            if (is_unlimited) {
                // Repeat group for all remaining args in one record — no newline advance
                bool items_left;
                bool resumed = start_rep > 0;
                do {
                    items_left = resumed ||
                        read_items_left(args, no_of_args, arg_idx, arr_cont);
                    if (!items_left && !r->items_ended) {
                        *position = (FormatPosition){item_pos, 0};
                        r->suspended = true;
                        return;
                    }
                    resumed = false;
                    process_fmt_items_read(r, level + 1, fmt + group_start,
                        group_len, no_of_args, args, arg_idx);
                    if (iostat && *iostat != 0) return;
                    if (control->finished) return;
                    if (r->suspended) {
                        *position = (FormatPosition){item_pos, 1};
                        return;
                    }
                } while (items_left);
            } else {
                for (int rep = start_rep; rep < repeat_count; rep++) {
                    process_fmt_items_read(r, level + 1, fmt + group_start,
                        group_len, no_of_args, args, arg_idx);
                    if (iostat && *iostat != 0) return;
                    if (control->finished) return;
                    if (r->suspended) {
                        *position = (FormatPosition){item_pos, rep};
                        return;
                    }
                }
            }
            continue;
        }
        bool negative_scale_factor = false;
        if (fmt_pos < fmt_len && (fmt[fmt_pos] == '-' || fmt[fmt_pos] == '+')) {
            negative_scale_factor = (fmt[fmt_pos] == '-');
            fmt_pos++;
            repeat_count = 0;
            bool has_signed_repeat_count = false;
            while (fmt_pos < fmt_len && isdigit((unsigned char)fmt[fmt_pos])) {
                has_signed_repeat_count = true;
                repeat_count = repeat_count * 10 + (fmt[fmt_pos] - '0');
                fmt_pos++;
            }
            if (!has_signed_repeat_count) repeat_count = 1;
        }
        if (fmt_pos >= fmt_len) break;
        char spec = toupper(fmt[fmt_pos++]);
        if (spec == 'P') {
            *scale_factor = repeat_count;
            if (negative_scale_factor) *scale_factor = -(*scale_factor);
            continue;
        }
        
        // The sign modes S, SS, SP have no effect in input. The rounding modes
        // RU, RD, RN, RZ, RC, RP are accepted and ignored.
        if (spec == 'S' || spec == 'R') {
            const char *second = spec == 'S' ? "SP" : "UDNZCP";
            if (fmt_pos < fmt_len && fmt[fmt_pos] != '\0' &&
                    strchr(second, toupper(fmt[fmt_pos]))) {
                fmt_pos++;
            }
            continue;
        }

        // DC / DP switch the decimal edit mode from this point in the format
        // item sequence until the end of the transfer.
        if (spec == 'D' && fmt_pos < fmt_len) {
            char next = toupper(fmt[fmt_pos]);
            if (next == 'C' || next == 'P') {
                *decimal_mode = (next == 'C') ? 1 : 0;
                fmt_pos++;
                continue;
            }
        }

        if (spec == 'L') {
            int next_pos = fmt_pos;
            while (next_pos < fmt_len && fmt[next_pos] == ' ') next_pos++;
            if (next_pos < fmt_len && toupper(fmt[next_pos]) == 'Z') {
                next_pos++;
                while (next_pos < fmt_len && fmt[next_pos] == ' ') next_pos++;
                if (next_pos < fmt_len &&
                        (toupper(fmt[next_pos]) == 'P' || toupper(fmt[next_pos]) == 'S')) {
                    next_pos++;
                }
                fmt_pos = next_pos;
                continue;
            }
        }

        // Handle ES, EN format descriptors (treat same as E for read)
        if (spec == 'E' && fmt_pos < fmt_len) {
            char next = toupper(fmt[fmt_pos]);
            if (next == 'S' || next == 'N') {
                fmt_pos++;
            }
        }

        bool is_tab_descriptor = false;
        char tab_type = ' ';
        if (spec == 'T' && fmt_pos < fmt_len) {
            char next = toupper(fmt[fmt_pos]);
            if (next == 'R' || next == 'L') {
                tab_type = next;
                fmt_pos++;
                is_tab_descriptor = true;
            }
        }
        
        // A number after a descriptor without a width belongs to the next one
        int width = 0;
        if (spec != '/' && spec != ':' && spec != 'X') {
            while (fmt_pos < fmt_len && isdigit((unsigned char)fmt[fmt_pos])) {
                width = width * 10 + (fmt[fmt_pos] - '0');
                fmt_pos++;
            }
        }
        // For real descriptors, parse the decimal specifier (.d and optional
        // exponent Ee/En) once per descriptor — not once per repeat — so that
        // e.g. `2F5.2` applies decimals=2 to both items read in the rep loop.
        int decimal_places = 0;
        if (spec == 'F' || spec == 'E' || spec == 'D' || spec == 'G') {
            decimal_places = parse_decimals(fmt, fmt_len, &fmt_pos);
        }
        bool is_data_descriptor = (spec == 'A' || spec == 'L' || spec == 'I' ||
            spec == 'O' || spec == 'Z' || spec == 'F' || spec == 'E' ||
            spec == 'D' || spec == 'G' || (spec == 'B' && width > 0));
        // An extension of GFortran for sequential and stream files, which old
        // input files use: a comma ends a numeric or logical field.
        inputSource->comma_ends_field = is_data_descriptor && spec != 'A'
            && *decimal_mode != 1 && inputSource->inputMethod == INPUT_FILE
            && inputSource->access_id != 2;
        for (int rep = start_rep; rep < repeat_count; rep++)  {
            const bool items_left = read_items_left(args, no_of_args, arg_idx, arr_cont);
            if (!items_left && !r->items_ended) {
                *position = (FormatPosition){item_pos, rep};
                r->suspended = true;
                return;
            }
            if (is_data_descriptor) {
                if (!items_left) {
                    control->finished = true;
                    return;
                }
                start_read_target_list(args, no_of_args, arg_idx, arr_cont);
            } else if ((spec == 'T' || spec == 'X') && !advance_no && !items_left) {
                // The position in the record does not matter anymore
                break;
            }
            switch (spec) {
            case 'B':
                // Bw: binary integer descriptor on read; otherwise BN/BZ blank mode
                if (width > 0) {
                    if (!handle_read_BOZ(inputSource, args, width, advance_no,
                            iostat, chunk, consumed_newline, pad_no, arg_idx,
                            *blank_mode, 2, arr_cont)) {
                        return;
                    }
                    break;
                }
                if (fmt_pos < fmt_len) {
                    char next = toupper(fmt[fmt_pos]);
                    if (next == 'N') {
                        *blank_mode = 0;  // BN: blank null
                        fmt_pos++;
                    } else if (next == 'Z') {
                        *blank_mode = 1;  // BZ: blank zero
                        fmt_pos++;
                    }
                }
                break;
            case 'O':
                if (!handle_read_BOZ(inputSource, args, width, advance_no,
                        iostat, chunk, consumed_newline, pad_no, arg_idx,
                        *blank_mode, 8, arr_cont)) {
                    return;
                }
                break;
            case 'Z':
                if (!handle_read_BOZ(inputSource, args, width, advance_no,
                        iostat, chunk, consumed_newline, pad_no, arg_idx,
                        *blank_mode, 16, arr_cont)) {
                    return;
                }
                break;
            case 'T':
                if (is_tab_descriptor) {
                    if (tab_type == 'R') {
                        handle_read_X(inputSource, width, iostat,
                            consumed_newline);
                    } else if (tab_type == 'L') {
                        handle_read_TL(inputSource, width, consumed_newline);
                    }
                } else {
                    handle_read_T(inputSource, width, consumed_newline);
                }
                break;
            case 'A':
                if (!handle_read_A(inputSource, args, width, advance_no,
                        iostat, chunk, consumed_newline, pad_no, arg_idx,
                        arr_cont)) {
                    return;
                }
                break;
            case 'L':
                if (!handle_read_L(inputSource, args, width, advance_no,
                        iostat, chunk, consumed_newline, pad_no, arg_idx,
                        arr_cont)) {
                    return;
                }
                break;
            case 'I':
                if (!handle_read_I(inputSource, args, width, advance_no,
                        iostat, chunk, consumed_newline, pad_no, arg_idx, *blank_mode,
                        arr_cont)) {
                    return;
                }
                break;
            case 'F':
            case 'E':
            case 'D':
            case 'G':
                if (!handle_read_real(inputSource, args, width, advance_no,
                        iostat, chunk,
                        consumed_newline, pad_no, arg_idx, *blank_mode, *scale_factor, *decimal_mode,
                        arr_cont, decimal_places)) {
                    return;
                }
                break;
            case 'X':
                handle_read_X(inputSource, width, iostat,
                    consumed_newline);
                break;
            case '/':
                if (items_left) {
                    if (!handle_read_slash(inputSource, iostat, consumed_newline)) return;
                } else if (!handle_read_slash_after_items(inputSource, iostat,
                        consumed_newline, control)) {
                    return;
                }
                break;
            case ':':
                control->finished = !items_left;
                break;
            default:
                break;
            }

            if (control->finished) return;
            if (iostat && *iostat != 0) return;
        }
    }
}

// Start the READ `r`, of which only the file is set. No format item is
// processed yet.
static void start_formatted_read(FormattedRead *r,
    int32_t* iostat, int32_t* chunk,
    fchar* advance, int64_t advance_length,
    fchar* fmt, int64_t fmt_len,
    bool blank_zero, bool pad_no, int decimal_mode)
{
    InputSource *inputSource = &r->input;
    if (inputSource->inputMethod == INPUT_FILE && inputSource->file) {
        inputSource->record_start_pos = record_start_position(inputSource);
        init_record_state(inputSource);
        inputSource->keep_record_text = inputSource->record_start_pos < 0
            && !provided_stdin(inputSource->file) && fmt_len > 0
            && (memchr(fmt, 'T', (size_t)fmt_len) || memchr(fmt, 't', (size_t)fmt_len));
    }
    if (chunk) *chunk = 0;
    if (iostat) *iostat = 0;
    r->iostat = iostat;
    r->chunk = chunk;
    r->advance_no = _lfortran_is_streql_NCS((char*)advance, advance_length, "no", 2);

    // Blanks are not significant in a format, so `F  18.0` is `F18.0`.
    if (fmt_len > 0 && memchr(fmt, ' ', (size_t)fmt_len)) {
        int cleaned_len = 0;
        r->cleaned_fmt = remove_spaces_except_quotes(fmt, fmt_len, &cleaned_len);
        fmt = (fchar*)r->cleaned_fmt;
        fmt_len = cleaned_len;
    }

    int64_t start_pos = 0;
    if (fmt_len > 0 && fmt[0] == '(') start_pos = 1;

    // Strip outer parentheses: find matching ')' for the opening '('
    int64_t inner_len = fmt_len - start_pos;
    if (start_pos == 1) {
        // Find the matching ')' to exclude it from inner_len
        int paren_depth = 1;
        int64_t pos = start_pos;
        while (pos < fmt_len && paren_depth > 0) {
            if (fmt[pos] == '(') paren_depth++;
            else if (fmt[pos] == ')') paren_depth--;
            if (paren_depth > 0) pos++;
        }
        inner_len = pos - start_pos;
    }
    int64_t reversion_pos = start_pos;
    // For format reversion, use the rightmost top-level parenthesized group.
    // This avoids landing on nested groups like `2(E10.3)` inside `(2(E10.3))`,
    // which would leave an unmatched `)` and skip trailing descriptors.
    int paren_depth = 0;
    int max_depth = 0;
    for (int64_t i = start_pos; i < start_pos + inner_len; i++) {
        if (fmt[i] == '(') {
            if (paren_depth == 0) {
                int64_t rp = i;
                while (rp > start_pos && isdigit((unsigned char)fmt[rp - 1])) {
                    rp--;
                }
                reversion_pos = rp;
            }
            paren_depth++;
            if (paren_depth > max_depth) max_depth = paren_depth;
        } else if (fmt[i] == ')' && paren_depth > 0) {
            paren_depth--;
        }
    }
    r->fmt = fmt;
    r->start_pos = start_pos;
    r->inner_len = inner_len;
    r->reversion_pos = reversion_pos;
    r->blank_mode = blank_zero ? 1 : 0;
    r->pad_no = pad_no;
    r->decimal_mode = decimal_mode;
    r->first_cycle = true;
    r->positions = r->position_buffer;
    size_t n_levels = (size_t)max_depth + 1;
    if (n_levels > sizeof(r->position_buffer)/sizeof(r->position_buffer[0])) {
        r->positions = (FormatPosition*)internal_malloc(n_levels * sizeof(FormatPosition));
        memset(r->positions, 0, n_levels * sizeof(FormatPosition));
    }
}

// Process the format until the items are used up, or to its end if no more
// items follow.
static void process_format_read(FormattedRead *r, int32_t no_of_args, va_list *args,
    int *arg_idx)
{
    InputSource *inputSource = &r->input;
    int32_t *iostat = r->iostat;
    ArrayReadCont *arr_cont = &r->arr_cont;

    while (!r->stopped && (!iostat || *iostat == 0)) {
        int args_before = *arg_idx;
        bool cont_before = arr_cont->active;
        int32_t cont_idx_before = arr_cont->current_idx;
        bool cont_imag_before = arr_cont->reading_imag;
        ReadTargetList* list_before = arr_cont->list;
        int64_t list_pos_before = arr_cont->list_pos;
        fchar *cycle_fmt;
        int64_t cycle_len;
        if (r->first_cycle) {
            cycle_fmt = r->fmt + r->start_pos;
            cycle_len = r->inner_len;
        } else {
            cycle_fmt = r->fmt + r->reversion_pos;
            cycle_len = r->start_pos + r->inner_len - r->reversion_pos;
        }
        if (!r->cycle_done) {
            process_fmt_items_read(r, 0, cycle_fmt, cycle_len, no_of_args, args, arg_idx);
        }
        r->cycle_progress = r->cycle_progress || (*arg_idx > args_before) ||
            arr_cont->list != list_before || arr_cont->list_pos != list_pos_before ||
            (cont_before && (arr_cont->current_idx != cont_idx_before ||
                arr_cont->reading_imag != cont_imag_before || !arr_cont->active));
        if (r->suspended) return;
        // If the input list is exhausted, the format must not revert to a
        // new record.
        bool items_left = read_items_left(args, no_of_args, arg_idx, arr_cont);
        if (!items_left && !r->items_ended) {
            r->cycle_done = true;
            return;
        }
        if (r->cycle_progress && items_left && (!iostat || *iostat == 0)) {
            if (!r->consumed_newline) {
                int c = 0;
                do {
                    c = read_character(inputSource);
                } while (c != '\n' && c != EOF);
                if (c == EOF) {
                    if (iostat) {
                        *iostat = input_end_status(inputSource->inputMethod == INPUT_FILE
                            ? inputSource->file : NULL);
                    } else {
                        fprintf(stderr, "Runtime Error: End of file\n");
                        error_exit();
                    }
                    break;
                }
            }
            if (inputSource->inputMethod == INPUT_FILE && inputSource->file) {
                inputSource->record_start_pos = record_start_position(inputSource);
                init_record_state(inputSource);
            } else if (inputSource->inputMethod == INPUT_STRING) {
                inputSource->pos_in_record = 0;
                init_record_state(inputSource);
            }
            r->first_cycle = false;
            r->cycle_done = false;
            r->cycle_progress = false;
            r->consumed_newline = false;
        } else {
            r->stopped = true;
        }
    }
}

static void read_formatted_items(FormattedRead *r, int32_t no_of_args, va_list *args)
{
    int arg_idx = 0;
    if (!read_items_left(args, no_of_args, &arg_idx, &r->arr_cont)) return;
    r->has_items = true;
    process_format_read(r, no_of_args, args, &arg_idx);
}

static void finish_formatted_read(FormattedRead *r)
{
    InputSource *inputSource = &r->input;
    int32_t *iostat = r->iostat;
    int arg_idx = 0;
    r->items_ended = true;
    process_format_read(r, 0, NULL, &arg_idx);

    // An error ends the READ after the record in which it occurred, also
    // with ADVANCE='NO'. The next READ of a direct access file has a REC=.
    bool failed = iostat && *iostat > 0;
    if (!r->consumed_newline && (failed ? inputSource->access_id != 2
            : (!r->advance_no && (!iostat || *iostat == 0)))) {
        int c = 0;
        bool read_any = false;
        do {
            c = read_character(inputSource);
            read_any = read_any || (c != EOF);
        } while (c != '\n' && c != EOF);
        if (c == '\n') r->consumed_newline = true;
        // A slash edit in a direct access file only selects the next record
        bool needs_record = inputSource->access_id == 2
            ? !r->has_items && !r->control.slash_after_items
            : !r->has_items || r->control.slash_after_items;
        if (c == EOF && !read_any && !failed && needs_record) {
            if (iostat) {
                *iostat = input_end_status(inputSource->inputMethod == INPUT_FILE
                    ? inputSource->file : NULL);
            } else {
                fprintf(stderr, "Runtime Error: End of file\n");
                error_exit();
            }
        }
    }
    if (inputSource->keep_record_text) release_record_text(inputSource);
    internal_free(r->cleaned_fmt);
    internal_free(r->records);
    if (r->positions != r->position_buffer) internal_free(r->positions);
    struct UNIT_FILE *uf = r->unit_num != -1 ? find_unit(r->unit_num) : NULL;
    if (uf && r->is_child) uf->lf_child_consumed_newline = r->consumed_newline;
    if (uf && inputSource->access_id == 0 && iostat && *iostat == -1) {
        uf->after_endfile = true;
    }
}

LFORTRAN_API void _lfortran_empty_read(int32_t unit_num, int32_t* iostat, int32_t no_values) {
    if (iostat) *iostat = 0;
    if (unit_num == -1 || unit_num == -2) {
        // The values of a repeat that the statement did not take are not
        // transferred to the next one.
        list_dir_state_reset(&stdin_list_dir_state);
        // Standard input. Finish the current record. A list-directed read
        // stops at the record terminator and leaves it in the stream, so
        // without this advance the next format-directed read would see the
        // leftover terminator and treat it as a complete, empty record.
        int c = 0;
        bool read_any = false;
        do {
            c = read_any ? input_getc(stdin) : input_getc_record(stdin);
            read_any = read_any || (c != EOF);
        } while (c != '\n' && c != EOF);
        // Hitting end of file while advancing only ends the statement when
        // it transferred no values; otherwise the values already read are
        // what the statement returns.
        if (c == EOF && !read_any && no_values && iostat) {
            *iostat = input_end_status(stdin);
        }
        return;
    }

    bool unit_file_bin;
    int access_id;
    bool read_access = true;
    FILE* fp = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (!fp) {
        fprintf(stderr, "No file found with given unit\n");
        error_exit();
    }
    if (!read_access) {
        if (iostat) { *iostat = 5007; return; }
        fprintf(stderr, "Runtime Error: Read access not permitted for unit %d.\n", unit_num);
        error_exit();
    }

    if (!unit_file_bin) {
        // The values of a repeat that the statement did not take are not
        // transferred to the next one.
        struct UNIT_FILE *uf = find_unit(unit_num);
        list_dir_state_reset(uf);
        if (uf && uf->lf_child_io_mode > 0) {
            // Child READ inside a defined READ(formatted) procedure must not
            // advance past the parent's current record.
            return;
        }
        int c = input_getc_record(fp);
        bool read_any = (c != EOF);
        while (c != '\n' && c != EOF) {
            c = input_getc(fp);
        }

        if (input_error(fp)) {
            if (iostat) *iostat = 1;
        } else if (c == EOF && !read_any && no_values) {
            if (access_id == 0 && uf) uf->after_endfile = true;
            if (iostat) *iostat = -1;
        }
    } else if (access_id == 0) {
        struct UNIT_FILE *uf = find_unit(unit_num);
        if (uf && uf->lf_child_io_mode > 0) {
            // Child READ inside a defined READ(unformatted) procedure reads
            // sequentially from the parent's current record and must not
            // advance to the next record.
            return;
        }
        // A READ statement that transferred no value, as `read(10)` or
        // `read(10) (a(i), i=1,0)`, has not begun its record yet.
        int rc = seq_unf_begin_record(unit_num, fp);
        if (rc != 0) {
            if (iostat) { *iostat = rc; return; }
            fprintf(stderr, "Error reading record marker in empty read.\n");
            error_exit();
        }
        if (uf && uf->seq_unf_in_record) {
            // Without IOSTAT=, a READ that leaves values of the record behind,
            // or has no items, does not depend on how the record ends.
            bool whole_record_read = uf->seq_unf_pending == 0 && !no_values;
            bool ignore_bad_end = !iostat && !whole_record_read;
            if (uf->seq_unf_pending > 0) {
                if (fseek(fp, (long)uf->seq_unf_pending, SEEK_CUR) != 0) {
                    seq_unf_state_reset(uf);
                    if (iostat) { *iostat = 1; return; }
                    if (ignore_bad_end) return;
                    fprintf(stderr, "Error skipping remaining record data in file.\n");
                    error_exit();
                }
            }
            int32_t end_marker = 0;
            if (unf_fread(&end_marker, sizeof(int32_t), 1, fp, unit_num) != 1) {
                seq_unf_state_reset(uf);
                if (iostat) {
                    // All the values were read, so this is not an end of file.
                    *iostat = !whole_record_read && input_eof(fp) ? -1 : 1;
                    return;
                }
                if (ignore_bad_end) return;
                fprintf(stderr, "Error reading trailing record marker from file.\n");
                error_exit();
            }
            if (end_marker != uf->seq_unf_record_len) {
                seq_unf_state_reset(uf);
                if (iostat) { *iostat = 1; return; }
                if (ignore_bad_end) return;
                fprintf(stderr, "Error: Mismatched record markers while finalizing read.\n");
                error_exit();
            }
            seq_unf_state_reset(uf);
        }
    }
}

// Finish the record of a list-directed or unformatted READ in which an error
// occurred, so that the next READ starts after it. An error can also be that
// the unit cannot be read at all; it has no record to finish then.
LFORTRAN_API void _lfortran_finish_failed_read(int32_t unit_num) {
    if (unit_num != -1) {
        bool read_access = true;
        FILE* fp = get_file_pointer_from_unit(unit_num, NULL, NULL, &read_access, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
        if (!fp || !read_access) return;
    }
    bool unit_file_bin = false;
    if (get_file_pointer_from_unit(unit_num, &unit_file_bin, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL)
            && unit_file_bin && !find_unit(unit_num)->seq_unf_in_record) {
        // The READ failed before it began a record, so there is none to
        // finish, and _lfortran_empty_read would skip the next one.
        return;
    }
    int32_t ignored_iostat = 0;
    _lfortran_empty_read(unit_num, &ignored_iostat, 0);
}

LFORTRAN_API void _lfortran_dtio_formatted_read_begin(int32_t* unit) {
    int32_t unit_num = *unit;
    _lfortran_init_standard_units();
    struct UNIT_FILE *uf = find_unit(unit_num);
    if (uf && uf->lf_child_io_mode == 0) {
        uf->lf_child_consumed_newline = false;
    }
    _lfortran_set_child_io(unit_num, 1);
}

LFORTRAN_API void _lfortran_dtio_formatted_read_end(
        int32_t* unit, int32_t* advance_no) {
    int32_t unit_num = *unit;
    _lfortran_set_child_io(unit_num, 0);
    struct UNIT_FILE *uf = find_unit(unit_num);
    if (uf && uf->lf_child_io_mode == 0) {
        bool consumed = uf->lf_child_consumed_newline;
        uf->lf_child_consumed_newline = false;
        if (*advance_no == 0 && !consumed) {
            int32_t ignored_iostat = 0;
            _lfortran_empty_read(unit_num, &ignored_iostat, 0);
        }
    }
}

LFORTRAN_API void _lfortran_dtio_unformatted_read_begin(int32_t* unit) {
    _lfortran_set_child_io(*unit, 1);
}

LFORTRAN_API void _lfortran_dtio_unformatted_read_end(
        int32_t* unit, int32_t* iostat, int32_t* has_iostat) {
    int32_t unit_num = *unit;
    _lfortran_set_child_io(unit_num, 0);
    if (*iostat == 0) {
        _lfortran_empty_read(unit_num, (*has_iostat != 0) ? iostat : NULL, 0);
    } else {
        int32_t discard_iostat = 0;
        _lfortran_empty_read(unit_num, &discard_iostat, 0);
    }
}

LFORTRAN_API void _lfortran_dtio_unformatted_write_begin(int32_t* unit) {
    _lfortran_set_child_io(*unit, 1);
}

LFORTRAN_API void _lfortran_dtio_unformatted_write_end(
        int32_t* unit, int32_t* iostat) {
    int32_t unit_num = *unit;
    _lfortran_set_child_io(unit_num, 0);
    if (*iostat == 0) {
        _lfortran_file_write_newline(unit_num);
    } else {
        struct UNIT_FILE *uf = find_unit(unit_num);
        if (uf && uf->lf_child_io_mode == 0) {
            unf_write_pending_free(uf);
        }
    }
}

// Finish the record after the items of an advancing formatted READ.
// Unlike _lfortran_formatted_read with no arguments, a record that was
// already consumed and has no newline is not end of file. `no_values`
// is 1 only when this statement transferred nothing. ADVANCE='NO' does
// not move to the next record.
LFORTRAN_API void _lfortran_formatted_finish_record(int32_t unit_num,
        int32_t* iostat, fchar* advance, int64_t advance_length,
        int32_t no_values)
{
    if (_lfortran_is_streql_NCS((char*)advance, advance_length, "no", 2)) {
        return;
    }
    int32_t local_status = 0;
    int32_t* status = iostat ? iostat : &local_status;
    _lfortran_empty_read(unit_num, status, no_values);
    if (!iostat && no_values && *status != 0) {
        fprintf(stderr, "Runtime Error: End of file\n");
        error_exit();
    }
}

LFORTRAN_API void _lfortran_set_read_iomsg(int32_t iostat, char* iomsg, int64_t iomsg_len) {
    if (iomsg == NULL || iomsg_len <= 0 || iostat == 0) return;

    const char* msg;
    if (iostat > 0) {
        if (iostat == 5016) {
            msg = "Record shorter than required under PAD=NO";
        } else if (iostat == LFORTRAN_IOSTAT_NO_RECORD) {
            msg = "Non-existing record number";
        } else {
            msg = "Invalid input in READ statement";
        }
    } else if (iostat == -1) {
        msg = "End of file reached in READ statement";
    } else if (iostat == -2) {
        msg = "End of record reached in READ statement";
    } else {
        msg = "End of file reached in READ statement";
    }

    int64_t msg_len = (int64_t)strlen(msg);
    if (msg_len > iomsg_len) msg_len = iomsg_len;
    memcpy(iomsg, msg, (size_t)msg_len);
    pad_with_spaces(iomsg, msg_len, iomsg_len);
}

LFORTRAN_API void _lfortran_file_seek(int32_t unit_num, int64_t pos, int32_t* iostat, char* iomsg, int64_t iomsg_len) {
    if (iostat) *iostat = 0;
    if (unit_num == -1) {
        // Cannot seek on stdin: it is not connected for stream access.
        if (iomsg != NULL && iomsg_len > 0) {
            char *msg = "POS= is allowed only for a unit connected for stream access";
            _lfortran_copy_str_and_pad(iomsg, iomsg_len, msg, strlen(msg), 1);
        }
        if (iostat) *iostat = 1;
        return;
    }

    int access_id = -1;
    FILE* fp = get_file_pointer_from_unit(unit_num, NULL, &access_id, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
    if (!fp) {
        if (iomsg != NULL && iomsg_len > 0) {
            char *msg = "POS= is allowed only for a unit connected for stream access";
            _lfortran_copy_str_and_pad(iomsg, iomsg_len, msg, strlen(msg), 1);
        }
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "No file found with given unit number %d.\n", unit_num);
        error_exit();
    }

    if (access_id != 1) {
        // POS= is allowed only for a unit connected for stream access.
        if (iomsg != NULL && iomsg_len > 0) {
            char *msg = "POS= is allowed only for a unit connected for stream access";
            _lfortran_copy_str_and_pad(iomsg, iomsg_len, msg, strlen(msg), 1);
        }
        if (iostat) {
            *iostat = 5002;
            return;
        }
        fprintf(stderr, "Runtime Error: POS= is allowed only for a unit "
            "connected for stream access (unit %d).\n", unit_num);
        error_exit();
    }

    // pos is 1-based in Fortran, convert to 0-based for fseek
#if defined(_WIN32)
    int seek_result = _fseeki64(fp, pos - 1, SEEK_SET);
#else
    int seek_result = fseek(fp, pos - 1, SEEK_SET);
#endif
    if (seek_result != 0) {
        if (iomsg != NULL && iomsg_len > 0) {
            char msg[100];
            snprintf(msg, sizeof(msg),
                "Cannot position the unit at POS=%" PRId64, pos);
            _lfortran_copy_str_and_pad(iomsg, iomsg_len, msg, strlen(msg), 1);
        }
        if (iostat) { *iostat = 1; return; }
        fprintf(stderr, "Error seeking to position %" PRId64 " in file.\n", pos);
        error_exit();
    }
    struct UNIT_FILE *uf = find_unit(unit_num);
    if (uf) uf->may_have_trailing_data = true;
    pos_nl_reset(uf);
}

LFORTRAN_API void _lfortran_connect_unit_for_read(int32_t unit_num, int32_t unformatted, int32_t* iostat)
{
    if (unit_num < 0) return;
    if (get_file_pointer_from_unit(unit_num, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL)) return;
    // Implicit open: READ from an unconnected unit opens "fort.<unit>" and creates it if missing
    char fort_filename[64];
    snprintf(fort_filename, sizeof(fort_filename), "fort.%d", unit_num);
    bool write_access = true;
    FILE* filep = fopen(fort_filename, unformatted ? "r+b" : "r+");
    if (!filep && errno == ENOENT) {
        filep = fopen(fort_filename, unformatted ? "w+b" : "w+");
    } else if (!filep) {
        filep = fopen(fort_filename, unformatted ? "rb" : "r");
        write_access = false;
    }
    if (!filep) {
        if (iostat) { *iostat = 5004; return; }
        fprintf(stderr, "Runtime Error: Cannot open file '%s' for implicit unit %d.\n",
            fort_filename, unit_num);
        error_exit();
    }
    char* fname = (char*)internal_malloc(strlen(fort_filename) + 1);
    strcpy(fname, fort_filename);
    store_unit_file(unit_num, fname, filep, unformatted != 0, 0, true, write_access, 0, false, 0, 0, 0, 0, 0, 1);
}

LFORTRAN_API char* _lpython_read_alloc(lfortran_allocator_t* al, int64_t fd, int64_t n)
{
    char *c = (char *) ALLOCATOR_ALLOC(al, n);
    if (c) memset(c, 0, (size_t)n);
    if (fd < 0)
    {
        printf("Error in reading the file!\n");
        error_exit();
    }
    size_t x = input_read(c, 1, n, (FILE*)fd);
    c[x] = '\0';
    return c;
}

/**
 * @brief Checks Format match for File Write statement and OpenFile statement
 * OpenFile -> 'Unformatted' + FileWrite -> Binary Format (no format provided) => Match
 * OpenFile -> 'Formatted' + FileWrite -> Formatted Format (format provided) => Match
 * Otherwise => No Match
 */
static bool is_write_and_open_format_match(bool unit_file_bin, const char* format_data){
    ASSERT(format_data)
    const bool is_openFile_formatted =  unit_file_bin == false;
    const bool is_fileWrite_formatted =  format_data[0] != '\0';
    return is_openFile_formatted == is_fileWrite_formatted;
}

// IOSTAT= of a WRITE that is longer than the record of a direct access file
enum { LFORTRAN_IOSTAT_RECORD_OVERFLOW = 5031 };

// Complete a direct access record, which always has the length RECL=. Without
// the rest of the last record, a READ of it would find the end of the file.
static bool write_zeros(FILE *filep, size_t n)
{
    static const char zeros[4096] = {0};
    while (n > 0) {
        size_t len = n < sizeof(zeros) ? n : sizeof(zeros);
        if (fwrite(zeros, 1, len, filep) != len) return false;
        n -= len;
    }
    return true;
}

LFORTRAN_API void _lfortran_file_write(int32_t unit_num, int32_t* iostat, const char* format_data, int64_t format_len, ...)
{
    int32_t dtio_iostat = format_data[0] != '\0' ? dtio_take_error(iostat) : 0;
    if (format_data[0] != '\0' && dtio_find_capture_frame(unit_num) != NULL) {
        // Formatted output of a defined output procedure (child data
        // transfer) goes into the record of its parent statement.
        va_list args;
        va_start(args, format_len);
        char* str = va_arg(args, char*);
        int64_t str_len = va_arg(args, int64_t);
        char* wide_encoded = NULL;
        if (format_data[1] == 'S') {
            int32_t str_kind = va_arg(args, int32_t);
            wide_encoded = _lfortran_unicode_to_utf8(str, str_len, str_kind, &str_len);
            str = wide_encoded;
        }
        va_end(args);
        dtio_capture_formatted(unit_num, iostat, str, str_len);
        if (dtio_iostat != 0) *iostat = dtio_iostat;
        internal_free(wide_encoded);
        return;
    }
    dtio_report_formatted(-1, 0);
    bool unit_file_bin;
    int access_id;
    bool write_access;
    int delim;
    int32_t unit_recl = 0;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, NULL, &write_access, &delim, NULL, &unit_recl, NULL, NULL, NULL, NULL, NULL);

    // Check if write is allowed (action='read' sets write_access=false)
    // Only check if unit was found in table (filep != NULL); unconnected units fall through to stdout
    if (filep && !write_access) {
        if (iostat) {
            *iostat = 5003;  // Write not allowed
            clear_formatted_output_report();
            unf_write_pending_discard(unit_num);
            return;
        } else {
            fprintf(stderr, "Runtime Error: Write operation not allowed on unit %d "
                "(opened with action='read').\n", unit_num);
            error_exit();
        }
    }

    if (!filep) {
        // Implicit open: WRITE to an unconnected unit opens "fort.<unit>"
        // The format (formatted vs unformatted) is determined by the WRITE statement.
        bool is_unformatted = (format_data[0] == '\0');
        char fort_filename[64];
        snprintf(fort_filename, sizeof(fort_filename), "fort.%d", unit_num);
        filep = fopen(fort_filename, is_unformatted ? "w+b" : "w+");
        if (!filep) {
            if (iostat) {
                *iostat = 5004;
                clear_formatted_output_report();
                return;
            } else {
                fprintf(stderr, "Runtime Error: Cannot open file '%s' for implicit unit %d.\n",
                    fort_filename, unit_num);
                error_exit();
            }
        }
        char* fname = (char*)internal_malloc(strlen(fort_filename) + 1);
        strcpy(fname, fort_filename);
        store_unit_file(unit_num, fname, filep, is_unformatted, 0, true, true, 0, false, 0, 0, 0, 0, 0, 1);
        unit_file_bin = is_unformatted;
        access_id = 0;  // sequential
    } else if(!is_write_and_open_format_match(unit_file_bin, format_data)){
        // Check if the unit was implicitly opened (by ENDFILE/REWIND) with
        // a different format. Implicitly opened files use "fort.<unit>" naming.
        // In that case, re-open with the correct format for this WRITE.
        bool dummy_bin;
        char* fname = get_file_name_from_unit(unit_num, &dummy_bin);
        char fort_filename[64];
        snprintf(fort_filename, sizeof(fort_filename), "fort.%d", unit_num);
        if (fname != NULL && strcmp(fname, fort_filename) == 0) {
            // Implicitly opened file — re-open with correct format
            bool is_unformatted = (format_data[0] == '\0');
            fclose(filep);
            filep = fopen(fort_filename, is_unformatted ? "w+b" : "w+");
            if (!filep) {
                if (iostat) {
                    *iostat = 5004;
                    clear_formatted_output_report();
                    unf_write_pending_discard(unit_num);
                    return;
                } else {
                    fprintf(stderr, "Runtime Error: Cannot open file '%s' for implicit unit %d.\n",
                        fort_filename, unit_num);
                    error_exit();
                }
            }
            store_unit_file(unit_num, NULL, filep, is_unformatted, 0, true, true, 0, false, 0, 0, 0, 0, 0, 1);
            unit_file_bin = is_unformatted;
            access_id = 0;
        } else {
            if(iostat) {
                *iostat = 5001;
                clear_formatted_output_report();
                unf_write_pending_discard(unit_num);
                return;
            } else {
                fprintf(stderr, "Runtime Error: Format mismatch between "
                    "OPEN statement and WRITE statement on unit %d.\n", unit_num);
                error_exit();
            }
        }
    }
    if (unit_file_bin) { // Unformatted
        clear_formatted_output_report();
        va_list args;
        va_start(args, format_len);
        size_t total_size = 0;
        struct {
            void *ptr;
            int32_t len;
            int32_t elem_size;
        } data[100];  // support max 100 args

        int count = 0;
        bool continues_record = false;

        // Read (size, element size, ptr) until len == -1, or -2 for a part
        // of a record that a later call completes. The element size is the
        // unit of byte swapping (1 for character data).
        while (1) {
            int32_t len = va_arg(args, int32_t);
            if (len == -1 || len == -2) { // sentinel
                continues_record = (len == -2);
                break;
            }
            int32_t elem_size = va_arg(args, int32_t);
            void* ptr = va_arg(args, void*);

            data[count].ptr = ptr;
            if (data[count].ptr == NULL) {
                printf("Internal Compiler Error: NULL pointer passed to _lfortran_file_write.\n");
                error_exit();
            }
            data[count].len = len;
            data[count].elem_size = elem_size;
            total_size += len;
            count++;
        }
        va_end(args);

        bool swap = unit_swaps_bytes(unit_num);
        struct UNIT_FILE *uf = find_unit(unit_num);
        if (continues_record || (access_id == 0 && uf && uf->lf_child_io_mode > 0)) {
            // Keep the items until the call that completes the record.
            size_t needed = uf->unf_write_pending_len + total_size;
            if (needed > uf->unf_write_pending_cap) {
                size_t cap = uf->unf_write_pending_cap * 2;
                if (cap < needed) cap = needed;
                uf->unf_write_pending = (char*)internal_realloc(
                    uf->unf_write_pending, cap);
                uf->unf_write_pending_cap = cap;
            }
            for (int i = 0; i < count; i++) {
                if (data[i].len == 0) continue;
                char *dest = uf->unf_write_pending + uf->unf_write_pending_len;
                memcpy(dest, data[i].ptr, data[i].len);
                if (swap && data[i].elem_size > 1) {
                    swap_element_bytes(dest, data[i].elem_size,
                        data[i].len / data[i].elem_size);
                }
                uf->unf_write_pending_len += data[i].len;
            }
            if (iostat != NULL) *iostat = 0;
            return;
        }
        size_t pending_len = uf->unf_write_pending_len;
        total_size += pending_len;
        if (access_id == 2 && total_size > (size_t)unit_recl) {
            unf_write_pending_free(uf);
            if (iostat) {
                *iostat = LFORTRAN_IOSTAT_RECORD_OVERFLOW;
                return;
            }
            fprintf(stderr, "Runtime Error: WRITE of %zu bytes exceeds the "
                "record length %d of direct access UNIT %d.\n",
                total_size, unit_recl, unit_num);
            error_exit();
        }
        // Write record marker
        int32_t record_marker = (int32_t)total_size;
        if (swap) {
            swap_element_bytes(&record_marker, sizeof(record_marker), 1);
        }
        begin_file_write(unit_num, filep, true);
        if (access_id == 0) {
            fwrite(&record_marker, sizeof(record_marker), 1, filep);
        }        
        size_t written = 0;
        // Write the items of the earlier parts of the record, then this call's.
        if (pending_len > 0) {
            written += fwrite(uf->unf_write_pending, 1, pending_len, filep);
        }
        unf_write_pending_free(uf);
        for (int i = 0; i < count; i++) {
            if (swap && data[i].elem_size > 1) {
                // The data belongs to the program: swap a copy of it.
                char *swapped = (char*)internal_malloc(data[i].len);
                memcpy(swapped, data[i].ptr, data[i].len);
                swap_element_bytes(swapped, data[i].elem_size,
                    data[i].len / data[i].elem_size);
                written += fwrite(swapped, 1, data[i].len, filep);
                internal_free(swapped);
            } else {
                written += fwrite(data[i].ptr, 1, data[i].len, filep);
            }
        }
        // Write record marker again
        if (access_id == 0) {
            fwrite(&record_marker, sizeof(record_marker), 1, filep);
        }
        bool completed = access_id != 2 || total_size >= (size_t)unit_recl
            || write_zeros(filep, (size_t)unit_recl - total_size);
        if (written != total_size || !completed) {
            printf("Error writing data to file.\n");
            // TODO: not sure what is the right value of "iostat" in this case
            // it should be a positive value unique from other predefined iostat values
            // like IOSTAT_INQUIRE_INTERNAL_UNIT, IOSTAT_END, and IOSTAT_EOR.
            // currently, I've set it to 11
            if(iostat != NULL) *iostat = 11;
            error_exit();
        } else {
            if(iostat != NULL) *iostat = 0;
        }
    } else { // Formatted
        va_list args;
        va_start(args, format_len);
        char* str = va_arg(args, char*);
        int64_t str_len = va_arg(args, int64_t);
        bool keeps_record_open;
        RecordEnds record_ends = {0};
        int64_t trailing_spaces = take_formatted_output_report(str, str_len,
            &keeps_record_open, &record_ends);
        // `%S` marks a value of character kind > 1: it carries a kind after the
        // length, and its code units are written out as UTF-8.
        char* wide_encoded = NULL;
        if (format_data[1] == 'S') {
            int32_t str_kind = va_arg(args, int32_t);
            wide_encoded = _lfortran_unicode_to_utf8(str, str_len, str_kind, &str_len);
            str = wide_encoded;
        }

        // Detect "\b" to raise error
        if(str_len > 0 && str[0] == '\b'){
            if(iostat == NULL){
                str = str + 1;
                fprintf(stderr, "%.*s", (int)str_len, str);
                error_exit();
            } else { // Delegate error handling to the user.
                *iostat = 11;
                return;
            }
        }

        char open_delim = '\0', close_delim = '\0';
        // `%F` marks a record produced by an explicit format, which DELIM=
        // does not apply to (12.5.6.8).
        bool explicit_format = format_len >= 2 && format_data[1] == 'F';
        if (explicit_format) {
        } else if (delim == 1) {        // APOSTROPHE
            open_delim = close_delim = '\'';
        } else if (delim == 2) { // QUOTE
            open_delim = close_delim = '"';
        }

        char* end = NULL;
        int64_t end_len = 0;
        if(strcmp(format_data + 2, "%s") == 0){
            end = va_arg(args, char*);
            end_len = va_arg(args, int64_t);
            if (keeps_record_open) end_len = 0;
        } else if (strcmp(format_data, "%s") != 0){
            fprintf(stderr,"Compiler Error : Undefined Format");
            error_exit();
        }

        // A formatted sequential WRITE leaves its record open unless it
        // wrote an end-of-record terminator. A non-advancing WRITE passes an
        // empty terminator, the `$` edit descriptor suppresses it, and a
        // write with no output list passes the terminator as its data.
        bool record_terminated = true;
        // For direct access formatted writes, handle record boundaries:
        // The '/' edit descriptor produces '\n' in the formatted string, which
        // `record_ends` tells from a newline character in the data.
        // For direct access, each record must be exactly unit_recl bytes,
        // padded with spaces, with no newline character added to it.
        // The 'end' parameter (normally '\n') is not appended for direct access
        // since records are fixed-length and don't use newline terminators.
        if (access_id == 2 && unit_recl > 0) {
            // Use only the formatted data string (not the end marker)
            int64_t total_len = str_len;
            char* combined = (char*)internal_malloc(total_len + 1);
            memcpy(combined, str, str_len);
            combined[total_len] = '\0';

            // Write each record segment (split at the ends of the records)
            char* pad = (char*)internal_malloc(unit_recl);
            memset(pad, ' ', unit_recl);

            int64_t seg_start = 0;
            int64_t next_end = 0;
            for (int64_t pos = 0; pos <= total_len; pos++) {
                if (pos == total_len || (record_ends.known
                        ? next_end < record_ends.n && record_ends.pos[next_end] == pos
                        : combined[pos] == '\n')) {
                    next_end++;
                    int64_t seg_len = pos - seg_start;
                    if (seg_len > unit_recl) seg_len = unit_recl;
                    fwrite(combined + seg_start, 1, seg_len, filep);
                    // Pad the rest of the record with spaces
                    if (seg_len < unit_recl) {
                        fwrite(pad, 1, unit_recl - seg_len, filep);
                    }
                    seg_start = pos + 1;
                }
            }

            internal_free(pad);
            internal_free(combined);
        } else {
            // Sequential / stream access: write as before
            // In child I/O mode (DTIO), suppress the record terminator
            bool is_child = false;
            {
                struct UNIT_FILE *uf_ = find_unit(unit_num);
                if (uf_) is_child = uf_->lf_child_io_mode != 0;
            }
            if (end != NULL) {
                record_terminated = (end_len > 0 && !is_child);
            } else {
                // The "%s" protocol passes a write with no output list: the
                // data is the record terminator the compiler would have
                // appended, so a non-empty one ends the record.
                record_terminated = (str_len > 0 && str[str_len - 1] == '\n');
            }
            bool has_data = (open_delim != '\0' || str_len > 0);
            bool starts_with_nl = (open_delim == '\0' && str_len > 0 && str[0] == '\n');
            begin_file_write(unit_num, filep, access_id == 0 || record_terminated);
            flush_pending_spaces_before_write(unit_num, filep, has_data, starts_with_nl);
            if (end != NULL && !is_child) {
                if(open_delim != '\0') {
                    fprintf(filep, "%c%.*s%c%.*s",
                        open_delim, (int)str_len, str, close_delim,
                        (int)end_len, end
                    );
                } else {
                    if (str_len > 0) fwrite(str, 1, (size_t)str_len, filep);
                    if (end_len > 0) fwrite(end, 1, (size_t)end_len, filep);
                }
            } else {
                if(open_delim != '\0') {
                    fprintf(filep, "%c%.*s%c",
                        open_delim, (int)str_len, str, close_delim
                    );
                } else {
                    if (str_len > 0) fwrite(str, 1, (size_t)str_len, filep);
                }
            }
            update_pending_spaces_after_write(unit_num, filep, record_terminated, trailing_spaces);
        }


        if (access_id == 0) {
            struct UNIT_FILE *uf_ = find_unit(unit_num);
            if (uf_) uf_->pending_record = !record_terminated;
        }
        if(iostat != NULL) *iostat = dtio_iostat;
        internal_free(wide_encoded);
        free_record_ends(&record_ends);
        va_end(args);
    }
}

static int64_t utf8_codepoint_count(const char *s, int64_t byte_len) {
    int64_t count = 0;
    for (int64_t i = 0; i < byte_len; ) {
        int seq = utf8_sequence_length((unsigned char)s[i]);
        i += (seq == 0 || i + seq > byte_len) ? 1 : seq;
        count++;
    }
    return count;
}

LFORTRAN_API void _lfortran_string_write(lfortran_allocator_t* al, char **str_holder, bool is_allocatable, bool is_deferred,
    bool is_array_unit, int32_t char_kind, int64_t array_size, int64_t* len, int32_t* iostat, const char* format,
    int64_t format_len, ...) {
    int32_t dtio_iostat = dtio_take_error(iostat);
    va_list args;
    va_start(args, format_len);
    char* str = "";
    int64_t str_len = 0;
    char* end_data = "";
    int64_t end_len = 0;
    char* wide_encoded = NULL;

    if(strcmp(format, "%S%s") == 0 || strcmp(format, "%S") == 0){
        // A value of kind > 1: code units, which become a UTF-8 record.
        str = va_arg(args, char*);
        str_len = va_arg(args, int64_t);
        int32_t str_kind = va_arg(args, int32_t);
        wide_encoded = _lfortran_unicode_to_utf8(str, str_len, str_kind, &str_len);
        str = wide_encoded;
    } else if(strcmp(format, "%s%s") == 0){
        str = va_arg(args, char*);
        str_len = va_arg(args, int64_t);
        end_data = va_arg(args, char*);
        end_len = va_arg(args, int64_t); 
    } else if(strcmp(format, "%s") == 0){
        str = va_arg(args, char*);
        str_len = va_arg(args, int64_t);
    } else {
        fprintf(stderr,"Compiler Error : Undefined Format");
        error_exit();
    }

    bool keeps_record_open;
    RecordEnds record_ends = {0};
    take_formatted_output_report(str, str_len, &keeps_record_open, &record_ends);
    dtio_report_formatted(-1, 0);
    // A scalar internal file has one record
    int64_t first_record_end = record_ends.n > 0 ? record_ends.pos[0] : -1;
    free_record_ends(&record_ends);

    // Detect "\b" to raise error
    if(str_len > 0 && str[0] == '\b'){
        va_end(args);
        if(iostat == NULL){
            fprintf(stderr, "%.*s", (int)(str_len - 1), str + 1);
            error_exit();
        } else { // Delegate error handling to the user.
            *iostat = 11;
            internal_free(wide_encoded);
            return;
        }
    }

    int32_t write_iostat = 0;

    // Internal WRITE must not reallocate an already-allocated target string.
    // For character array internal files, each '\n' in formatted text denotes
    // the next record (array element).
    if (*str_holder != NULL || (!is_allocatable && !is_deferred)) {
        if (is_array_unit && array_size <= 0) {
            write_iostat = -1;
        } else if (is_array_unit) {
            int64_t rec = 0;
            int64_t start = 0;
            while (start <= str_len) {
                int64_t end = start;
                while (end < str_len && str[end] != '\n') {
                    end++;
                }
                if (rec >= array_size) {
                    write_iostat = -1;
                    break;
                }
                int64_t rec_byte_len = end - start;
                int64_t rec_char_len = (char_kind > 1)
                    ? utf8_codepoint_count(str + start, rec_byte_len)
                    : rec_byte_len;
                if (rec_char_len > *len) {
                    write_iostat = -2;
                    break;
                }
                if (*str_holder != NULL && *len > 0) {
                    if (char_kind > 1) {
                        // The record is UTF-8; the target holds code units.
                        _lfortran_utf8_to_unicode(str + start, rec_byte_len,
                            (*str_holder) + rec * (*len) * char_kind, *len, char_kind);
                    } else {
                        _lfortran_copy_str_and_pad(
                            (*str_holder) + rec * (*len),
                            *len,
                            str + start,
                            rec_byte_len, 1);
                    }
                }
                rec++;
                if (end >= str_len) {
                    break;
                }
                start = end + 1;
            }

            // Remaining records (beyond the output list) are left
            // unchanged, per the Fortran standard.
        } else {
            if (first_record_end >= 0) {
                write_iostat = -1;
                str_len = first_record_end;
            }
            int64_t str_char_len = (char_kind > 1)
                ? utf8_codepoint_count(str, str_len)
                : str_len;
            if (str_char_len > *len) {
                write_iostat = -2;
            } else if (*str_holder != NULL && *len > 0) {
                if (char_kind > 1) {
                    _lfortran_utf8_to_unicode(str, str_len, *str_holder, *len, char_kind);
                } else {
                    _lfortran_copy_str_and_pad(*str_holder, *len, str, str_len, 1);
                }
            }
        }
    } else if (char_kind > 1) {
        // A deferred length kind 4 target takes one character per code point
        // of the record.
        int64_t char_count = utf8_codepoint_count(str, str_len);
        char* decoded = (char*)internal_malloc((size_t)(char_count * char_kind + 1));
        _lfortran_utf8_to_unicode(str, str_len, decoded, char_count, char_kind);
        _lfortran_strcpy_alloc(al, str_holder, len, is_allocatable, is_deferred,
            decoded, char_count, char_kind);
        internal_free(decoded);
    } else {
        _lfortran_strcpy_alloc(al, str_holder, len, is_allocatable, is_deferred, str, str_len, 1);
    }

    va_end(args);
    internal_free(wide_encoded);
    int32_t final_iostat = (dtio_iostat != 0) ? dtio_iostat : write_iostat;
    if (iostat != NULL) {
        *iostat = final_iostat;
    } else if (write_iostat != 0) {
        fprintf(stderr, "Runtime Error: %s\n",
            write_iostat == -1 ? "End of file in internal write"
                               : "End of record in internal write");
        error_exit();
    }
}

// Length of the repeat count and '*' that start the list-directed value
// r*c or r* at `s` (F2023 13.10.3.1), with the count r in `*count`, or 0
// when `s` does not start with a repeat count.
static int64_t list_directed_repeat_prefix(const char *s, int64_t len,
        int64_t *count) {
    int64_t i = 0;
    int64_t r = 0;
    while (i < len && s[i] >= '0' && s[i] <= '9') {
        if (r < INT32_MAX) {
            r = r * 10 + (s[i] - '0');
        }
        i++;
    }
    if (i == 0 || i >= len || s[i] != '*' || r == 0) {
        return 0;
    }
    *count = r;
    return i + 1;
}

// End of the list-directed constant that starts at `pos` in the internal file
// `str`, whose records have the length `record_len`: a delimited character
// constant, a parenthesized complex constant for a complex item, or the
// characters up to the next blank, value separator, slash or end of the record.
static int64_t string_read_value_end(const char *str, int64_t len, int64_t pos,
        int64_t record_len, char lsep, bool is_complex) {
    int64_t i = pos;
    if (str[pos] == '\'' || str[pos] == '"') {
        // The constant can continue in the next record, but the end of a record
        // does not split a doubled delimiter (F2018 13.10.3.1).
        for (i = pos + 1; i < len; i++) {
            if (str[i] == str[pos]) {
                if ((i + 1) % record_len == 0 || str[i + 1] != str[pos]) {
                    return i + 1;
                }
                i++;
            }
        }
        return len;
    }
    if (is_complex && str[pos] == '(') {
        // The end of a record can come before or after a part of the constant,
        // but not inside a part (F2018 13.10.3.1).
        bool in_part = false;
        for (i = pos; i < len; i++) {
            bool part = !isspace((unsigned char)str[i]) && str[i] != lsep
                && str[i] != '(' && str[i] != ')';
            if (in_part && part && i % record_len == 0) {
                return i;
            }
            if (str[i] == ')') {
                return i + 1;
            }
            in_part = part;
        }
        return len;
    }
    int64_t record_end = pos - pos % record_len + record_len;
    while (i < record_end && !isspace((unsigned char)str[i]) && str[i] != lsep
            && str[i] != '/') {
        i++;
    }
    return i;
}

typedef enum {
    STRING_READ_VALUE,  // The item reads its value from the record.
    STRING_READ_NULL,   // A null value: the item keeps its value.
    STRING_READ_REPEAT, // The item reads the constant c of an r*c.
    STRING_READ_END     // No value is left: the end of the file.
} string_read_item_kind;

// The state of an internal list-directed READ, which its items get as `offset`:
// the position in the internal file, which is 0 at the start of the statement,
// followed by these elements. All of the state is local to the statement, so that
// threads can read at the same time.
enum {
    // Length of a record: an element of a character array, or the whole file.
    STRING_READ_RECORD_LEN = 1,
    // Whether a separator that comes next ends the previous value. It is 0 at
    // the start and after a null value, whose separator is already consumed:
    // there is then another null value before a separator that comes next.
    STRING_READ_SEPARATOR_DUE = 2,
    // The repeat r*c or r* that the items are taking, one value per item. It can
    // continue over several items, arrays and records, and the position stays
    // just after it. These are the number of values still to be transferred, and
    // the position and the length of the constant c, which is 0 for an r*.
    STRING_READ_REPEAT_REMAINING = 3,
    STRING_READ_REPEAT_POS = 4,
    STRING_READ_REPEAT_LEN = 5,
    // The decimal edit mode (1 = comma, 0 = point) from the DECIMAL= specifier
    // of the statement. An internal file has no connection that sets another one.
    STRING_READ_DECIMAL_MODE = 6
};

static int64_t string_read_skip_blanks(const char *str, int64_t len, int64_t pos) {
    while (pos < len && isspace((unsigned char)str[pos])) {
        pos++;
    }
    return pos;
}

// Starts the next item of an internal list-directed READ at `*offset` in the
// internal file `str`, where the end of a record has the effect of a blank. It
// takes the next value of a pending repeat, or a new r*c or r*, whose extent it
// consumes. A slash ends the input, so it and all the items after it take null
// values. For STRING_READ_VALUE, moves `*offset` to the value and sets
// `*value_end` to its end. Only for a complex item (`is_complex`) does a `(`
// start a constant that contains separators.
static string_read_item_kind string_read_item(char *str, int64_t len,
        bool is_complex, int64_t *offset, int64_t *value_end) {
    int64_t pos = *offset;
    if (offset[STRING_READ_REPEAT_REMAINING] > 0) {
        offset[STRING_READ_REPEAT_REMAINING]--;
        return offset[STRING_READ_REPEAT_LEN] > 0 ? STRING_READ_REPEAT : STRING_READ_NULL;
    }
    char lsep = list_directed_separator((int32_t)offset[STRING_READ_DECIMAL_MODE]);
    int64_t record_len = offset[STRING_READ_RECORD_LEN];
    pos = string_read_skip_blanks(str, len, pos);
    // The first separator follows a null value only in the first record
    // (F2023 13.10.3.2).
    bool separator_due = offset[STRING_READ_SEPARATOR_DUE]
        || (*offset == 0 && pos >= record_len);
    while (separator_due && pos < len && str[pos] == lsep) {
        // Like GFortran, take successive records with only a separator as one,
        // although F2018 13.10.3.2 has a null value between them.
        int64_t record = pos - pos % record_len;
        int64_t next = string_read_skip_blanks(str, len, pos + 1);
        separator_due = next >= record + record_len
            && string_read_skip_blanks(str, len, record) == pos;
        pos = next;
    }
    if (pos >= len) {
        return STRING_READ_END;
    }
    if (str[pos] == '/') {
        return STRING_READ_NULL;
    }
    if (str[pos] == lsep) {
        *offset = pos + 1;
        offset[STRING_READ_SEPARATOR_DUE] = 0;
        return STRING_READ_NULL;
    }
    offset[STRING_READ_SEPARATOR_DUE] = 1;
    int64_t record_end = pos - pos % record_len + record_len;
    int64_t count = 0;
    int64_t prefix = list_directed_repeat_prefix(str + pos, record_end - pos, &count);
    pos += prefix;
    int64_t value_len = 0;
    if (pos < record_end) {
        value_len = string_read_value_end(str, len, pos, record_len, lsep,
            is_complex) - pos;
    }
    if (prefix == 0) {
        *offset = pos;
        *value_end = pos + value_len;
        return STRING_READ_VALUE;
    }
    offset[STRING_READ_REPEAT_REMAINING] = count - 1;
    offset[STRING_READ_REPEAT_POS] = pos;
    offset[STRING_READ_REPEAT_LEN] = value_len;
    *offset = pos + value_len;
    return value_len > 0 ? STRING_READ_REPEAT : STRING_READ_NULL;
}

// Starts a scalar item of an internal list-directed READ. Returns true when
// there is no value to read: an earlier item of the statement failed, which ends
// the READ, the item takes a null value, or it is at the end of the file, which
// is reported. Otherwise the value is at `**offset` and ends at `*len`. When it is the
// constant c of a repeat, `*str`, `*len` and `*offset` are changed to c, so that
// the reader parses c.
static bool string_read_scalar_item(char **str, int64_t *len,
        bool is_complex, int64_t **offset, int64_t *value_offset, int32_t *iostat) {
    if (iostat && *iostat != 0) {
        return true;
    }
    switch (string_read_item(*str, *len, is_complex, *offset, len)) {
        case STRING_READ_NULL:
            return true;
        case STRING_READ_END:
            if (!iostat) {
                fprintf(stderr, "Error: End of file for item in list input\n");
                error_exit();
            }
            *iostat = -1;
            return true;
        case STRING_READ_REPEAT:
            *str += (*offset)[STRING_READ_REPEAT_POS];
            *len = (*offset)[STRING_READ_REPEAT_LEN];
            *value_offset = 0;
            *offset = value_offset;
            return false;
        default:
            return false;
    }
}

static bool string_read_is_int_separator(char next) {
    /* Fortran 2018 (13.10.2): valid separators: comma, slash, or blanks */
    return next == '\0' || next == ' ' || next == '\t' || next == '\n'
        || next == '\r' || next == ',' || next == '/';
}

static bool parse_string_read_int(const char *s, int64_t min_val,
        int64_t max_val, int64_t *out_val, int *consumed) {
    const char *p = s;
    while (*p == ' ' || *p == '\t' || *p == '\n' || *p == '\r') {
        p++;
    }
    const char *tok_start = p;
    if (*p == '+' || *p == '-') {
        p++;
    }
    if (*p < '0' || *p > '9') {
        return false;
    }
    errno = 0;
    char *endptr = NULL;
    long long val = strtoll(tok_start, &endptr, 10);
    if (errno == ERANGE || endptr == tok_start ||
            !string_read_is_int_separator(*endptr)) {
        return false;
    }
    int64_t v = (int64_t)val;
    if (v < min_val || v > max_val) {
        return false;
    }
    *out_val = v;
    if (consumed) {
        *consumed = (int)(endptr - s);
    }
    return true;
}

LFORTRAN_API void _lfortran_string_read_i8(char *str, int64_t len, char *format, int8_t *i, int32_t *iostat, int64_t *offset) {
    (void)format;
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, false, &offset, &value_offset, iostat)) {
        return;
    }
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);

    int n = 0;
    int64_t tmp_i = 0;
    bool ok = parse_string_read_int(buf, INT8_MIN, INT8_MAX, &tmp_i, &n);
    if (ok) {
        *i = (int8_t)tmp_i;
        *offset = off + n;
    }
    internal_free(buf);
    if (!ok) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad integer for item in list input\n");
        error_exit();
    }
    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_string_read_i16(char *str, int64_t len, char *format, int16_t *i, int32_t *iostat, int64_t *offset) {
    (void)format;
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, false, &offset, &value_offset, iostat)) {
        return;
    }
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);

    int n = 0;
    int64_t tmp_i = 0;
    bool ok = parse_string_read_int(buf, INT16_MIN, INT16_MAX, &tmp_i, &n);
    if (ok) {
        *i = (int16_t)tmp_i;
        *offset = off + n;
    }
    internal_free(buf);
    if (!ok) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad integer for item in list input\n");
        error_exit();
    }
    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_string_read_i32(char *str, int64_t len, char *format, int32_t *i, int32_t *iostat, int64_t *offset) {
    (void)format;
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, false, &offset, &value_offset, iostat)) {
        return;
    }
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);

    int n = 0;
    int64_t tmp_i = 0;
    bool ok = parse_string_read_int(buf, INT32_MIN, INT32_MAX, &tmp_i, &n);
    if (ok) {
        *i = (int32_t)tmp_i;
        *offset = off + n;
    }
    internal_free(buf);
    if (!ok) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad integer for item in list input\n");
        error_exit();
    }
    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_string_read_i64(char *str, int64_t len, char *format, int64_t *i, int32_t *iostat, int64_t *offset) {
    (void)format;
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, false, &offset, &value_offset, iostat)) {
        return;
    }
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);

    int n = 0;
    int64_t tmp_i = 0;
    bool ok = parse_string_read_int(buf, INT64_MIN, INT64_MAX, &tmp_i, &n);
    if (ok) {
        *i = tmp_i;
        *offset = off + n;
    }
    internal_free(buf);
    if (!ok) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad integer for item in list input\n");
        error_exit();
    }
    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_string_read_i128(char *str, int64_t len, char *format, uint8_t *i, int32_t *iostat, int64_t *offset) {
    (void)format;
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, false, &offset, &value_offset, iostat)) {
        return;
    }
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);

    const char *p = buf;
    while (*p == ' ' || *p == '\t' || *p == '\n' || *p == '\r') p++;
    const char *tok_start = p;
    if (*p == '+' || *p == '-') p++;
    const char *dig_start = p;
    while (*p >= '0' && *p <= '9') p++;
    int ok = 0;
    if (p > dig_start) {
        char next = *p;
        if (next == '\0' || next == ' ' || next == '\t' || next == '\n' || next == '\r'
                         || next == ',' || next == '/') {
            lf_int128 tmp_v;
            if (lf_i128_from_decimal(tok_start, (size_t)(p - tok_start), &tmp_v) == 0) {
                memcpy(i, tmp_v.bytes, 16);
                *offset = off + (int64_t)(p - buf);
                ok = 1;
            }
        }
    }
    internal_free(buf);
    if (!ok) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad integer for item in list input\n");
        error_exit();
    }
    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_string_read_f32(char *str, int64_t len, char *format, float *f, int32_t *iostat, int64_t *offset) {
    (void)format;
    int32_t decimal_mode = (int32_t)offset[STRING_READ_DECIMAL_MODE];
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, false, &offset, &value_offset, iostat)) {
        return;
    }
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);
    normalize_numeric_input(buf, decimal_mode);
    int consumed = 0;
    float value;
    int rc = parse_fortran_float_token(buf, &value, &consumed);
    if (rc == 1) {
        *f = value;
        *offset = off + consumed;
    }
    internal_free(buf);
    if (rc != 1) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad real for item in list input\n");
        error_exit();
    }
    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_string_read_f64(char *str, int64_t len, char *format, double *f, int32_t *iostat, int64_t *offset) {
    (void)format;
    int32_t decimal_mode = (int32_t)offset[STRING_READ_DECIMAL_MODE];
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, false, &offset, &value_offset, iostat)) {
        return;
    }
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);
    normalize_numeric_input(buf, decimal_mode);
    int consumed = 0;
    double value;
    int rc = parse_fortran_double_token(buf, &value, &consumed);
    if (rc == 1) {
        *f = value;
        *offset = off + consumed;
    }
    internal_free(buf);
    if (rc != 1) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad real for item in list input\n");
        error_exit();
    }
    if (iostat) *iostat = 0;
}

#ifdef HAVE_RUNTIME_STACKTRACE
static char* remove_whitespace(char* str, int64_t* len) {
    if (!str || *len <= 0) return str;
    char* start = str;
    char* end = str + (*len - 1);
    // Trim leading spaces
    while (*len > 0 && isspace((unsigned char) *start)) {
        start++;
        (*len)--;
    }
    // Trim trailing spaces
    while (*len > 0 && isspace((unsigned char) *end)) {
        end--;
        (*len)--;
    }
    // Shift if we trimmed from the front
    if (start != str && *len > 0) {
        memmove(str, start, *len);
    }
    // Null terminate for now, but length is already known
    str[*len] = '\0';
    return str;
}
#endif

// Reads a character item. The only error is the end of the file: `*iostat` is
// 0 at the start of the statement, and is left as is otherwise, to keep the
// error of an earlier item.
LFORTRAN_API void _lfortran_string_read_str(char *src_data, int64_t src_len, char *dest_data, int64_t dest_len, int32_t *iostat, int64_t *offset) {
    char lsep = list_directed_separator((int32_t)offset[STRING_READ_DECIMAL_MODE]);
    int64_t value_offset;
    if (string_read_scalar_item(&src_data, &src_len, false, &offset, &value_offset, iostat)) {
        return;
    }
    int64_t pos = *offset;
    if (pos < src_len && (src_data[pos] == '\'' || src_data[pos] == '"')) {
        char delim = src_data[pos];
        pos++;
        int64_t dest_pos = 0;
        while (pos < src_len) {
            if (src_data[pos] == delim) {
                pos++;
                if (pos < src_len && src_data[pos] == delim) {
                    if (dest_pos < dest_len) {
                        dest_data[dest_pos++] = delim;
                    }
                    pos++;
                } else {
                    break;
                }
            } else {
                if (dest_pos < dest_len) {
                    dest_data[dest_pos++] = src_data[pos];
                }
                pos++;
            }
        }
        pad_with_spaces(dest_data, dest_pos, dest_len);
    } else {
        // Multi-value read: read one token (until a separator or a slash,
        // which stays, so that it ends the input for the next item)
        int64_t start = pos;
        while (pos < src_len && !isspace((unsigned char)src_data[pos]) &&
               src_data[pos] != lsep && src_data[pos] != '/') {
            pos++;
        }
        int64_t token_len = pos - start;
        _lfortran_copy_str_and_pad(dest_data, dest_len, src_data + start, token_len, 1);
    }
    *offset = pos;
}

LFORTRAN_API void _lfortran_string_read_bool(char *str, int64_t len, char *format, int32_t *i, int32_t *iostat, int64_t *offset) {
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, false, &offset, &value_offset, iostat)) {
        return;
    }
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);
    int token_len = 0;

    while (buf[token_len]) {
        token_len++;
    }

    // An optional period, then T or F, then any characters (F2018 13.7.3)
    char letter = (char)tolower((unsigned char)buf[buf[0] == '.' ? 1 : 0]);
    int rc = letter == 't' || letter == 'f';
    if (rc == 1) {
        *i = letter == 't';
    }

    *offset = off + token_len;
    (void)format;
    internal_free(buf);
    if (rc != 1) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad logical for item in list input\n");
        error_exit();
    }
    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_string_read_c32(char *str, int64_t len, char *format, struct _lfortran_complex_32 *c, int32_t *iostat, int64_t *offset) {
    (void)format;
    int32_t decimal_mode = (int32_t)offset[STRING_READ_DECIMAL_MODE];
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, true, &offset, &value_offset, iostat)) {
        return;
    }
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);
    normalize_numeric_input(buf, decimal_mode);
    struct _lfortran_complex_32 value;
    int n = parse_fortran_complex_float_token(buf, &value);
    internal_free(buf);
    if (n == 0) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad complex for item in list input\n");
        error_exit();
    }
    *c = value;
    *offset = off + n;
    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_string_read_c64(char *str, int64_t len, char *format, struct _lfortran_complex_64 *c, int32_t *iostat, int64_t *offset) {
    (void)format;
    int32_t decimal_mode = (int32_t)offset[STRING_READ_DECIMAL_MODE];
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, true, &offset, &value_offset, iostat)) {
        return;
    }
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);
    normalize_numeric_input(buf, decimal_mode);
    struct _lfortran_complex_64 value;
    int n = parse_fortran_complex_double_token(buf, &value);
    internal_free(buf);
    if (n == 0) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad complex for item in list input\n");
        error_exit();
    }
    *c = value;
    *offset = off + n;
    if (iostat) *iostat = 0;
}

static void lfortran_error(const char *message) {
    fprintf(stderr, "LFORTRAN ERROR: %s\n", message);
    error_exit();
}

// List-directed internal reads into an array: its elements `arr[0]`,
// `arr[stride]`, ..., `arr[(array_size - 1) * stride]` are successive items, up
// to the first error.
LFORTRAN_API void _lfortran_string_read_i8_array(char *str, int64_t len, char *format,
        int8_t *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_i8(str, len, format, &arr[i * stride], iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

LFORTRAN_API void _lfortran_string_read_i16_array(char *str, int64_t len, char *format,
        int16_t *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_i16(str, len, format, &arr[i * stride], iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

LFORTRAN_API void _lfortran_string_read_i32_array(char *str, int64_t len, char *format,
        int32_t *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_i32(str, len, format, &arr[i * stride], iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

LFORTRAN_API void _lfortran_string_read_i64_array(char *str, int64_t len, char *format,
        int64_t *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_i64(str, len, format, &arr[i * stride], iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

LFORTRAN_API void _lfortran_string_read_i128_array(char *str, int64_t len, char *format,
        uint8_t *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_i128(str, len, format, arr + i * stride * 16, iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

LFORTRAN_API void _lfortran_string_read_f32_array(char *str, int64_t len, char *format,
        float *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_f32(str, len, format, &arr[i * stride], iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

LFORTRAN_API void _lfortran_string_read_f64_array(char *str, int64_t len, char *format,
        double *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_f64(str, len, format, &arr[i * stride], iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

// The elements are logicals of `kind` bytes.
LFORTRAN_API void _lfortran_string_read_bool_array(char *str, int64_t len, char *format,
        void *arr, int32_t kind, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        char *element = (char*)arr + i * stride * kind;
        int32_t value = -1;
        _lfortran_string_read_bool(str, len, format, &value, iostat, offset);
        if (iostat && *iostat != 0) return;
        if (value == -1) continue; // a null value
        switch (kind) {
            case 1: *(int8_t*)element = (int8_t)value; break;
            case 2: *(int16_t*)element = (int16_t)value; break;
            case 4: *(int32_t*)element = value; break;
            case 8: *(int64_t*)element = value; break;
        }
    }
}

LFORTRAN_API void _lfortran_string_read_c32_array(char *str, int64_t len, char *format,
        struct _lfortran_complex_32 *arr, int64_t array_size, int64_t stride,
        int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_c32(str, len, format, &arr[i * stride], iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

LFORTRAN_API void _lfortran_string_read_c64_array(char *str, int64_t len, char *format,
        struct _lfortran_complex_64 *arr, int64_t array_size, int64_t stride,
        int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_c64(str, len, format, &arr[i * stride], iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

// Internal reads of binary128 values.
static int string_read_f128_token(const char *s, lf_float128 *value, int *consumed)
{
    char *end;
    lf_float128 v;
    if (!lf_strtof128(s, &v, &end)) {
        *consumed = 0;
        return 0;
    }
    *value = v;
    *consumed = (int)(end - s);
    return 1;
}

static bool string_read_f128_separator(char next)
{
    return next == '\0' || next == ' ' || next == '\t' || next == '\n'
        || next == ',' || next == '/';
}

LFORTRAN_API void _lfortran_string_read_f128(char *str, int64_t len, char *format, lf_float128 *f, int32_t *iostat, int64_t *offset) {
    int32_t decimal_mode = (int32_t)offset[STRING_READ_DECIMAL_MODE];
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, false, &offset, &value_offset, iostat)) {
        return;
    }
    (void)format;
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);
    normalize_numeric_input(buf, decimal_mode);
    int rc = 0;
    int consumed = 0;
    lf_float128 tmp;
    if (string_read_f128_token(buf, &tmp, &consumed) &&
            string_read_f128_separator(buf[consumed])) {
        *f = tmp;
        *offset = off + consumed;
        rc = 1;
    }
    internal_free(buf);
    if (rc != 1) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad real for item in list input\n");
        error_exit();
    }
    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_string_read_f128_array(char *str, int64_t len, char *format,
        lf_float128 *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_f128(str, len, format, &arr[i * stride], iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

// Internal reads of real(10). Parsing uses a C long double; the stored
// object is the getFPType(10) image from store_real10, not that C type.
static int string_read_f80_token(const char *s, long double *value, int *consumed)
{
    size_t token_len = fortran_real_token_length(s);
    char *temp;
    char *endptr;
    long double v;
    if (token_len == 0) {
        *consumed = 0;
        return 0;
    }
    temp = (char*)internal_malloc(token_len + 2);
    if (!temp) {
        *consumed = 0;
        return 0;
    }
    memcpy(temp, s, token_len);
    temp[token_len] = '\0';
    if (starts_with_hex_prefix(temp)) {
        internal_free(temp);
        *consumed = 0;
        return 0;
    }
    normalize_fortran_real_token(temp, token_len + 2);
    v = lf_c_strtold(temp, &endptr);
    if (endptr == temp || *endptr != '\0') {
        internal_free(temp);
        *consumed = 0;
        return 0;
    }
    internal_free(temp);
    *value = v;
    *consumed = (int)token_len;
    return 1;
}

LFORTRAN_API void _lfortran_string_read_f80(char *str, int64_t len, char *format, void *f, int32_t *iostat, int64_t *offset) {
    int32_t decimal_mode = (int32_t)offset[STRING_READ_DECIMAL_MODE];
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, false, &offset, &value_offset, iostat)) {
        return;
    }
    (void)format;
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);
    normalize_numeric_input(buf, decimal_mode);
    int rc = 0;
    int consumed = 0;
    long double tmp;
    if (string_read_f80_token(buf, &tmp, &consumed) &&
            string_read_f128_separator(buf[consumed]) &&
            store_real10(f, tmp)) {
        *offset = off + consumed;
        rc = 1;
    }
    internal_free(buf);
    if (rc != 1) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad real for item in list input\n");
        error_exit();
    }
    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_string_read_f80_array(char *str, int64_t len, char *format,
        void *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_f80(str, len, format, (char *)arr + i * stride * (int64_t)REAL10_ELEM_SIZE, iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

// Parses " (re,im)" at the start of `s`; returns the number of characters
// used, or 0 if `s` does not start with a complex number.
static int string_read_c128_value(const char *s, struct _lfortran_complex_128 *c)
{
    const char *p = s;
    while (*p == ' ' || *p == '\t') p++;
    if (*p != '(') return 0;
    p++;
    int consumed = 0;
    lf_float128 re, im;
    if (!string_read_f128_token(p, &re, &consumed)) return 0;
    p += consumed;
    while (*p == ' ' || *p == '\t') p++;
    if (*p != ',') return 0;
    p++;
    while (*p == ' ' || *p == '\t') p++;
    if (!string_read_f128_token(p, &im, &consumed)) return 0;
    p += consumed;
    while (*p == ' ' || *p == '\t') p++;
    if (*p != ')') return 0;
    p++;
    c->re = re;
    c->im = im;
    return (int)(p - s);
}

LFORTRAN_API void _lfortran_string_read_c128(char *str, int64_t len, char *format, struct _lfortran_complex_128 *c, int32_t *iostat, int64_t *offset) {
    int32_t decimal_mode = (int32_t)offset[STRING_READ_DECIMAL_MODE];
    int64_t value_offset;
    if (string_read_scalar_item(&str, &len, true, &offset, &value_offset, iostat)) {
        return;
    }
    (void)format;
    int64_t off = *offset;
    char *buf = to_c_string((const fchar*)(str + off), len - off);
    normalize_numeric_input(buf, decimal_mode);
    int n = string_read_c128_value(buf, c);
    if (n > 0) *offset = off + n;
    internal_free(buf);
    if (n == 0) {
        if (iostat) { *iostat = 5010; return; }
        fprintf(stderr, "Error: Bad complex for item in list input\n");
        error_exit();
    }
    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_string_read_c128_array(char *str, int64_t len, char *format,
        struct _lfortran_complex_128 *arr, int64_t array_size, int64_t stride,
        int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_c128(str, len, format, &arr[i * stride], iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

// Reading complex(10) ---------------------------------------------------------
//
// Text input of a complex(10) value is read as a complex(16) value and rounded
// to the extended precision, which is exact except for the rare tie in the
// second rounding. Unformatted input copies the bytes of the items, which are
// as large as complex(16) ones where the storage of kind 10 is the x87 long
// double.

#ifndef _MSC_VER

static bool unit_is_unformatted(int32_t unit_num) {
    if (unit_num == -1) return false;
    bool unit_file_bin = false;
    int access_id;
    bool read_access_flag = true;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin,
        &access_id, &read_access_flag, NULL, NULL, NULL, NULL, NULL, NULL,
        NULL, NULL, NULL);
    return filep && unit_file_bin;
}

static struct _lfortran_complex_128 c80_to_c128(const struct _lfortran_complex_80 *c) {
    return c128_make(_lfortran_f128_from_long_double(load_real10(&c->re)),
        _lfortran_f128_from_long_double(load_real10(&c->im)));
}

static void c128_to_c80(struct _lfortran_complex_80 *c, struct _lfortran_complex_128 v) {
    store_real10_storage(&c->re, _lfortran_f128_to_long_double(v.re));
    store_real10_storage(&c->im, _lfortran_f128_to_long_double(v.im));
}

LFORTRAN_API void _lfortran_read_complex_float80(struct _lfortran_complex_80 *p, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (unit_is_unformatted(unit_num)) {
        if (sizeof(struct _lfortran_complex_80) != sizeof(struct _lfortran_complex_128)) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Unformatted read of complex(10) is not supported.\n");
            error_exit();
        }
        _lfortran_read_complex_float128((struct _lfortran_complex_128*)p, unit_num, iostat);
        return;
    }
    struct _lfortran_complex_128 value = c80_to_c128(p);
    _lfortran_read_complex_float128(&value, unit_num, iostat);
    c128_to_c80(p, value);
}

LFORTRAN_API void _lfortran_read_array_complex_float80(struct _lfortran_complex_80 *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat)
{
    if (read_already_failed(iostat)) return;
    if (unit_is_unformatted(unit_num)) {
        if (sizeof(struct _lfortran_complex_80) != sizeof(struct _lfortran_complex_128)) {
            if (iostat) { *iostat = 1; return; }
            fprintf(stderr, "Error: Unformatted read of complex(10) is not supported.\n");
            error_exit();
        }
        _lfortran_read_array_complex_float128((struct _lfortran_complex_128*)p,
            array_size, stride, unit_num, iostat);
        return;
    }
    int64_t n = array_size;
    struct _lfortran_complex_128 *values = (struct _lfortran_complex_128*)
        internal_malloc((size_t)(n > 0 ? n : 1) * sizeof(struct _lfortran_complex_128));
    for (int64_t i = 0; i < n; i++) {
        values[i] = c80_to_c128(&p[i * (int64_t)stride]);
    }
    _lfortran_read_array_complex_float128(values, array_size, 1, unit_num, iostat);
    for (int64_t i = 0; i < n; i++) {
        c128_to_c80(&p[i * (int64_t)stride], values[i]);
    }
    internal_free(values);
}

LFORTRAN_API void _lfortran_string_read_c80(char *str, int64_t len, char *format, struct _lfortran_complex_80 *c, int32_t *iostat, int64_t *offset) {
    struct _lfortran_complex_128 value = c80_to_c128(c);
    _lfortran_string_read_c128(str, len, format, &value, iostat, offset);
    c128_to_c80(c, value);
}

LFORTRAN_API void _lfortran_string_read_c80_array(char *str, int64_t len, char *format,
        struct _lfortran_complex_80 *arr, int64_t array_size, int64_t stride,
        int32_t *iostat, int64_t *offset) {
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_c80(str, len, format, &arr[i * stride], iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

#endif

LFORTRAN_API void _lfortran_string_read_str_array(char *str, int64_t len, char *format,
        char *arr, int64_t elem_len, int64_t array_size, int64_t stride,
        int32_t *iostat, int64_t *offset) {
    (void)format;
    for (int64_t i = 0; i < array_size; i++) {
        _lfortran_string_read_str(str, len, arr + i * stride * elem_len,
            elem_len, iostat, offset);
        if (iostat && *iostat != 0) return;
    }
}

LFORTRAN_API void _lpython_close(int64_t fd)
{
    if (fclose((FILE*)fd) != 0)
    {
        printf("Error in closing the file!\n");
        error_exit();
    }
}

LFORTRAN_API void _lfortran_close(int32_t unit_num, char* status, int64_t status_len, int32_t* iostat)
{
    bool unit_file_bin;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);

    if (iostat) {
        *iostat = 0;
    }
    if (!filep) {
        return;
    }

    // CLOSE terminates a record a non-advancing WRITE left open.
    terminate_pending_record(find_unit(unit_num), filep);

    // Don't close the process's standard streams, which the pre-connected
    // units 0, 5 and 6 use. A unit opened on a named file, even one of those
    // numbers, has its own stream that must be closed.
    if (filep != stdin && filep != stdout && filep != stderr) {
        if (fclose(filep) != 0) {
            if (iostat) {
                *iostat = 1;
                return;
            }
            printf("Error in closing the file!\n");
            error_exit();
        }
    }
    // TODO: Support other `status` specifiers
    char *file_name = get_file_name_from_unit(unit_num, &unit_file_bin);

    const int64_t scratch_file_len = strlen(scratch_prefix) - 1; // exclude '\0'

    // file_name can be NULL for pre-connected units (stdin/stdout/stderr)
    bool is_temp_file = (file_name != NULL) &&
        (strncmp(file_name, scratch_prefix, scratch_file_len) == 0);

    // Case and trailing blanks of the STATUS= value do not matter.
    bool delete_requested = fortran_str_eq(status, status_len, "delete");

    if (delete_requested || is_temp_file) {
        if (remove(file_name) != 0) {
            if (iostat) {
                *iostat = 2;
                return;
            }
            printf("Error in deleting file!\n");
            error_exit();
        }
    }

    if (file_name != NULL) internal_free(file_name);
    remove_from_unit_to_file(unit_num);
}

LFORTRAN_API int32_t _lfortran_ichar(char *c) {
     return (int32_t) c[0];
}

LFORTRAN_API int32_t _lfortran_iachar(char *c) {
    return (int32_t) (uint8_t)(c[0]);
}

// Command line arguments (borrows main()'s argv directly, no allocation or truncation)
static int32_t _argc = 0;
static char **_argv = NULL;

LFORTRAN_API void _lpython_set_argv(int32_t argc_1, char *argv_1[]) {
    if (argc_1 <= 0 || argv_1 == NULL) {
        _argc = 0;
        _argv = NULL;
    } else {
        _argc = argc_1;
        _argv = argv_1;
    }
}

LFORTRAN_API void _lpython_free_argv() {
    // No-op: argv borrows main()'s argument vector directly
}

LFORTRAN_API void _lfortran_set_use_runtime_colors(int use_colors) {
    _lfortran_use_runtime_colors = use_colors;
}

// The lfortran_display module calls lfortran_display_data() and
// lfortran_clear_output(). An interactive frontend (the Jupyter kernel) sets
// hooks for them while it runs a cell; otherwise, as in a compiled program,
// they do nothing.
static void (*_lfortran_display_data_hook)(void*, const char*, const char*) = NULL;
static void (*_lfortran_clear_output_hook)(void*) = NULL;
static void* _lfortran_display_context = NULL;

LFORTRAN_API void* _lfortran_set_display_hooks(
        void (*display_data)(void* context, const char* mime_type, const char* data),
        void (*clear_output)(void* context),
        void* context) {
    void* previous = _lfortran_display_context;
    _lfortran_display_data_hook = display_data;
    _lfortran_clear_output_hook = clear_output;
    _lfortran_display_context = context;
    return previous;
}

LFORTRAN_API void lfortran_display_data(const char* mime_type, const char* data) {
    if (_lfortran_display_data_hook && mime_type && data) {
        _lfortran_display_data_hook(_lfortran_display_context, mime_type, data);
    }
}

LFORTRAN_API void lfortran_clear_output(void) {
    if (_lfortran_clear_output_hook) {
        _lfortran_clear_output_hook(_lfortran_display_context);
    }
}

LFORTRAN_API int32_t _lpython_get_argc() {
    return _argc;
}

LFORTRAN_API int32_t _lfortran_get_argc() {
    return _argc - 1;
}

LFORTRAN_API char *_lpython_get_argv(int32_t index) {
    return _argv[index];
}

// getcwd (GNU extension)
LFORTRAN_API int32_t _lfortran_getcwd(char* buffer, int64_t length) {
    if (length <= 0) return EINVAL;
    if ((uint64_t)length >= SIZE_MAX) return ENOMEM;
    memset(buffer, ' ', (size_t)length);
    // libc needs a trailing NUL; the Fortran buffer may fit the path exactly.
    size_t capacity = (size_t)length + 1;
#if defined(_WIN32)
    if (capacity > INT_MAX) return ERANGE;
#endif
    char* path = internal_malloc(capacity);
    if (!path) return ENOMEM;
#if defined(_WIN32)
    char* result = _getcwd(path, (int)capacity);
#else
    char* result = getcwd(path, capacity);
#endif
    int32_t status = result ? 0 : errno;
    if (result) {
        _lfortran_copy_str_and_pad(buffer, length, path, (int64_t)strlen(path), 1);
    }
    internal_free(path);
    return status;
}

#if defined(__GLIBC__) && !defined(COMPILE_TO_WASM) && !defined(__EMSCRIPTEN__)
// A static glibc cannot look up users without its shared libraries, and the
// linker warns about it. A weak reference keeps the lookup out of static
// executables, where getlog uses the environment instead.
#pragma weak getpwuid_r
#endif

// Writes the name of the effective user to `buffer`, blank padded or
// truncated. Returns false if the system does not provide it.
static bool copy_system_user_name(char* buffer, int64_t length) {
#if defined(_WIN32)
    // Loaded at run time, so that programs need not link with advapi32
    typedef BOOL (WINAPI *get_user_name_t)(LPSTR, LPDWORD);
    HMODULE library = LoadLibraryA("advapi32.dll");
    if (!library) return false;
    get_user_name_t get_user_name = (get_user_name_t)(void*)
        GetProcAddress(library, "GetUserNameA");
    char name[257]; // UNLEN + 1
    DWORD size = sizeof(name);
    bool found = get_user_name && get_user_name(name, &size);
    if (found) {
        _lfortran_copy_str_and_pad(buffer, length, name, (int64_t)strlen(name), 1);
    }
    FreeLibrary(library);
    return found;
#elif defined(COMPILE_TO_WASM) || defined(__EMSCRIPTEN__)
    (void)buffer;
    (void)length;
    return false;
#else
#if defined(__GLIBC__)
    if (!getpwuid_r) return false;
#endif
    bool found = false;
    int status = ERANGE;
    for (size_t size = 1024; status == ERANGE && size <= 1024 * 1024; size *= 4) {
        char* storage = (char*)internal_malloc(size);
        if (!storage) return false;
        struct passwd entry;
        struct passwd* result = NULL;
        status = getpwuid_r(geteuid(), &entry, storage, size, &result);
        if (status == 0 && result && result->pw_name) {
            _lfortran_copy_str_and_pad(buffer, length, result->pw_name,
                (int64_t)strlen(result->pw_name), 1);
            found = true;
        }
        internal_free(storage);
    }
    return found;
#endif
}

// getlog (GNU extension subroutine). The name is blank if it is not known.
LFORTRAN_API void _lfortran_getlog(char* buffer, int64_t length) {
    if (!buffer || length <= 0) return;
    memset(buffer, ' ', (size_t)length);
    if (copy_system_user_name(buffer, length)) return;
#if defined(_WIN32)
    const char* variables[] = {"USERNAME"};
#else
    const char* variables[] = {"LOGNAME", "USER"};
#endif
    for (size_t i = 0; i < sizeof(variables) / sizeof(variables[0]); i++) {
        char* name = getenv(variables[i]);
        if (name && name[0] != '\0') {
            _lfortran_copy_str_and_pad(buffer, length, name, (int64_t)strlen(name), 1);
            return;
        }
    }
}

// chdir (GNU extension subroutine). Trailing blanks are not part of the path.
LFORTRAN_API int32_t _lfortran_chdir(char* name, int64_t length) {
#if defined(COMPILE_TO_WASM) && !defined(__EMSCRIPTEN__)
    /* wasi-libc's chdir.o needs a symbol from getcwd.o, and that object
       also defines getcwd. Referencing chdir then collides with a program
       that bind(c)s its own getcwd (integration test bindc_10). */
    (void)name;
    (void)length;
    return ENOSYS;
#else
    if (!name || length < 0) return EINVAL;
    while (length > 0 && name[length - 1] == ' ') length--;
    for (int64_t i = 0; i < length; i++) {
        if (name[i] == '\0') {
            length = i;
            break;
        }
    }
    if ((uint64_t)length >= SIZE_MAX) return ENOMEM;
    char* path = (char*)internal_malloc((size_t)length + 1);
    if (!path) return ENOMEM;
    if (length > 0) memcpy(path, name, (size_t)length);
    path[length] = '\0';
    int val;
#if defined(_WIN32)
    val = _chdir(path);
#else
    val = chdir(path);
#endif
    int err = (val == 0) ? 0 : errno;
    internal_free(path);
    return err;
#endif
}

#if !defined(COMPILE_TO_WASM) || defined(__EMSCRIPTEN__)
static char* _lfortran_trim_path(const char* name, int64_t length, int32_t* err) {
    if (!name || length < 0) {
        *err = EINVAL;
        return NULL;
    }
    while (length > 0 && name[length - 1] == ' ') length--;
    for (int64_t i = 0; i < length; i++) {
        if (name[i] == '\0') {
            length = i;
            break;
        }
    }
    if ((uint64_t)length >= SIZE_MAX) {
        *err = ENOMEM;
        return NULL;
    }
    char* path = (char*)internal_malloc((size_t)length + 1);
    if (!path) {
        *err = ENOMEM;
        return NULL;
    }
    if (length > 0) memcpy(path, name, (size_t)length);
    path[length] = '\0';
    *err = 0;
    return path;
}
#endif

// rename (GNU extension subroutine/function). Trailing blanks are not part of the paths.
LFORTRAN_API int32_t _lfortran_rename(char* path1, int64_t length1,
        char* path2, int64_t length2) {
#if defined(COMPILE_TO_WASM) && !defined(__EMSCRIPTEN__)
    (void)path1;
    (void)length1;
    (void)path2;
    (void)length2;
    return ENOSYS;
#else
    int32_t err = 0;
    char* p1 = _lfortran_trim_path(path1, length1, &err);
    if (!p1) return err;
    char* p2 = _lfortran_trim_path(path2, length2, &err);
    if (!p2) {
        internal_free(p1);
        return err;
    }
    int val = rename(p1, p2);
    err = (val == 0) ? 0 : errno;
    internal_free(p1);
    internal_free(p2);
    return err;
#endif
}

// getpid (GNU extension function).
LFORTRAN_API int32_t _lfortran_getpid(void) {
#if defined(COMPILE_TO_WASM) && !defined(__EMSCRIPTEN__)
    return 0;
#elif defined(_WIN32)
    return (int32_t)GetCurrentProcessId();
#else
    return (int32_t)getpid();
#endif
}

// External symbol alias for Fortran code declaring `integer, external :: getpid`
// under `--mangle-underscore-external`. Marked weak where supported so a
// user-defined external `getpid` procedure still takes precedence.
#if (defined(__GNUC__) || defined(__clang__)) && !defined(_WIN32)
__attribute__((weak))
#endif
LFORTRAN_API int32_t getpid_(void) {
    return _lfortran_getpid();
}

// fdate (GNU extension subroutine/function). Writes 24-char ctime string without newline.
LFORTRAN_API void _lfortran_fdate(char* buffer, int64_t length) {
    if (!buffer || length <= 0) return;
    memset(buffer, ' ', (size_t)length);
    time_t now = time(NULL);
    if (now == (time_t)-1) return;
#if defined(_WIN32)
    char tmp[64];
    if (ctime_s(tmp, sizeof(tmp), &now) != 0) return;
    char* s = tmp;
#elif defined(COMPILE_TO_WASM) && !defined(__EMSCRIPTEN__)
    char* s = ctime(&now);
    if (!s) return;
#else
    char tmp[64];
    char* s = ctime_r(&now, tmp);
    if (!s) return;
#endif
    size_t slen = strlen(s);
    while (slen > 0 && (s[slen - 1] == '\n' || s[slen - 1] == '\r')) {
        slen--;
    }
    _lfortran_copy_str_and_pad(buffer, length, s, (int64_t)slen, 1);
}

// hostnm (GNU extension subroutine/function).
LFORTRAN_API int32_t _lfortran_hostnm(char* buffer, int64_t length) {
#if defined(COMPILE_TO_WASM) && !defined(__EMSCRIPTEN__)
    if (buffer && length > 0) memset(buffer, ' ', (size_t)length);
    return ENOSYS;
#else
    if (!buffer || length <= 0) return EINVAL;
    if ((uint64_t)length >= SIZE_MAX) return ENOMEM;
    memset(buffer, ' ', (size_t)length);
#if defined(_WIN32)
    char name[MAX_COMPUTERNAME_LENGTH + 1];
    DWORD size = MAX_COMPUTERNAME_LENGTH + 1;
    if (GetComputerNameA(name, &size)) {
        _lfortran_copy_str_and_pad(buffer, length, name, (int64_t)size, 1);
        return 0;
    }
    DWORD err = GetLastError();
    return (err == ERROR_BUFFER_OVERFLOW) ? ENAMETOOLONG : (int32_t)err;
#else
    size_t capacity = (size_t)length + 1;
    char* name = (char*)internal_malloc(capacity);
    if (!name) return ENOMEM;
    name[capacity - 1] = '\0';
    int ret = gethostname(name, capacity);
    int32_t status = (ret == 0) ? 0 : errno;
    if (ret == 0) {
        name[capacity - 1] = '\0';
        _lfortran_copy_str_and_pad(buffer, length, name, (int64_t)strlen(name), 1);
    }
    internal_free(name);
    return status;
#endif
#endif
}

// get_command_argument
LFORTRAN_API void _lfortran_get_command_argument_value(int n, char* receiver) {
    if (n >= 0 && n < _argc) {
        size_t arg_len = strlen(_argv[n]);
        memcpy(receiver, _argv[n], arg_len); 
    }
}

// Operating systems limit command lines and environment values far below
// INT32_MAX, so these lengths fit the int32_t runtime ABI.
LFORTRAN_API int32_t _lfortran_get_command_argument_length(int n) {
    if (n >= 0 && n < _argc) {
        return (int32_t)strlen(_argv[n]);
    } else {
        return 0;
    }
}

LFORTRAN_API int32_t _lfortran_get_command_argument_status(int n, int arg_len, int len) {
    if (n > _argc - 1) return 42;
    else if (arg_len < len) return -1;
    return 0;
}

// get_command
#define sep_space " "

LFORTRAN_API void _lfortran_get_command_command(char* receiver) {
    size_t receiver_idx = 0; // Current index to start writing into
    for(int i=0; i<_argc; i++) {

        size_t arg_len = strlen(_argv[i]);
        memcpy(receiver + receiver_idx, _argv[i], arg_len);
        receiver_idx += arg_len;

        if( i == _argc - 1) break; // Don't add a separator

        memcpy(receiver + receiver_idx, sep_space, strlen(sep_space));
        receiver_idx += strlen(sep_space);
    }
}

LFORTRAN_API int32_t _lfortran_get_command_length() {
    size_t total_length = 0;
    for(int i=0; i<_argc; i++){
        total_length += strlen(_argv[i]);
    }
    total_length += (strlen(sep_space) * MAX((_argc - 1), 0));
    return (int32_t)total_length;
}

LFORTRAN_API int32_t _lfortran_get_command_status(int32_t command_len, int32_t length) {
    if (_argc == 0) return 42;
    if (command_len < length) return -1;
    return 0;
}

// << Command line arguments << ------------------------------------------------

// >> Floating point exception trapping >> -------------------------------------
// These constants must match the LCOMPILERS_FE_* values in utils.h
#define LCOMPILERS_FE_INVALID   1
#define LCOMPILERS_FE_ZERO      2
#define LCOMPILERS_FE_OVERFLOW  4
#define LCOMPILERS_FE_UNDERFLOW 8
#define LCOMPILERS_FE_INEXACT   16
#define LCOMPILERS_FE_DENORMAL  32

LFORTRAN_API void _lfortran_enable_fpe_traps(int32_t trap_mask) {
#if defined(COMPILE_TO_WASM)
    fprintf(stderr, "Warning: --fpe-trap is not supported on WASM\n");
    (void)trap_mask;
#elif defined(__linux__)
    int excepts = 0;
    if (trap_mask & LCOMPILERS_FE_INVALID)   excepts |= FE_INVALID;
    if (trap_mask & LCOMPILERS_FE_ZERO)      excepts |= FE_DIVBYZERO;
    if (trap_mask & LCOMPILERS_FE_OVERFLOW)  excepts |= FE_OVERFLOW;
    if (trap_mask & LCOMPILERS_FE_UNDERFLOW) excepts |= FE_UNDERFLOW;
    if (trap_mask & LCOMPILERS_FE_INEXACT)   excepts |= FE_INEXACT;
    // denormal: Linux feenableexcept doesn't have a separate flag;
    // on x86, we handle it via MXCSR below
    if (excepts) {
        feenableexcept(excepts);
    }
#if defined(__x86_64__) || defined(__i386__)
    if (trap_mask & LCOMPILERS_FE_DENORMAL) {
        // Enable denormal-operand exception in SSE MXCSR (bit 8)
        unsigned int mxcsr;
        __asm__ __volatile__("stmxcsr %0" : "=m"(mxcsr));
        mxcsr &= ~(1u << 8);  // Clear DM (Denormals-Are-Zeros mask) to unmask
        __asm__ __volatile__("ldmxcsr %0" : : "m"(mxcsr));
    }
#endif
#elif defined(__APPLE__)
#if defined(__x86_64__) || defined(__i386__)
    // macOS x86_64: manipulate x87 control word and SSE MXCSR
    fenv_t env;
    fegetenv(&env);
    // x87 control word: bits 0-5 are exception masks (1=masked, 0=unmasked)
    if (trap_mask & LCOMPILERS_FE_INVALID)   env.__control &= ~FE_INVALID;
    if (trap_mask & LCOMPILERS_FE_ZERO)      env.__control &= ~FE_DIVBYZERO;
    if (trap_mask & LCOMPILERS_FE_OVERFLOW)  env.__control &= ~FE_OVERFLOW;
    if (trap_mask & LCOMPILERS_FE_UNDERFLOW) env.__control &= ~FE_UNDERFLOW;
    if (trap_mask & LCOMPILERS_FE_INEXACT)   env.__control &= ~FE_INEXACT;
    // SSE MXCSR: bits 7-12 are exception masks
    if (trap_mask & LCOMPILERS_FE_INVALID)   env.__mxcsr &= ~(1u << 7);   // Invalid
    if (trap_mask & LCOMPILERS_FE_ZERO)      env.__mxcsr &= ~(1u << 9);   // Divide-by-zero
    if (trap_mask & LCOMPILERS_FE_OVERFLOW)  env.__mxcsr &= ~(1u << 10);  // Overflow
    if (trap_mask & LCOMPILERS_FE_UNDERFLOW) env.__mxcsr &= ~(1u << 11);  // Underflow
    if (trap_mask & LCOMPILERS_FE_INEXACT)   env.__mxcsr &= ~(1u << 12);  // Inexact (Precision)
    if (trap_mask & LCOMPILERS_FE_DENORMAL)  env.__mxcsr &= ~(1u << 8);   // Denormal
    fesetenv(&env);
#elif defined(__aarch64__)
    // macOS ARM64: manipulate FPCR register
    // FPCR trap enable bits: 8=IOE(invalid), 9=DZE(divbyzero), 10=OFE(overflow),
    //                        11=UFE(underflow), 12=IXE(inexact), 15=IDE(input denormal)
    uint64_t fpcr;
    __asm__ __volatile__("mrs %0, fpcr" : "=r"(fpcr));
    if (trap_mask & LCOMPILERS_FE_INVALID)   fpcr |= (1ULL << 8);   // IOE - Invalid Operation
    if (trap_mask & LCOMPILERS_FE_ZERO)      fpcr |= (1ULL << 9);   // DZE - Division by Zero
    if (trap_mask & LCOMPILERS_FE_OVERFLOW)  fpcr |= (1ULL << 10);  // OFE - Overflow
    if (trap_mask & LCOMPILERS_FE_UNDERFLOW) fpcr |= (1ULL << 11);  // UFE - Underflow
    if (trap_mask & LCOMPILERS_FE_INEXACT)   fpcr |= (1ULL << 12);  // IXE - Inexact
    if (trap_mask & LCOMPILERS_FE_DENORMAL)  fpcr |= (1ULL << 15);  // IDE - Input Denormal
    __asm__ __volatile__("msr fpcr, %0" : : "r"(fpcr));
#else
    fprintf(stderr, "Warning: --fpe-trap is not supported on this Apple architecture\n");
    (void)trap_mask;
#endif
#elif defined(_WIN32)
    unsigned int cw = 0;
    // _controlfp: second arg = mask of bits to change
    // Clearing a bit in the control word UNMASKS (enables) that exception
    unsigned int disable_mask = 0;
    if (trap_mask & LCOMPILERS_FE_INVALID)   disable_mask |= _EM_INVALID;
    if (trap_mask & LCOMPILERS_FE_ZERO)      disable_mask |= _EM_ZERODIVIDE;
    if (trap_mask & LCOMPILERS_FE_OVERFLOW)  disable_mask |= _EM_OVERFLOW;
    if (trap_mask & LCOMPILERS_FE_UNDERFLOW) disable_mask |= _EM_UNDERFLOW;
    if (trap_mask & LCOMPILERS_FE_INEXACT)   disable_mask |= _EM_INEXACT;
    if (trap_mask & LCOMPILERS_FE_DENORMAL)  disable_mask |= _EM_DENORMAL;
    if (disable_mask) {
        _controlfp_s(&cw, ~disable_mask & _MCW_EM, disable_mask);
    }
#else
    fprintf(stderr, "Warning: --fpe-trap is not supported on this platform\n");
    (void)trap_mask;
#endif
}
// << Floating point exception trapping << -------------------------------------

// Initial setup
LFORTRAN_API void _lpython_call_initial_functions(int32_t argc_1, char *argv_1[]) {
    _lpython_set_argv(argc_1, argv_1);
    _lfortran_init_random_clock();
}

LFORTRAN_API int32_t _lfortran_command_argument_count() {
    return _argc - 1;
}
// << Initial setup << ---------------------------------------------------------

// >> Runtime Stacktrace >> ----------------------------------------------------
#ifdef HAVE_RUNTIME_STACKTRACE
#ifdef HAVE_LFORTRAN_UNWIND
static _Unwind_Reason_Code unwind_callback(struct _Unwind_Context *context,
        void *vdata) {
    struct Stacktrace *d = (struct Stacktrace *) vdata;
    uintptr_t pc = _Unwind_GetIP(context);
    if (pc != 0) {
        pc--;
        if (d->pc_size < LCOMPILERS_MAX_STACKTRACE_LENGTH) {
            d->pc[d->pc_size] = pc;
            d->pc_size++;
        } else {
            printf("The stacktrace length is out of range.\nAborting...");
            abort();
        }
    }
    return _URC_NO_REASON;
}
#endif // HAVE_LFORTRAN_UNWIND

static struct Stacktrace get_stacktrace_addresses() {
    struct Stacktrace d;
    d.pc_size = 0;
#ifdef HAVE_LFORTRAN_UNWIND
    _Unwind_Backtrace(unwind_callback, &d);
#endif
    return d;
}

#ifdef HAVE_LFORTRAN_MACHO
static char *get_base_name(char *filename) {
    if (filename == NULL) {
        return NULL;
    }

    char *slash_idx_ptr = strrchr(filename, '/');
    const char *base_start = slash_idx_ptr ? (slash_idx_ptr + 1) : filename;
    const char *dot_idx_ptr = strrchr(base_start, '.');
    size_t base_len = dot_idx_ptr == NULL ? strlen(base_start)
                                          : (size_t)(dot_idx_ptr - base_start);
    if (base_len == 0) {
        return NULL;
    }
    char *base_name = internal_malloc(base_len + 1);
    if (base_name == NULL) {
        return NULL;
    }
    memcpy(base_name, base_start, base_len);
    base_name[base_len] = '\0';
    return base_name;
}
#endif // HAVE_LFORTRAN_MACHO

#ifdef HAVE_LFORTRAN_LINK
static int shared_lib_callback(struct dl_phdr_info *info,
        size_t size, void *_data) {
    struct Stacktrace *d = (struct Stacktrace *) _data;
    for (int i = 0; i < info->dlpi_phnum; i++) {
        if (info->dlpi_phdr[i].p_type == PT_LOAD) {
            ElfW(Addr) min_addr = info->dlpi_addr + info->dlpi_phdr[i].p_vaddr;
            ElfW(Addr) max_addr = min_addr + info->dlpi_phdr[i].p_memsz;
            if ((d->current_pc >= min_addr) && (d->current_pc < max_addr)) {
                d->binary_filename[d->local_pc_size] = (char *)info->dlpi_name;
                if (d->binary_filename[d->local_pc_size][0] == '\0') {
                    d->binary_filename[d->local_pc_size] = binary_executable_path;
                    d->local_pc[d->local_pc_size] = d->current_pc - info->dlpi_addr;
                    d->local_pc_size++;
                }
                // We found a match, return a non-zero value
                return 1;
            }
        }
    }
    // We didn't find a match, return a zero value
    return 0;
}
#endif // HAVE_LFORTRAN_LINK

#ifdef HAVE_LFORTRAN_MACHO
static void get_local_address_mac(struct Stacktrace *d) {
    // Use image 0 (always the main executable on macOS) instead of
    // source_filename, which can diverge from the binary name.
    char *main_base = NULL;
    if (_dyld_image_count() > 0) {
        main_base = get_base_name((char *)_dyld_get_image_name(0));
    }
    if (main_base == NULL) {
        printf("The executable name could not be resolved for stacktrace.\n"
            "Aborting...\n");
        abort();
    }
    for (uint32_t i = 0; i < _dyld_image_count(); i++) {
        const struct mach_header *header = _dyld_get_image_header(i);
        intptr_t offset = _dyld_get_image_vmaddr_slide(i);
        struct load_command* cmd = (struct load_command*)((char *)header + sizeof(struct mach_header));
        if(header->magic == MH_MAGIC_64) {
            cmd = (struct load_command*)((char *)header + sizeof(struct mach_header_64));
        }
        for (uint32_t j = 0; j < header->ncmds; j++) {
            if (cmd->cmd == LC_SEGMENT) {
                struct segment_command* seg = (struct segment_command*)cmd;
                if (((intptr_t)d->current_pc >= (seg->vmaddr+offset)) &&
                    ((intptr_t)d->current_pc < (seg->vmaddr+offset + seg->vmsize))) {
                    char *img_base = get_base_name((char *)_dyld_get_image_name(i));
                    int mismatch = (img_base == NULL || strcmp(img_base, main_base) != 0);
                    internal_free(img_base);
                    if (mismatch) { internal_free(main_base); return; }
                    d->local_pc[d->local_pc_size] = d->current_pc - offset;
                    d->binary_filename[d->local_pc_size] = (char *)_dyld_get_image_name(i);
                    d->local_pc_size++;
                    internal_free(main_base);
                    return;
                }
            }
            if (cmd->cmd == LC_SEGMENT_64) {
                struct segment_command_64* seg = (struct segment_command_64*)cmd;
                if ((d->current_pc >= (seg->vmaddr + offset)) &&
                    (d->current_pc < (seg->vmaddr + offset + seg->vmsize))) {
                    char *img_base = get_base_name((char *)_dyld_get_image_name(i));
                    int mismatch = (img_base == NULL || strcmp(img_base, main_base) != 0);
                    internal_free(img_base);
                    if (mismatch) { internal_free(main_base); return; }
                    d->local_pc[d->local_pc_size] = d->current_pc - offset;
                    d->binary_filename[d->local_pc_size] = (char *)_dyld_get_image_name(i);
                    d->local_pc_size++;
                    internal_free(main_base);
                    return;
                }
            }
            cmd = (struct load_command*)((char*)cmd + cmd->cmdsize);
        }
    }
    internal_free(main_base);
    printf("The stack address was not found in any shared library or"
        " the main program, the stack is probably corrupted.\n"
        "Aborting...\n");
    abort();
}
#endif // HAVE_LFORTRAN_MACHO

// Fills in `local_pc` and `binary_filename`
static void get_local_address(struct Stacktrace *d) {
    d->local_pc_size = 0;
    for (int32_t i=0; i < d->pc_size; i++) {
        d->current_pc = d->pc[i];
#ifdef HAVE_LFORTRAN_LINK
        // Iterates over all loaded shared libraries
        // See `stacktrace.cpp` to get more information
        if (dl_iterate_phdr(shared_lib_callback, d) == 0) {
            printf("The stack address was not found in any shared library or"
                " the main program, the stack is probably corrupted.\n"
                "Aborting...\n");
            abort();
        }
#else
#ifdef HAVE_LFORTRAN_MACHO
        get_local_address_mac(& *d);
#else
    d->local_pc[d->local_pc_size] = 0;
    d->local_pc_size++;
#endif // HAVE_LFORTRAN_MACHO
#endif // HAVE_LFORTRAN_LINK
    }
}

static uint32_t get_file_size(int64_t fp) {
    FILE *fp_ = (FILE *)fp;
    int prev = ftell(fp_);
    fseek(fp_, 0, SEEK_END);
    int size = ftell(fp_);
    fseek(fp_, prev, SEEK_SET);
    return size;
}

/*
 * `lines_dat.txt` file must be created before calling this function,
 * The file can be created using the command:
 *     ./src/bin/dat_convert.py lines.dat
 * This function fills in the `addresses` and `line_numbers`
 * from the `lines_dat.txt` file.
 */
static void get_local_info_dwarfdump(struct Stacktrace *d) {
    // TODO: Read the contents of lines.dat from here itself.
    d->stack_size = 0;
    d->filenames_path[0] = '\0';
    // Use the binary executable path instead of source_filename to avoid
    // Ninja preprocessed filename mismatches (e.g. *.f90-pp.f90).
    const char *exe_path = binary_executable_path;
    for (uint64_t i = 0; i < d->local_pc_size; i++) {
        if (d->binary_filename[i] != NULL && d->binary_filename[i][0] != '\0') {
            exe_path = d->binary_filename[i];
            break;
        }
    }
    char resolved[4096];
#if !defined(_WIN32) && !defined(COMPILE_TO_WASM)
    if (realpath(exe_path, resolved) != NULL) {
        exe_path = resolved;
    }
#endif
    const char *base = strrchr(exe_path, '/');
    base = base ? (base + 1) : exe_path;
    const char *dot = strrchr(base, '.');
    size_t stem_len = dot ? (size_t)(dot - exe_path) : strlen(exe_path);
    char filename[4096];
    if (snprintf(filename, sizeof(filename), "%.*s_lines.dat.txt",
                 (int)stem_len, exe_path) >= (int)sizeof(filename)) {
        return;
    }
    if (snprintf(d->filenames_path, sizeof(d->filenames_path), "%.*s_lines.txt",
                 (int)stem_len, exe_path) >= (int)sizeof(d->filenames_path)) {
        d->filenames_path[0] = '\0';
    }
    int64_t fd = _lpython_open(filename, "r");
    if (fd < 0) {
        return;
    }
    uint32_t size = get_file_size(fd);
    if (size == 0) {
        _lpython_close(fd);
        return;
    }
    // +1 so we can always NUL-terminate after fread without writing past
    // the allocated buffer when the read fills the whole file.
    char *file_contents = (char *) internal_calloc((size_t)size + 1, sizeof(char));
    if (file_contents == NULL) {
        _lpython_close(fd);
        return;
    }
    size_t nread = input_read(file_contents, 1, size, (FILE*)fd);
    file_contents[nread] = '\0';
    _lpython_close(fd);

    // Token scratch for decimal uint64 fields (max 20 digits + NUL).
    // Sized independently of LCOMPILERS_MAX_STACKTRACE_LENGTH; always
    // bounds-checked so a corrupt/malformed lines file cannot overflow.
    char s[32];
    // Field within the current line: 0 = address, 1 = line number,
    // 2 = file id (dat_convert.py writes three uint64s per line).
    int field = 0;
    uint32_t j = 0;
    for (size_t i = 0; i < nread; i++) {
        if (d->stack_size >= LCOMPILERS_MAX_STACKTRACE_LENGTH) {
            // Prevent writing past the fixed-size addresses/line_numbers
            // arrays when the debug line table has more entries than
            // LCOMPILERS_MAX_STACKTRACE_LENGTH (e.g. when linking against
            // large external libraries built with a different compiler).
            break;
        }
        char c = file_contents[i];
        if (c == '\n') {
            s[j] = '\0';
            d->file_ids[d->stack_size] = (field == 2 && j > 0)
                ? (uint64_t)strtoull(s, NULL, 10) : UINT64_MAX;
            j = 0;
            field = 0;
            d->stack_size++;
            continue;
        } else if (c == ' ') {
            s[j] = '\0';
            j = 0;
            if (field == 0) {
                d->addresses[d->stack_size] = (uint64_t)strtoull(s, NULL, 10);
            } else if (field == 1) {
                d->line_numbers[d->stack_size] = (uint64_t)strtoull(s, NULL, 10);
            }
            field++;
            continue;
        }
        // Bound s[]: drop excess characters rather than overflowing.
        if (j + 1 < sizeof(s)) {
            s[j++] = c;
        }
    }
    internal_free(file_contents);
}

static char *read_line_from_file(char *filename, uint32_t line_number, int64_t *out_len) {
    if (line_number == 0) {
        *out_len = 0;
        return NULL;
    }

    FILE *fp = fopen(filename, "r");
    if (!fp) {
        *out_len = 0;
        return NULL;
    }

    char *line = NULL;
    size_t cap = 0;
    int64_t read_len = -1;
    uint32_t n = 0;
    while (n < line_number && (read_len = lfortran_getline(&line, &cap, fp)) != -1) n++;
    fclose(fp);

    if (read_len == -1) {
        internal_free(line);
        *out_len = 0;
        return NULL;
    }

    *out_len = read_len; // length includes '\n' if present
    return line;         // caller knows length; can ignore '\0'
}

/*
 * Returns the name of the source file of the line table row `index`, read
 * from the file table in `<stem>_lines.txt` (written by dwarf_convert.py: the
 * number of files, then one name per line), or NULL if it is not available.
 * The caller frees the result.
 */
static char *get_row_filename(struct Stacktrace *d, uint64_t index) {
    uint64_t file_id = d->file_ids[index];
    if (file_id == UINT64_MAX || d->filenames_path[0] == '\0') {
        return NULL;
    }
    int64_t len;
    char *count = read_line_from_file(d->filenames_path, 1, &len);
    if (count == NULL) {
        return NULL;
    }
    uint64_t file_count = (uint64_t)strtoull(count, NULL, 10);
    internal_free(count);
    if (file_id >= file_count || file_id > UINT32_MAX - 2) {
        return NULL;
    }
    char *name = read_line_from_file(d->filenames_path,
        (uint32_t)file_id + 2, &len);
    if (name == NULL) {
        return NULL;
    }
    while (len > 0 && (name[len-1] == '\n' || name[len-1] == '\r')) {
        len--;
    }
    if (len == 0) {
        internal_free(name);
        return NULL;
    }
    name[len] = '\0';
    return name;
}

// Return the largest index idx with vec[idx] <= i (assuming vec sorted
// ascending). Always returns a value in [0, size-1] so callers can index
// addresses/line_numbers without a further clamp. size must be > 0.
static inline uint64_t bisection(const uint64_t vec[],
        uint64_t size, uint64_t i) {
    if (i < vec[0]) return 0;
    if (i >= vec[size-1]) return size - 1;
    uint64_t i1 = 0, i2 = size-1;
    while (i1 < i2-1) {
        uint64_t imid = (i1+i2)/2;
        if (i < vec[imid]) {
            i2 = imid;
        } else {
            i1 = imid;
        }
    }
    return i1;
}

static inline void print_stacktrace_raw_addresses(struct Stacktrace *d, bool use_colors) {
    if (d->pc_size == 0) {
        return;
    }

    if (use_colors) {
        fprintf(stderr, DIM "note: debug line info unavailable; printing raw addresses\n" S_RESET);
    } else {
        fprintf(stderr, "note: debug line info unavailable; printing raw addresses\n");
    }

    for (int32_t i = (int32_t)d->pc_size - 1; i >= 0; i--) {
        if (use_colors) {
            fprintf(stderr, DIM "  0x%" PRIxPTR "\n" S_RESET, d->pc[i]);
        } else {
            fprintf(stderr, "  0x%" PRIxPTR "\n", d->pc[i]);
        }
    }
}

#endif // HAVE_RUNTIME_STACKTRACE

LFORTRAN_API void _lfortran_print_stacktrace_addresses(char *filename, bool use_colors) {
#ifdef HAVE_RUNTIME_STACKTRACE
    // Color only a terminal, unless NO_COLOR is set (https://no-color.org).
    if (use_colors) {
        const char *no_color = getenv("NO_COLOR");
        use_colors = isatty(lfortran_fileno(stderr))
            && (no_color == NULL || no_color[0] == '\0');
    }
    source_filename = filename;
    struct Stacktrace d = get_stacktrace_addresses();
    get_local_address(&d);
    get_local_info_dwarfdump(&d);
    if (d.stack_size == 0) {
        print_stacktrace_raw_addresses(&d, use_colors);
        return;
    }

#ifdef HAVE_LFORTRAN_MACHO
    for (int32_t i = d.local_pc_size-1; i >= 0; i--) {
#else
    for (int32_t i = d.local_pc_size-2; i >= 0; i--) {
#endif
        uint64_t index = bisection(d.addresses, d.stack_size, d.local_pc[i]);
        // The frame's own file (e.g. an INCLUDE file) from the line table
        char *row_filename = get_row_filename(&d, index);
        char *frame_filename = row_filename != NULL
            ? row_filename : source_filename;
        int64_t line_len;
        char* line = read_line_from_file(frame_filename, d.line_numbers[index], &line_len);
        char* trimmed = "";
        if (line != NULL) {
            trimmed = remove_whitespace(line, &line_len);
        }
        if(use_colors) {
            fprintf(stderr, DIM "  File " S_RESET
                BOLD MAGENTA "\"%s\"" C_RESET S_RESET
#ifdef HAVE_LFORTRAN_MACHO
                DIM ", line %lld\n" S_RESET
#else
                DIM ", line %" PRIu64 "\n" S_RESET
#endif
                "    %.*s\n", frame_filename, d.line_numbers[index],
                (int)line_len, trimmed);
        } else {
            fprintf(stderr, "  File \"%s\", "
#ifdef HAVE_LFORTRAN_MACHO
                "line %lld\n    %.*s\n",
#else
                "line %" PRIu64 "\n    %.*s\n",
#endif
                frame_filename, d.line_numbers[index],
                (int)line_len, trimmed);
        }
        internal_free(line);
        internal_free(row_filename);
#ifdef HAVE_LFORTRAN_MACHO
    }
#else
    }
#endif
#endif // HAVE_RUNTIME_STACKTRACE
}

// << Runtime Stacktrace << ----------------------------------------------------

LFORTRAN_API void _lfortran_get_environment_variable(fchar *name, int32_t name_len, char* receiver) {
    char* C_name = to_c_string(name , name_len);
    if (C_name == NULL || ! getenv(C_name)) {
        internal_free(C_name);
        return;
    }
    size_t len = strlen(getenv(C_name));
    memcpy(receiver, getenv(C_name), len);
    internal_free(C_name);
}

LFORTRAN_API int32_t _lfortran_get_environment_variable_status(fchar *name, int32_t name_len) {
    char* C_name = to_c_string(name, name_len);
    if (C_name == NULL) {
        return 2;
    }
    char *value = getenv(C_name);
    internal_free(C_name);
    if (value == NULL) {
        return 1;
    }
    return 0;
}

LFORTRAN_API int32_t _lfortran_get_environment_variable_status_value(
        fchar *name, int32_t name_len, int32_t value_len) {
    char* C_name = to_c_string(name, name_len);
    if (C_name == NULL) {
        return 2;
    }
    char *value = getenv(C_name);
    internal_free(C_name);
    if (value == NULL) {
        return 1;
    }
    if (value_len < (int32_t) strlen(value)) {
        return -1;
    }
    return 0;
}

LFORTRAN_API int32_t _lfortran_get_length_of_environment_variable(fchar *name, int32_t name_len) {
    char* C_name = to_c_string(name, name_len);
    if (C_name == NULL) {
        return 0;
    }
    char *value = getenv(C_name);
    internal_free(C_name);
    if (value == NULL) {
        return 0;
    }
    return (int32_t)strlen(value);
}

LFORTRAN_API char *_lfortran_get_env_variable(char *name) {
    return getenv(name);
}

// This function assumes that the length of src is at least len, and dest is at least len + 1 (1 for '\0').
static void copy_fchar_to_char(const fchar *src, int64_t len, char *dest) {
    memcpy(dest, src, len);
    dest[len] = '\0';
}

#if !defined(_WIN32) && !defined(COMPILE_TO_WASM)
extern char **environ;

// Runs `command` like system(), but in a process group of its own, which an
// interrupted cell ends with all its processes. Sets `*cancelled` then.
static int execute_cancellable_command(const char *command, bool *cancelled)
{
    // As the terminal's foreground job, the command gets Ctrl-C from the
    // terminal anyway, and a group of its own could not read the terminal.
    for (int fd = STDIN_FILENO; fd <= STDERR_FILENO; fd++) {
        if (isatty(fd) && tcgetpgrp(fd) == getpgrp()) return system(command);
    }
    posix_spawnattr_t attributes;
    if (posix_spawnattr_init(&attributes)) return -1;
    int error = posix_spawnattr_setpgroup(&attributes, 0);
    if (!error) error = posix_spawnattr_setflags(&attributes, POSIX_SPAWN_SETPGROUP);
    pid_t child;
    char *argv[] = {"sh", "-c", (char *)command, NULL};
    if (!error) error = posix_spawn(&child, "/bin/sh", NULL, &attributes, argv, environ);
    posix_spawnattr_destroy(&attributes);
    if (error) return -1;
    int status;
    // Short commands end quickly; poll a long one every 10 ms.
    long delay_ns = 100000;
    for (;;) {
        pid_t waited = waitpid(child, &status, WNOHANG);
        if (waited == child) return status;
        if (waited < 0 && errno != EINTR) return -1;
        if (_lfortran_cell_interrupt_requested()) {
            // The unreaped leader keeps the group id ours.
            kill(-child, SIGKILL);
            while (waitpid(child, &status, 0) < 0 && errno == EINTR) {}
            *cancelled = true;
            return -1;
        }
        const struct timespec delay = {0, delay_ns};
        nanosleep(&delay, NULL);
        if (delay_ns < 10000000) delay_ns *= 2;
    }
}
#endif

LFORTRAN_API int _lfortran_exec_command(fchar *cmd, int64_t len) {
    char *c_cmd = internal_malloc(sizeof(char) * (len + 1));

    copy_fchar_to_char(cmd, len, c_cmd);
    _lfortran_flush(-1, NULL, NULL, 0);

    int result;
#if !defined(_WIN32) && !defined(COMPILE_TO_WASM)
    bool cancelled = false;
    result = interrupt_armed() ? execute_cancellable_command(c_cmd, &cancelled)
        : system(c_cmd);
    internal_free(c_cmd);
    if (cancelled) _lfortran_stop_if_interrupted();
#else
    result = system(c_cmd);
    internal_free(c_cmd);
#endif

    // On POSIX systems, system() returns a wait status, not the exit code directly.
    // Use WEXITSTATUS to extract the actual exit code.
#if defined(_WIN32) || defined(_WIN64) || defined(COMPILE_TO_WASM)
    return result;
#else
    if (WIFEXITED(result)) {
        return WEXITSTATUS(result);
    }
    return result;
#endif
}

// ============================================================================
// Namelist I/O Support
// ============================================================================
typedef struct {
    FILE *fp;
    char *data;
    int64_t elem_len;
    int64_t n_elems;
    int64_t elem_idx;
    int64_t pos;
    bool is_file;
    int delim;  
} nml_writer_t;

static void write_char(nml_writer_t *w, char c) {
    if (w->is_file) {
        fputc(c, w->fp);
        return;
    }

    if (w->elem_idx >= w->n_elems) return;

    char *dest = w->data + w->elem_idx * w->elem_len;

    if (c == '\n') {
        while (w->pos < w->elem_len) {
            dest[w->pos++] = ' ';
        }
        w->elem_idx++;
        w->pos = 0;
        return;
    }

    if (w->pos < w->elem_len) {
        dest[w->pos++] = c;
    }
}

static void write_str(nml_writer_t *w, const char *s) {
    while (*s) {
        write_char(w, *s++);
    }
}

// Group and object names in namelist output shall be in upper case
// (F2018 13.11.4.1); the descriptor keeps them lowercase for matching.
static void write_str_upper(nml_writer_t *w, const char *s) {
    while (*s) {
        write_char(w, (char)toupper((unsigned char)*s++));
    }
}

// Helper function to write a single namelist item value
static int64_t get_element_size(const lfortran_nml_item_t *item);

static int64_t get_item_stride(const lfortran_nml_item_t *item) {
    return item->stride > 0 ? item->stride : get_element_size(item);
}

// The position in memory, in elements, of the element `index` (0-based, array
// element order) of an array with the given extents and strides
static int64_t nml_memory_index(int32_t rank, const int64_t *shape,
                                const int64_t *dim_stride, int64_t index) {
    if (dim_stride == NULL) return index;
    int64_t position = 0;
    for (int32_t d = 0; d < rank; d++) {
        position += (index % shape[d]) * dim_stride[d];
        index /= shape[d];
    }
    return position;
}

typedef struct {
    char *data;
    int64_t len;
} lfortran_nml_str_desc_t;

static void write_nml_char_data(nml_writer_t *w, const char *str, int64_t len) {
    char delim_char = '\0';

    if (w->delim == 1) {
        delim_char = '\'';
    } else if (w->delim == 2) {
        delim_char = '"';
    }

    if (delim_char != '\0') {
        write_char(w, delim_char);
    }

    for (int64_t i = 0; i < len; i++) {
        if (delim_char != '\0' && str[i] == delim_char) {
            write_char(w, delim_char);
            write_char(w, delim_char);
        } else {
            write_char(w, str[i]);
        }
    }

    if (delim_char != '\0') {
        write_char(w, delim_char);
    }
}

static void write_nml_value(nml_writer_t *w, const lfortran_nml_item_t *item, int64_t index) {
    char buf[128];
    void *ptr = (char*)item->data + get_item_stride(item) *
        nml_memory_index(item->rank, item->shape, item->dim_stride, index);

    switch (item->type) {
        case LFORTRAN_NML_INT1:
            snprintf(buf, sizeof(buf), "%d", *(int8_t*)ptr);
            write_str(w, buf);
            break;

        case LFORTRAN_NML_INT2:
            snprintf(buf, sizeof(buf), "%d", *(int16_t*)ptr);
            write_str(w, buf);
            break;

        case LFORTRAN_NML_INT4:
            snprintf(buf, sizeof(buf), "%d", *(int32_t*)ptr);
            write_str(w, buf);
            break;

        case LFORTRAN_NML_INT8:
            snprintf(buf, sizeof(buf), "%" PRId64, *(int64_t*)ptr);
            write_str(w, buf);
            break;

        case LFORTRAN_NML_INT16: {
            lf_int128 v128;
            memcpy(v128.bytes, ptr, 16);
            lf_i128_to_decimal(buf, sizeof(buf), v128);
            write_str(w, buf);
            break;
        }

        case LFORTRAN_NML_REAL4:
            lf_c_snprintf(buf, sizeof(buf), "%.8E", *(float*)ptr);
            write_str(w, buf);
            break;

        case LFORTRAN_NML_REAL8:
            lf_c_snprintf(buf, sizeof(buf), "%.16E", *(double*)ptr);
            write_str(w, buf);
            break;

        case LFORTRAN_NML_LOGICAL1:
        case LFORTRAN_NML_LOGICAL2:
        case LFORTRAN_NML_LOGICAL4:
        case LFORTRAN_NML_LOGICAL8: {
            bool val = false;
            if (item->type == LFORTRAN_NML_LOGICAL1) val = *(int8_t*)ptr != 0;
            else if (item->type == LFORTRAN_NML_LOGICAL2) val = *(int16_t*)ptr != 0;
            else if (item->type == LFORTRAN_NML_LOGICAL4) val = *(int32_t*)ptr != 0;
            else val = *(int64_t*)ptr != 0;

            // As for list-directed output, logicals are T or F 
            write_str(w, val ? "T" : "F");
            break;
        }

        case LFORTRAN_NML_COMPLEX4: {
            struct _lfortran_complex_32 *c = ptr;
            lf_c_snprintf(buf, sizeof(buf), "(%.8E,%.8E)", c->re, c->im);
            write_str(w, buf);
            break;
        }

        case LFORTRAN_NML_COMPLEX8: {
            struct _lfortran_complex_64 *c = ptr;
            lf_c_snprintf(buf, sizeof(buf), "(%.16E,%.16E)", c->re, c->im);
            write_str(w, buf);
            break;
        }

        case LFORTRAN_NML_CHAR: {
            write_nml_char_data(w, (const char*)ptr, item->elem_len);
            break;
        }

        case LFORTRAN_NML_CHAR_DESC: {
            const lfortran_nml_str_desc_t *desc = (const lfortran_nml_str_desc_t*)ptr;
            int64_t len = item->elem_len > 0 ? item->elem_len : desc->len;
            if (desc->data && len > 0) {
                write_nml_char_data(w, desc->data, len);
            } else {
                write_nml_char_data(w, "", 0);
            }
            break;
        }

        case LFORTRAN_NML_CHAR_ARRAY_DESC: {
            const lfortran_nml_str_desc_t *desc = (const lfortran_nml_str_desc_t*)item->data;
            int64_t len = item->elem_len > 0 ? item->elem_len : desc->len;
            if (desc->data && len > 0) {
                int64_t stride = item->stride > 0 ? item->stride : len;
                int64_t elem_offset = stride *
                    nml_memory_index(item->rank, item->shape, item->dim_stride, index);
                write_nml_char_data(w, desc->data + elem_offset, len);
            } else {
                write_nml_char_data(w, "", 0);
            }
            break;
        }
    }
}

// Helper to compute total array size
static int64_t compute_array_size(const lfortran_nml_item_t *item) {
    if (item->rank == 0) return 1;
    int64_t size = 1;
    for (int32_t i = 0; i < item->rank; i++) {
        size *= item->shape[i];
    }
    return size;
}

// Helper to compute element size in bytes
static int64_t get_element_size(const lfortran_nml_item_t *item) {
    switch (item->type) {
        case LFORTRAN_NML_INT1:
        case LFORTRAN_NML_LOGICAL1:
            return 1;
        case LFORTRAN_NML_INT2:
        case LFORTRAN_NML_LOGICAL2:
            return 2;
        case LFORTRAN_NML_INT4:
        case LFORTRAN_NML_LOGICAL4:
        case LFORTRAN_NML_REAL4:
            return 4;
        case LFORTRAN_NML_INT8:
        case LFORTRAN_NML_LOGICAL8:
        case LFORTRAN_NML_REAL8:
            return 8;
        case LFORTRAN_NML_INT16:
            return 16;
        case LFORTRAN_NML_COMPLEX4:
            return sizeof(struct _lfortran_complex_32);
        case LFORTRAN_NML_COMPLEX8:
            return sizeof(struct _lfortran_complex_64);
        case LFORTRAN_NML_CHAR:
        case LFORTRAN_NML_CHAR_ARRAY_DESC:
            return item->elem_len;
        case LFORTRAN_NML_CHAR_DESC:
            return (int64_t)sizeof(lfortran_nml_str_desc_t);
        default:
            return 0;
    }
}

static void write_nml_item_values(nml_writer_t *w, const lfortran_nml_item_t *item) {
    int64_t total = compute_array_size(item);
    for (int64_t j = 0; j < total; j++) {
        if (j > 0) write_char(w, ',');
        write_nml_value(w, item, j);
    }
}

// Write an item nested in arrays of a derived type once per element of the
// enclosing arrays, as `x(i,...)%inner(j,...)%a=...`
static void write_nml_nested_item(nml_writer_t *w, const lfortran_nml_item_t *item) {
    int64_t total = 1;
    for (int32_t l = 0; l < item->n_levels; l++) {
        for (int32_t d = 0; d < item->levels[l].rank; d++) {
            total *= item->levels[l].shape[d];
        }
    }
    char buf[32];
    for (int64_t k = 0; k < total; k++) {
        // The innermost level varies fastest, and within a level the
        // first subscript varies fastest (array element order)
        lfortran_nml_item_t elem = *item;
        int64_t inner = total;
        write_str(w, "  ");
        for (int32_t l = 0; l < item->n_levels; l++) {
            const lfortran_nml_level_t *level = &item->levels[l];
            int64_t size = 1;
            for (int32_t d = 0; d < level->rank; d++) {
                size *= level->shape[d];
            }
            inner /= size;
            int64_t idx = (k / inner) % size;
            elem.data = (char*)elem.data + level->stride *
                nml_memory_index(level->rank, level->shape, level->dim_stride, idx);
            write_str_upper(w, level->name);
            write_char(w, '(');
            for (int32_t d = 0; d < level->rank; d++) {
                if (d > 0) write_char(w, ',');
                snprintf(buf, sizeof(buf), "%" PRId64,
                    idx % level->shape[d] + level->lbound[d]);
                write_str(w, buf);
                idx /= level->shape[d];
            }
            write_char(w, ')');
        }
        write_str_upper(w, item->name);
        write_char(w, '=');
        write_nml_item_values(w, &elem);
        write_char(w, '\n');
    }
}

static void namelist_write_impl(nml_writer_t *w,
                         const lfortran_nml_group_t *group)
{
    write_str(w, " &");
    write_str_upper(w, group->group_name);
    write_char(w, '\n');

    for (int32_t i = 0; i < group->n_items; i++) {
        const lfortran_nml_item_t *item = &group->items[i];

        if (item->n_levels == 1 && item->rank == 0) {
            const lfortran_nml_level_t *level = &item->levels[0];
            lfortran_nml_item_t flat = *item;
            flat.rank = level->rank;
            flat.shape = level->shape;
            flat.lbound = level->lbound;
            flat.stride = level->stride;
            flat.dim_stride = level->dim_stride;
            flat.n_levels = 0;
            flat.levels = NULL;
            write_str(w, "  ");
            write_str_upper(w, level->name);
            write_str_upper(w, item->name);
            write_char(w, '=');
            write_nml_item_values(w, &flat);
            write_char(w, '\n');
            continue;
        }

        if (item->n_levels > 0) {
            write_nml_nested_item(w, item);
            continue;
        }

        write_str(w, "  ");
        write_str_upper(w, item->name);
        write_char(w, '=');
        write_nml_item_values(w, item);
        write_char(w, '\n');
    }

    write_str(w, " /\n");
}

// A null statement DELIM keeps the unit mode. Otherwise none/apostrophe/quote
// select the mode for this write only and do not change the unit.
// Returns -1 after reporting a value that is none of those three.
static int nml_write_delim(const char *delim, int64_t delim_len,
        int unit_delim, int32_t *iostat)
{
    if (delim == NULL) {
        return unit_delim;
    }
    if (fortran_str_eq(delim, delim_len, "none")) {
        return 0;
    }
    if (fortran_str_eq(delim, delim_len, "apostrophe")) {
        return 1;
    }
    if (fortran_str_eq(delim, delim_len, "quote")) {
        return 2;
    }
    if (iostat) {
        *iostat = LFORTRAN_IOSTAT_NML_INVALID_DELIM;
        return -1;
    }
    fprintf(stderr,
        "Runtime Error: DELIM specifier in namelist WRITE has invalid value '%.*s'\n",
        delim_len > 0 ? (int)delim_len : 0, delim);
    error_exit();
}

LFORTRAN_API void _lfortran_namelist_write(
    int32_t unit_num,
    int32_t *iostat,
    const lfortran_nml_group_t *group,
    const char *delim,
    int64_t delim_len)
{
    bool unit_file_bin;
    int access_id;
    bool write_access;
    int unit_delim;
    int decimal_mode;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, NULL, &write_access, &unit_delim, NULL, NULL, NULL, &decimal_mode, NULL, NULL, NULL);

    if (filep && !write_access) {
        if (iostat) {
            *iostat = 5003;
            return;
        } else {
            fprintf(stderr, "Runtime Error: Write not allowed on unit %d\n", unit_num);
            error_exit();
        }
    }

    if (!filep) {
        filep = stdout;
    }

    if (unit_file_bin) {
        if (iostat) {
            *iostat = 5001;
            return;
        } else {
            fprintf(stderr, "Runtime Error: Namelist I/O requires formatted file\n");
            error_exit();
        }
    }

    int delim_mode = nml_write_delim(delim, delim_len, unit_delim, iostat);
    if (delim_mode < 0) {
        return;
    }

    nml_writer_t w;
    memset(&w, 0, sizeof(w));

    w.fp = filep;
    w.is_file = true;
    w.delim = delim_mode;

    begin_file_write(unit_num, filep, true);
    namelist_write_impl(&w, group);

    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_namelist_write_str_array(
    char *data,
    int64_t elem_len,
    int64_t n_elems,
    int32_t *iostat,
    const lfortran_nml_group_t *group,
    const char *delim,
    int64_t delim_len)
{
    int delim_mode = nml_write_delim(delim, delim_len, 0, iostat);
    if (delim_mode < 0) {
        return;
    }

    nml_writer_t w;
    memset(&w, 0, sizeof(w));

    w.data = data;
    w.elem_len = elem_len;
    w.n_elems = n_elems;
    w.elem_idx = 0;
    w.pos = 0;

    w.is_file = false;
    w.delim = delim_mode; 

    namelist_write_impl(&w, group);

    while (w.elem_idx < w.n_elems) {
        char *dest = w.data + w.elem_idx * w.elem_len;

        for (int64_t i = 0; i < w.elem_len; i++) {
            dest[i] = ' ';
        }

        w.elem_idx++;
    }

    if (iostat) *iostat = 0;
}

typedef struct {
    FILE *fp;
    const char *data;
    int64_t data_len;
    int64_t offset;
    // For character array internal files
    int64_t elem_len;   // Length of each element
    int64_t n_elems;    // Number of elements
    int64_t elem_idx;   // Current element index
    bool is_array;      // True if reading from character array
} nml_reader_t;

// Helper to read a line from a buffer (internal file)
static int64_t nml_getline_from_buffer(char **line_buf, size_t *line_len,
                                       const char *src, int64_t src_len,
                                       int64_t *offset) {
    if (*offset >= src_len) return -1;

    int64_t start = *offset;
    int64_t end = start;
    while (end < src_len && src[end] != '\n') end++;

    int64_t len = end - start;
    if ((size_t)(len + 2) > *line_len) {
        *line_len = (size_t)(len + 2);
        *line_buf = (char*)internal_realloc(*line_buf, *line_len);
    }

    memcpy(*line_buf, src + start, (size_t)len);
    (*line_buf)[len] = '\0';

    if (end < src_len && src[end] == '\n') end++;
    *offset = end;
    return len;
}

// Helper to read a line from a character array (each element is a record)
static int64_t nml_getline_from_array(char **line_buf, size_t *line_len,
                                      const char *data, int64_t elem_len,
                                      int64_t n_elems, int64_t *elem_idx) {
    if (*elem_idx >= n_elems) return -1;

    // Get pointer to current element
    const char *elem = data + (*elem_idx * elem_len);

    // Find the actual length (trim trailing spaces/nulls)
    int64_t len = elem_len;
    while (len > 0 && (elem[len-1] == ' ' || elem[len-1] == '\0')) {
        len--;
    }

    // Allocate buffer if needed
    if ((size_t)(len + 2) > *line_len) {
        *line_len = (size_t)(len + 2);
        *line_buf = (char*)internal_realloc(*line_buf, *line_len);
    }

    // Copy element data
    memcpy(*line_buf, elem, (size_t)len);
    (*line_buf)[len] = '\0';

    (*elem_idx)++;
    return len;
}

static int64_t nml_getline(nml_reader_t *reader, char **line_buf, size_t *line_len) {
    if (reader->fp) {
        return lfortran_getline(line_buf, line_len, reader->fp);
    }
    if (reader->is_array) {
        return nml_getline_from_array(line_buf, line_len, reader->data,
                                      reader->elem_len, reader->n_elems,
                                      &reader->elem_idx);
    }
    return nml_getline_from_buffer(line_buf, line_len, reader->data,
                                   reader->data_len, &reader->offset);
}

// Helper to skip whitespace and comments
static void skip_whitespace_nml(nml_reader_t *reader, char **line_buf, char **line_ptr,
                                size_t *line_len, int64_t *read_len) {
    while (1) {
        // Skip spaces in current line
        while (*line_ptr && **line_ptr && isspace(**line_ptr)) {
            (*line_ptr)++;
        }

        // Check for comment
        if (*line_ptr && **line_ptr == '!') {
            // Skip rest of line
            *line_ptr = NULL;
        }

        // If we need a new line, read it
        if (!*line_ptr || !**line_ptr) {
            *read_len = nml_getline(reader, line_buf, line_len);
            if (*read_len == -1) {
                *line_ptr = NULL;
                return;
            }
            *line_ptr = *line_buf;
            continue;
        }

        break;
    }
}
// Helper to append one character to a dynamically growing namelist token buffer
static bool nml_token_push(char **buf, size_t *cap, size_t *pos, char ch) {
    if (*pos + 1 >= *cap) {
        size_t new_cap = (*cap) * 2;
        char *new_buf = (char*)internal_realloc(*buf, new_cap);
        if (!new_buf) {
            return false;
        }
        *buf = new_buf;
        *cap = new_cap;
    }
    (*buf)[(*pos)++] = ch;
    return true;
}

// Helper to read a token (word or operator)
static char* read_token_nml(nml_reader_t *reader, char **line_buf, char **line_ptr,
                            size_t *line_len, int64_t *read_len, bool *is_quoted) {
    if (is_quoted) *is_quoted = false;
    skip_whitespace_nml(reader, line_buf, line_ptr, line_len, read_len);
    if (!*line_ptr || !**line_ptr) return NULL;

    size_t cap = 256;
    char *token = (char*)internal_malloc(cap);
    if (!token) return NULL;
    size_t pos = 0;

    // Check for special single-char tokens
    if (**line_ptr == '&' || **line_ptr == '$' || **line_ptr == '/' ||
        **line_ptr == '=' || **line_ptr == ',') {
        token[pos++] = **line_ptr;
        (*line_ptr)++;
        token[pos] = '\0';
        return token;
    }

    // Check for quoted string
    if (**line_ptr == '\'' || **line_ptr == '"') {
        if (is_quoted) *is_quoted = true;
        char quote = **line_ptr;
        (*line_ptr)++;
        while (**line_ptr) {
            if (**line_ptr == quote) {
                (*line_ptr)++;
                // Check for doubled quote (escape sequence)
                if (**line_ptr == quote) {
                    // Doubled quote: add one quote and continue
                    if (!nml_token_push(&token, &cap, &pos, quote)) {
                        internal_free(token);
                        return NULL;
                    }
                    (*line_ptr)++;
                } else {
                    // End of string
                    break;
                }
            } else {
                if (!nml_token_push(&token, &cap, &pos, **line_ptr)) {
                    internal_free(token);
                    return NULL;
                }
                (*line_ptr)++;
            }
        }
        token[pos] = '\0';
        return token;
    }

    // Read alphanumeric token
    // Special handling for parenthesized expressions (e.g., complex numbers)
    if (**line_ptr == '(') {
        // Starts with '(' - read entire parenthesized expression like (1.5,-2.3)
        int paren_depth = 0;
        do {
            if (**line_ptr == '(') paren_depth++;
            if (**line_ptr == ')') paren_depth--;
            if (!nml_token_push(&token, &cap, &pos, **line_ptr)) {
                internal_free(token);
                return NULL;
            }
            (*line_ptr)++;
        } while (**line_ptr && paren_depth > 0);
    }

    // Regular token - read alphanumeric, underscore, dot, plus, minus, star
    while (**line_ptr && (isalnum((unsigned char)**line_ptr) || **line_ptr == '_' ||
           **line_ptr == '.' || **line_ptr == '+' || **line_ptr == '-' ||
           **line_ptr == '*' || **line_ptr == '%')) {
        if (!nml_token_push(&token, &cap, &pos, **line_ptr)) {
            internal_free(token);
            return NULL;
        }
        (*line_ptr)++;
    }

    // Continue reading subscripts and trailing component selectors
    // (e.g. "arr(2,3)", "arr(1)%comp", "arr(1)%a(2)", "3*(1.0,2.0)")
    while (**line_ptr == '(' || **line_ptr == '%') {
        if (**line_ptr == '(') {
            int paren_depth = 0;
            do {
                if (**line_ptr == '(') paren_depth++;
                else if (**line_ptr == ')') paren_depth--;
                if (!nml_token_push(&token, &cap, &pos, **line_ptr)) {
                    internal_free(token);
                    return NULL;
                }
                (*line_ptr)++;
            } while (**line_ptr && paren_depth > 0);
        } else {
            while (**line_ptr && (isalnum((unsigned char)**line_ptr) ||
                   **line_ptr == '_' || **line_ptr == '%')) {
                if (!nml_token_push(&token, &cap, &pos, **line_ptr)) {
                    internal_free(token);
                    return NULL;
                }
                (*line_ptr)++;
            }
        }
    }

    token[pos] = '\0';
    return token;
}

// Helper to check if what follows in the buffer looks like a new variable assignment
// (identifier followed by '='). Returns true if we should stop reading values.
// Returns false and sets *end_of_record if the identifier is followed only by
// blanks or a comment, so that the '=' may be on a later record.
static bool scan_next_is_assignment(char *line_ptr, char **end_of_record) {
    *end_of_record = NULL;
    if (!line_ptr || !*line_ptr) return false;
    
    char *ptr = line_ptr;
    
    // Skip whitespace
    while (*ptr && (*ptr == ' ' || *ptr == '\t')) ptr++;
    
    if (!*ptr) return false;
    
    // Check for terminator - not an assignment
    if (*ptr == '/' || *ptr == '&' || *ptr == '$') return false;
    
    // Must start with alpha or underscore to be an identifier
    if (!isalpha((unsigned char)*ptr) && *ptr != '_') return false;
    
    // Skip identifier segments and optional subscripts (e.g. arr(1)%comp(2))
    while (*ptr) {
        if (isalnum((unsigned char)*ptr) || *ptr == '_' || *ptr == '%') {
            ptr++;
        } else if (*ptr == '(') {
            int depth = 1;
            ptr++;
            while (*ptr && depth > 0) {
                if (*ptr == '(') depth++;
                else if (*ptr == ')') depth--;
                ptr++;
            }
            if (depth != 0) return false;
        } else {
            break;
        }
    }
    
    // Skip whitespace
    while (*ptr && isspace((unsigned char)*ptr)) ptr++;
    
    if (!*ptr || *ptr == '!') {
        *end_of_record = ptr;
        return false;
    }

    // Check if followed by '='
    return (*ptr == '=');
}

// Like scan_next_is_assignment, but the end of a record acts as a blank, so
// the '=' may follow on a later record. The records needed to decide are
// appended to the current one (after a blank), so no input is lost.
static bool peek_next_is_assignment(nml_reader_t *reader, char **line_buf, char **line_ptr,
                                    size_t *line_len, int64_t *read_len) {
    char *end_of_record;
    while (1) {
        if (scan_next_is_assignment(*line_ptr, &end_of_record)) return true;
        if (!end_of_record) return false;
        char *next_buf = NULL;
        size_t next_len = 0;
        int64_t n = nml_getline(reader, &next_buf, &next_len);
        if (n == -1) {
            internal_free(next_buf);
            return false;
        }
        size_t keep = (size_t)(end_of_record - *line_ptr);
        size_t new_len = keep + 1 + (size_t)n + 1;
        char *new_buf = (char*)internal_malloc(new_len);
        memcpy(new_buf, *line_ptr, keep);
        new_buf[keep] = ' ';
        memcpy(new_buf + keep + 1, next_buf, (size_t)n);
        new_buf[new_len - 1] = '\0';
        internal_free(next_buf);
        internal_free(*line_buf);
        *line_buf = new_buf;
        *line_ptr = new_buf;
        *line_len = new_len;
        *read_len = (int64_t)(new_len - 1);
    }
}

// Helper to convert string to lowercase
static void to_lowercase(char *str) {
    for (int i = 0; str[i]; i++) {
        str[i] = tolower(str[i]);
    }
}

// Helper to split a parenthesized complex namelist token "(re, im)"
static bool split_nml_complex(const char *value_str, char *re_buf, size_t re_cap,
                              char *im_buf, size_t im_cap) {
    const char *start = strchr(value_str, '(');
    const char *end = strchr(value_str, ')');
    if (!start || !end || end <= start) return false;
    const char *re_start = start + 1;
    const char *comma = strchr(re_start, ',');
    if (!comma || comma >= end) return false;

    while (re_start < comma && isspace((unsigned char)*re_start)) re_start++;
    const char *re_end = comma;
    while (re_end > re_start && isspace((unsigned char)re_end[-1])) re_end--;
    size_t re_len = (size_t)(re_end - re_start);
    if (re_len == 0 || re_len >= re_cap) return false;
    memcpy(re_buf, re_start, re_len);
    re_buf[re_len] = '\0';

    const char *im_start = comma + 1;
    while (im_start < end && isspace((unsigned char)*im_start)) im_start++;
    const char *im_end = end;
    while (im_end > im_start && isspace((unsigned char)im_end[-1])) im_end--;
    size_t im_len = (size_t)(im_end - im_start);
    if (im_len == 0 || im_len >= im_cap) return false;
    memcpy(im_buf, im_start, im_len);
    im_buf[im_len] = '\0';

    return true;
}

// Helper to parse a value into a namelist item at a byte offset from item->data
static void parse_nml_value(const char *value_str, lfortran_nml_item_t *item,
                            int64_t base_offset, int64_t byte_offset) {
    void *ptr = (char*)item->data + byte_offset;
    switch (item->type) {
        case LFORTRAN_NML_INT1:
            *(int8_t*)ptr = (int8_t)atoi(value_str);
            break;
        case LFORTRAN_NML_INT2:
            *(int16_t*)ptr = (int16_t)atoi(value_str);
            break;
        case LFORTRAN_NML_INT4:
            *(int32_t*)ptr = (int32_t)atoi(value_str);
            break;
        case LFORTRAN_NML_INT8:
            *(int64_t*)ptr = (int64_t)atoll(value_str);
            break;
        case LFORTRAN_NML_INT16: {
            lf_int128 v128;
            if (lf_i128_from_decimal(value_str, strlen(value_str), &v128) == 0) {
                memcpy(ptr, v128.bytes, 16);
            }
            break;
        }
        case LFORTRAN_NML_REAL4: {
            float v = 0.0f;
            if (parse_fortran_float(value_str, &v)) {
                *(float*)ptr = v;
            } else if (!starts_with_hex_prefix(value_str)) {
                *(float*)ptr = (float)lf_c_atof(value_str);
            }
            break;
        }
        case LFORTRAN_NML_REAL8: {
            double v = 0.0;
            if (parse_fortran_double(value_str, &v)) {
                *(double*)ptr = v;
            } else if (!starts_with_hex_prefix(value_str)) {
                *(double*)ptr = lf_c_atof(value_str);
            }
            break;
        }
        case LFORTRAN_NML_LOGICAL1:
        case LFORTRAN_NML_LOGICAL2:
        case LFORTRAN_NML_LOGICAL4:
        case LFORTRAN_NML_LOGICAL8: {
            char lower[32];
            strncpy(lower, value_str, 31);
            lower[31] = '\0';
            to_lowercase(lower);
            bool val = (strstr(lower, "t") != NULL || strstr(lower, "1") != NULL);
            if (item->type == LFORTRAN_NML_LOGICAL1) *(int8_t*)ptr = val ? 1 : 0;
            else if (item->type == LFORTRAN_NML_LOGICAL2) *(int16_t*)ptr = val ? 1 : 0;
            else if (item->type == LFORTRAN_NML_LOGICAL4) *(int32_t*)ptr = val ? 1 : 0;
            else if (item->type == LFORTRAN_NML_LOGICAL8) *(int64_t*)ptr = val ? 1 : 0;
            break;
        }
        case LFORTRAN_NML_COMPLEX4: {
            struct _lfortran_complex_32 *c = (struct _lfortran_complex_32*)ptr;
            char re_buf[128], im_buf[128];
            if (split_nml_complex(value_str, re_buf, sizeof(re_buf),
                                  im_buf, sizeof(im_buf))) {
                float re = 0.0f, im = 0.0f;
                if (parse_fortran_float(re_buf, &re) &&
                        parse_fortran_float(im_buf, &im)) {
                    c->re = re;
                    c->im = im;
                }
            }
            break;
        }
        case LFORTRAN_NML_COMPLEX8: {
            struct _lfortran_complex_64 *c = (struct _lfortran_complex_64*)ptr;
            char re_buf[128], im_buf[128];
            if (split_nml_complex(value_str, re_buf, sizeof(re_buf),
                                  im_buf, sizeof(im_buf))) {
                double re = 0.0, im = 0.0;
                if (parse_fortran_double(re_buf, &re) &&
                        parse_fortran_double(im_buf, &im)) {
                    c->re = re;
                    c->im = im;
                }
            }
            break;
        }
        case LFORTRAN_NML_CHAR: {
            char *str = (char*)ptr;
            int64_t val_len = (int64_t)strlen(value_str);
            int64_t copy_len = val_len < item->elem_len ? val_len : item->elem_len;
            if (copy_len > 0) {
                memcpy(str, value_str, (size_t)copy_len);
            }
            if (item->elem_len > copy_len) {
                memset(str + copy_len, ' ', (size_t)(item->elem_len - copy_len));
            }
            break;
        }
        case LFORTRAN_NML_CHAR_DESC: {
            lfortran_nml_str_desc_t *desc = (lfortran_nml_str_desc_t*)ptr;
            if (desc->data) {
                int64_t dst_len = item->elem_len > 0 ? item->elem_len : desc->len;
                int64_t val_len = (int64_t)strlen(value_str);
                int64_t copy_len = val_len < dst_len ? val_len : dst_len;
                if (copy_len > 0) {
                    memcpy(desc->data, value_str, (size_t)copy_len);
                }
                if (dst_len > copy_len) {
                    memset(desc->data + copy_len, ' ', (size_t)(dst_len - copy_len));
                }
            }
            break;
        }
        case LFORTRAN_NML_CHAR_ARRAY_DESC: {
            lfortran_nml_str_desc_t *desc =
                (lfortran_nml_str_desc_t*)((char*)item->data + base_offset);
            if (desc->data) {
                int64_t dst_len = item->elem_len > 0 ? item->elem_len : desc->len;
                int64_t leaf_offset = byte_offset - base_offset;
                char *str = desc->data + leaf_offset;
                int64_t val_len = (int64_t)strlen(value_str);
                int64_t copy_len = val_len < dst_len ? val_len : dst_len;
                if (copy_len > 0) {
                    memcpy(str, value_str, (size_t)copy_len);
                }
                if (dst_len > copy_len) {
                    memset(str + copy_len, ' ', (size_t)(dst_len - copy_len));
                }
            }
            break;
        }
    }
}

// Helper to parse repeat count (e.g., "5*0.0" -> count=5, *value_part="0.0")
// Returns 1 if repeat count found, 0 otherwise
static int parse_repeat_count(const char *token, int *count, const char **value_part) {
    const char *star = strchr(token, '*');
    if (!star) {
        return 0; // No repeat count
    }

    // Extract count before '*'
    *count = atoi(token);
    if (*count <= 0) {
        return 0; // Invalid count
    }

    // Point to value after '*'
    *value_part = star + 1;

    return 1;
}

// Parsed namelist designator (e.g. "arr(1:2)%comp(3)" ->
// clean_name="arr%comp", subs at positions 3 ("1:2)") and 8 ("3)"))
typedef struct {
    char *clean_name;
    size_t clean_len;
    int n_subs;
    size_t sub_pos[16];
    const char *sub_str[16];
} nml_designator_t;

static bool parse_nml_designator(const char *raw, nml_designator_t *des) {
    size_t raw_len = strlen(raw);
    des->clean_name = (char*)internal_malloc(raw_len + 1);
    des->clean_len = 0;
    des->n_subs = 0;
    if (!des->clean_name) return false;

    const char *p = raw;
    size_t out = 0;
    while (*p) {
        if (*p == '(') {
            if (des->n_subs >= 16) {
                return false;
            }
            des->sub_pos[des->n_subs] = out;
            des->sub_str[des->n_subs] = p + 1;
            des->n_subs++;
            int depth = 1;
            p++;
            while (*p && depth > 0) {
                if (*p == '(') depth++;
                else if (*p == ')') depth--;
                p++;
            }
            if (depth != 0) {
                return false;
            }
            if (*p != '\0' && *p != '%') {
                return false;
            }
        } else if (*p == ')') {
            return false;
        } else {
            des->clean_name[out++] = *p++;
        }
    }
    des->clean_name[out] = '\0';
    des->clean_len = out;
    return true;
}

// The elements of an array section, as 0-based starts, strides and counts
// per dimension (Fortran order)
typedef struct {
    int32_t rank;
    int64_t start[16];
    int64_t step[16];
    int64_t count[16];
} nml_section_t;

static void nml_full_section(int32_t rank, const int64_t *shape, nml_section_t *sec) {
    if (rank == 0) {
        sec->rank = 1;
        sec->start[0] = 0;
        sec->step[0] = 1;
        sec->count[0] = 1;
        return;
    }
    sec->rank = rank;
    for (int32_t d = 0; d < rank; d++) {
        sec->start[d] = 0;
        sec->step[d] = 1;
        sec->count[d] = shape[d];
    }
}

static int64_t nml_section_size(const nml_section_t *sec) {
    int64_t total = 1;
    for (int32_t d = 0; d < sec->rank; d++) {
        total *= sec->count[d];
    }
    return total;
}

static void nml_skip_blanks(const char **ptr) {
    while (**ptr == ' ' || **ptr == '\t') (*ptr)++;
}

// Parses an optional signed integer; returns true if one was found
static bool nml_parse_subscript_int(const char **ptr, int64_t *value) {
    nml_skip_blanks(ptr);
    char *end;
    long long v = strtoll(*ptr, &end, 10);
    if (end == *ptr) return false;
    *value = v;
    *ptr = end;
    nml_skip_blanks(ptr);
    return true;
}

// Helper to parse a subscript list such as "2,3)", "1,:)" or "2:5:2)" into
// the section it designates relative to `lbound` (defaults to 1 when NULL).
// Returns false if the subscripts are invalid or out of bounds.
static bool parse_nml_section(const char *subscripts, int32_t rank,
                              const int64_t *shape, const int64_t *lbound,
                              nml_section_t *sec) {
    const char *ptr = subscripts;
    if (rank <= 0 || rank > 16) return false;
    sec->rank = rank;
    int32_t n = 0;
    while (1) {
        if (n >= rank) return false;
        int64_t extent = shape[n];
        int64_t lb = lbound ? lbound[n] : 1;
        int64_t ub = lb + extent - 1;
        int64_t lo = 0, hi = 0, step = 1;
        bool has_lo = nml_parse_subscript_int(&ptr, &lo);
        if (*ptr == ':') {
            ptr++;
            if (!has_lo) lo = lb;
            if (!nml_parse_subscript_int(&ptr, &hi)) hi = ub;
            if (*ptr == ':') {
                ptr++;
                if (!nml_parse_subscript_int(&ptr, &step) || step == 0) return false;
            }
        } else if (has_lo) {
            hi = lo;
        } else {
            return false;
        }
        int64_t count = 0;
        if ((step > 0 && lo <= hi) || (step < 0 && lo >= hi)) {
            count = (hi - lo) / step + 1;
        }
        if (count > 0) {
            int64_t last = lo + (count - 1) * step;
            if (lo < lb || lo > ub || last < lb || last > ub) return false;
        }
        sec->start[n] = lo - lb;
        sec->step[n] = step;
        sec->count[n] = count;
        n++;
        if (*ptr == ',') {
            ptr++;
        } else if (*ptr == ')') {
            break;
        } else {
            return false;
        }
    }
    return n == rank;
}

// True if the subscript list (up to its closing parenthesis) has no ':'
static bool nml_is_element_subscript(const char *subscripts) {
    size_t len = strcspn(subscripts, ":)");
    return subscripts[len] == ')';
}

// Extension (GNU, DEC): the values after an array element designator, as in
// `v(3) = 1, 2, 3`, continue with the following elements of the same array.
// Extends the one-element section `sec` as far as compilers agree on the
// order: up to the end of the array if only the last subscript is not at its
// lower bound, and otherwise to the end of the first dimension whose subscript
// is not. Beyond that they continue in array element order (DEC, g77) or with
// the remaining rectangle (GFortran), so more values are an error.
static void nml_extend_element(const int64_t *shape, nml_section_t *sec) {
    for (int32_t d = 0; d < sec->rank; d++) {
        sec->count[d] = shape[d] - sec->start[d];
        if (sec->start[d] != 0) break;
    }
}

typedef struct {
    lfortran_nml_item_t *item;
    nml_section_t level_sec[16];
    nml_section_t leaf_sec;
} nml_matched_item_t;

// Match all namelist items targeted by `des` (exact item or derived-type prefix)
// and parse any attached subscripts against the corresponding level or leaf.
// Returns the number of matched items, or -1 if a subscript is invalid/OOB.
static int match_nml_designator(const lfortran_nml_group_t *group,
                                const nml_designator_t *des,
                                nml_matched_item_t *out) {
    int count = 0;
    for (int32_t i = 0; i < group->n_items; i++) {
        lfortran_nml_item_t *it = &group->items[i];
        if (it->n_levels < 0 || it->n_levels > 16) continue;

        size_t level_end[16];
        size_t full_len = 0;
        for (int32_t l = 0; l < it->n_levels; l++) {
            full_len += strlen(it->levels[l].name);
            level_end[l] = full_len;
        }
        full_len += strlen(it->name);

        if (full_len < des->clean_len) continue;

        char stack_buf[512];
        char *full_name = full_len < sizeof(stack_buf)
            ? stack_buf : (char*)internal_malloc(full_len + 1);
        if (!full_name) return -1;

        size_t pos = 0;
        for (int32_t l = 0; l < it->n_levels; l++) {
            size_t seg_len = strlen(it->levels[l].name);
            memcpy(full_name + pos, it->levels[l].name, seg_len);
            pos += seg_len;
        }
        size_t leaf_len = strlen(it->name);
        memcpy(full_name + pos, it->name, leaf_len);
        full_name[full_len] = '\0';

        bool matches = (strncmp(full_name, des->clean_name, des->clean_len) == 0) &&
                       (full_len == des->clean_len || full_name[des->clean_len] == '%');
        if (full_name != stack_buf) {
            internal_free(full_name);
        }
        if (!matches) continue;

        nml_matched_item_t *m = &out[count];
        m->item = it;
        for (int32_t l = 0; l < it->n_levels; l++) {
            nml_full_section(it->levels[l].rank, it->levels[l].shape, &m->level_sec[l]);
        }
        nml_full_section(it->rank, it->shape, &m->leaf_sec);
        bool leaf_is_element = false;

        for (int s = 0; s < des->n_subs; s++) {
            bool applied = false;
            for (int32_t l = 0; l < it->n_levels; l++) {
                if (des->sub_pos[s] == level_end[l]) {
                    if (!parse_nml_section(des->sub_str[s], it->levels[l].rank,
                                           it->levels[l].shape, it->levels[l].lbound,
                                           &m->level_sec[l])) {
                        return -1;
                    }
                    applied = true;
                    break;
                }
            }
            if (!applied && des->sub_pos[s] == full_len) {
                if (!parse_nml_section(des->sub_str[s], it->rank,
                                       it->shape, it->lbound, &m->leaf_sec)) {
                    return -1;
                }
                leaf_is_element = nml_is_element_subscript(des->sub_str[s]);
                applied = true;
            }
            if (!applied) {
                return -1;
            }
        }
        if (leaf_is_element) {
            bool one_parent = true;
            for (int32_t l = 0; l < it->n_levels; l++) {
                one_parent = one_parent && nml_section_size(&m->level_sec[l]) == 1;
            }
            if (one_parent) {
                nml_extend_element(it->shape, &m->leaf_sec);
            }
        }
        count++;
    }
    return count;
}

typedef struct {
    int start_item;
    int end_item;
    int cur_item;
    int level;           // -1 for root container, 0..n_levels-1 for derived-type array level
    bool is_leaf;
    nml_section_t sec;
    int64_t pos[16];
    int64_t elem_idx;
    int64_t total_elems;
    const int64_t *shape;
    const int64_t *dim_stride;
    int64_t stride;
    int64_t base_offset; // byte offset inherited from enclosing levels
    int64_t cur_offset;  // byte offset of the current element
} nml_iter_frame_t;

typedef struct {
    nml_matched_item_t *matched;
    int n_matched;
    nml_iter_frame_t frames[18]; // 1 root + up to 16 levels + 1 leaf
    int depth;                   // active stack depth; 0 when exhausted
    int64_t consumed;            // number of scalar effective items consumed
    int64_t total_count;         // total number of scalar effective items
} nml_value_iter_t;

static void nml_frame_update_offset(nml_iter_frame_t *f) {
    int64_t offset = 0;
    int64_t multiplier = 1;
    for (int32_t d = 0; d < f->sec.rank; d++) {
        if (f->dim_stride) multiplier = f->dim_stride[d];
        offset += (f->sec.start[d] + f->pos[d] * f->sec.step[d]) * multiplier;
        if (f->shape) multiplier *= f->shape[d];
    }
    f->cur_offset = f->base_offset + offset * f->stride;
}

static bool nml_iter_descend(nml_value_iter_t *it) {
    while (it->depth > 0) {
        nml_iter_frame_t *f = &it->frames[it->depth - 1];
        if (f->is_leaf) {
            if (f->elem_idx < f->total_elems) {
                return true;
            }
            int done_end = f->end_item;
            it->depth--;
            if (it->depth > 0) {
                it->frames[it->depth - 1].cur_item = done_end;
            }
            continue;
        }

        if (f->cur_item >= f->end_item) {
            f->elem_idx++;
            if (f->elem_idx < f->total_elems) {
                for (int32_t d = 0; d < f->sec.rank; d++) {
                    f->pos[d]++;
                    if (f->pos[d] < f->sec.count[d]) break;
                    f->pos[d] = 0;
                }
                nml_frame_update_offset(f);
                f->cur_item = f->start_item;
                continue;
            }
            int done_end = f->end_item;
            it->depth--;
            if (it->depth > 0) {
                it->frames[it->depth - 1].cur_item = done_end;
            }
            continue;
        }

        int next_level = f->level + 1;
        nml_matched_item_t *m = &it->matched[f->cur_item];
        if (next_level < m->item->n_levels) {
            const char *lvl_name = m->item->levels[next_level].name;
            int grp_end = f->cur_item + 1;
            while (grp_end < f->end_item &&
                   it->matched[grp_end].item->n_levels > next_level &&
                   strcmp(it->matched[grp_end].item->levels[next_level].name, lvl_name) == 0) {
                grp_end++;
            }
            int64_t total = nml_section_size(&m->level_sec[next_level]);
            if (total == 0) {
                f->cur_item = grp_end;
                continue;
            }
            nml_iter_frame_t *child = &it->frames[it->depth++];
            child->start_item = f->cur_item;
            child->end_item = grp_end;
            child->cur_item = f->cur_item;
            child->level = next_level;
            child->is_leaf = false;
            child->sec = m->level_sec[next_level];
            memset(child->pos, 0, sizeof(child->pos));
            child->elem_idx = 0;
            child->total_elems = total;
            child->shape = m->item->levels[next_level].shape;
            child->dim_stride = m->item->levels[next_level].dim_stride;
            child->stride = m->item->levels[next_level].stride;
            child->base_offset = f->cur_offset;
            nml_frame_update_offset(child);
        } else {
            int64_t total = nml_section_size(&m->leaf_sec);
            if (total == 0) {
                f->cur_item++;
                continue;
            }
            nml_iter_frame_t *child = &it->frames[it->depth++];
            child->start_item = f->cur_item;
            child->end_item = f->cur_item + 1;
            child->cur_item = f->cur_item;
            child->level = next_level;
            child->is_leaf = true;
            child->sec = m->leaf_sec;
            memset(child->pos, 0, sizeof(child->pos));
            child->elem_idx = 0;
            child->total_elems = total;
            child->shape = m->item->rank > 0 ? m->item->shape : NULL;
            child->dim_stride = m->item->rank > 0 ? m->item->dim_stride : NULL;
            child->stride = get_item_stride(m->item);
            child->base_offset = f->cur_offset;
            nml_frame_update_offset(child);
            return true;
        }
    }
    return false;
}

static void nml_value_iter_init(nml_value_iter_t *it, nml_matched_item_t *matched,
                                int n_matched) {
    it->matched = matched;
    it->n_matched = n_matched;
    it->consumed = 0;
    it->total_count = 0;
    for (int i = 0; i < n_matched; i++) {
        int64_t cnt = nml_section_size(&matched[i].leaf_sec);
        for (int32_t l = 0; l < matched[i].item->n_levels; l++) {
            cnt *= nml_section_size(&matched[i].level_sec[l]);
        }
        it->total_count += cnt;
    }
    if (n_matched == 0 || it->total_count == 0) {
        it->depth = 0;
        return;
    }
    nml_iter_frame_t *root = &it->frames[0];
    memset(root, 0, sizeof(*root));
    root->start_item = 0;
    root->end_item = n_matched;
    root->cur_item = 0;
    root->level = -1;
    root->is_leaf = false;
    root->sec.rank = 1;
    root->sec.count[0] = 1;
    root->total_elems = 1;
    root->base_offset = 0;
    root->cur_offset = 0;
    it->depth = 1;
    nml_iter_descend(it);
}

static bool nml_value_iter_advance(nml_value_iter_t *it) {
    if (it->depth == 0) return false;
    it->consumed++;
    nml_iter_frame_t *leaf = &it->frames[it->depth - 1];
    leaf->elem_idx++;
    if (leaf->elem_idx < leaf->total_elems) {
        for (int32_t d = 0; d < leaf->sec.rank; d++) {
            leaf->pos[d]++;
            if (leaf->pos[d] < leaf->sec.count[d]) break;
            leaf->pos[d] = 0;
        }
        nml_frame_update_offset(leaf);
        return true;
    }
    return nml_iter_descend(it);
}

// Reports a failed namelist READ. With IOSTAT= it sets *iostat to `code` and
// assigns the message to IOMSG= (when present); otherwise it terminates.
static void nml_read_error(int32_t *iostat, char *iomsg, int64_t iomsg_len,
                           int32_t code, const char *format, ...) {
    char msg[512];
    va_list args;
    va_start(args, format);
    vsnprintf(msg, sizeof(msg), format, args);
    va_end(args);
    if (iostat) {
        *iostat = code;
        if (iomsg != NULL && iomsg_len > 0) {
            _lfortran_copy_str_and_pad(iomsg, iomsg_len, msg, strlen(msg), 1);
        }
        return;
    }
    fprintf(stderr, "Runtime Error: %s\n", msg);
    error_exit();
}

// Returns: 0 = success, 1 = error, 2 = terminator found (caller should stop)
static int nml_read_values(nml_reader_t *reader, char **line_buf, char **line_ptr,
                           size_t *line_len, int64_t *read_len, nml_value_iter_t *it,
                           bool enforce_bounds, int32_t *iostat, char *iomsg,
                           int64_t iomsg_len) {
    if (it->depth == 0) {
        return 0;
    }
    while (it->depth > 0) {
        bool done = false;
        bool is_quoted = false;
        char *token = read_token_nml(reader, line_buf, line_ptr, line_len, read_len, &is_quoted);

        // Check for terminator or end of data
        if (!token || (!is_quoted && (strcmp(token, "/") == 0 || strcmp(token, "&") == 0 || strcmp(token, "$") == 0))) {
            if (token) internal_free(token);
            return 2;  // Signal that terminator was found (or end of data)
        }
        if (!is_quoted && strcmp(token, ",") == 0) {
            // A separator without a value before it: a null value, which
            // leaves the element unchanged
            internal_free(token);
            bool more = nml_value_iter_advance(it);
            skip_whitespace_nml(reader, line_buf, line_ptr, line_len, read_len);
            if (!more || peek_next_is_assignment(reader, line_buf, line_ptr, line_len, read_len)) {
                break;
            }
            continue;
        }

        // Check for repeat count (e.g., "5*0.0" or "2*'long string'")
        const char *value_str = NULL;
        char *owned_constant = NULL;
        int repeat_count = 1;
        if (!is_quoted && parse_repeat_count(token, &repeat_count, &value_str)) {
            // In r*c the constant c follows the '*' without blanks; a
            // character constant c is read as a delimited string
            if (value_str[0] == '\0' && *line_ptr &&
                    (**line_ptr == '\'' || **line_ptr == '"')) {
                owned_constant = read_token_nml(reader, line_buf, line_ptr,
                                                line_len, read_len, NULL);
                if (owned_constant) {
                    value_str = owned_constant;
                }
            }
            // Validate repeat count
            if (repeat_count <= 0) {
                internal_free(owned_constant);
                internal_free(token);
                internal_free(*line_buf);
                nml_read_error(iostat, iomsg, iomsg_len, 5014,  // LFORTRAN_IOSTAT_NML_INVALID_REPEAT
                    "Invalid repeat count %d in namelist", repeat_count);
                return 1;
            }
            // Check that repeat count doesn't overflow array bounds
            if (enforce_bounds && it->consumed + repeat_count > it->total_count) {
                internal_free(owned_constant);
                internal_free(token);
                internal_free(*line_buf);
                nml_read_error(iostat, iomsg, iomsg_len, 5015,  // LFORTRAN_IOSTAT_NML_INDEX_OUT_OF_BOUNDS
                    "Repeat count %d would exceed array bounds in namelist", repeat_count);
                return 1;
            }
            // Repeat count found - assign same value multiple times. The form
            // `r*` is r null values, which leave the elements unchanged.
            bool is_null = value_str[0] == '\0' && !owned_constant;
            for (int r = 0; r < repeat_count && it->depth > 0; r++) {
                nml_iter_frame_t *leaf = &it->frames[it->depth - 1];
                if (!is_null) {
                    parse_nml_value(value_str, it->matched[leaf->cur_item].item,
                                    leaf->base_offset, leaf->cur_offset);
                }
                if (!nml_value_iter_advance(it)) {
                    done = true;
                    break;
                }
            }
            internal_free(owned_constant);
        } else {
            // No repeat count - single value
            nml_iter_frame_t *leaf = &it->frames[it->depth - 1];
            parse_nml_value(token, it->matched[leaf->cur_item].item,
                            leaf->base_offset, leaf->cur_offset);
            if (!nml_value_iter_advance(it)) {
                done = true;
            }
        }

        internal_free(token);

        // Check for comma or end
        skip_whitespace_nml(reader, line_buf, line_ptr, line_len, read_len);
        if (*line_ptr && **line_ptr == ',') {
            (*line_ptr)++;
            // The end of a record after the comma acts as a blank, so the
            // next name-value subsequence can start on a later record
            skip_whitespace_nml(reader, line_buf, line_ptr, line_len, read_len);
            // After consuming the comma, check if the next thing looks like a new variable assignment
            // If so, stop reading values and let the main loop handle the new variable
            if (peek_next_is_assignment(reader, line_buf, line_ptr, line_len, read_len)) {
                break;
            }
        } else if (*line_ptr && (**line_ptr == '/' || **line_ptr == '&' || **line_ptr == '$')) {
            return 2;  // Found terminator
        } else {
            // No comma - check if the next thing looks like a new variable assignment
            if (peek_next_is_assignment(reader, line_buf, line_ptr, line_len, read_len)) {
                break;
            }
        }
        if (done) {
            break;
        }
    }

    return 0;
}

static bool nml_is_group_name_sep(char c) {
    unsigned char uc = (unsigned char)c;
    return uc == '\0' || isspace(uc) || uc == '/' || uc == '!' || uc == ',' ||
           uc == '&' || uc == '$';
}

static bool nml_ieq_n(const char *a, const char *b, size_t n) {
    for (size_t i = 0; i < n; i++) {
        if (tolower((unsigned char)a[i]) != tolower((unsigned char)b[i])) {
            return false;
        }
    }
    return true;
}

// Scan records from `reader` until the requested namelist group header
// (&group_name or legacy $group_name) is found outside comments, quoted
// strings, and earlier namelist groups. An earlier group is one whose header
// is the first nonblank text of a record or follows the end of another group;
// a '$' or '&' inside other text, as in "speed (m$s)", does not start a group
// and must not hide the groups after it. On success, leaves `*line_ptr`
// positioned immediately after the group name and returns true.
static bool nml_find_group(nml_reader_t *reader, char **line_buf, char **line_ptr,
                           size_t *line_len, int64_t *read_len,
                           const char *group_name) {
    size_t target_len = strlen(group_name);
    bool in_group = false;
    char group_delim = '\0';
    char in_quote = '\0';
    // Only blanks, ',' or ';' since the start of the record or the end of a
    // group. The end can also be that of a group that was not skipped: '/' or
    // &end.
    bool header_allowed = false;

    while ((*read_len = nml_getline(reader, line_buf, line_len)) != -1) {
        char *p = *line_buf;
        header_allowed = true;
        if (strncmp(p, "\xEF\xBB\xBF", 3) == 0) {
            p += 3;  // UTF-8 byte order mark
        }
        while (*p) {
            if (in_quote) {
                if (*p == in_quote) {
                    p++;
                    if (*p == in_quote) {
                        // Doubled quote inside character literal constant
                        p++;
                        continue;
                    }
                    in_quote = '\0';
                } else {
                    p++;
                }
                continue;
            }

            if (*p == '!') {
                // Comment extends to the end of the current record
                break;
            }

            if (in_group) {
                if (*p == '\'' || *p == '"') {
                    in_quote = *p++;
                    continue;
                }
                if (*p == '/') {
                    in_group = false;
                    header_allowed = true;
                    group_delim = '\0';
                    p++;
                    continue;
                }
                if (*p == '&') {
                    p++;
                    if (nml_ieq_n(p, "end", 3) &&
                            !isalnum((unsigned char)p[3]) && p[3] != '_') {
                        p += 3;
                        in_group = false;
                        header_allowed = true;
                        group_delim = '\0';
                    }
                    continue;
                }
                if (*p == '$' && group_delim == '$') {
                    p++;
                    if (nml_ieq_n(p, "end", 3) &&
                            !isalnum((unsigned char)p[3]) && p[3] != '_') {
                        p += 3;
                    }
                    in_group = false;
                    header_allowed = true;
                    group_delim = '\0';
                    continue;
                }
                p++;
                continue;
            }

            // Outside any namelist group
            if (*p == '&' || *p == '$') {
                char delim = *p++;
                if (isalpha((unsigned char)*p) || *p == '_') {
                    char *name_start = p;
                    p++;
                    while (isalnum((unsigned char)*p) || *p == '_' ||
                           (delim != '$' && *p == '$')) {
                        p++;
                    }
                    size_t name_len = (size_t)(p - name_start);
                    if (name_len == target_len &&
                            nml_ieq_n(name_start, group_name, target_len) &&
                            nml_is_group_name_sep(*p)) {
                        *line_ptr = p;
                        return true;
                    }
                    if (name_len == 3 && nml_ieq_n(name_start, "end", 3)) {
                        header_allowed = true;
                        continue;
                    }
                    in_group = header_allowed;
                    group_delim = delim;
                }
                header_allowed = false;
                continue;
            }

            if (!isspace((unsigned char)*p)) {
                header_allowed = *p == '/' ||
                    (header_allowed && (*p == ',' || *p == ';'));
            }
            p++;
        }
    }

    *line_ptr = NULL;
    return false;
}

static void namelist_read_impl(nml_reader_t *reader, int32_t *iostat, char *iomsg,
                               int64_t iomsg_len, lfortran_nml_group_t *group) {
    char *line_buf = NULL;
    char *line_ptr = NULL;
    size_t line_len = 0;
    int64_t read_len = 0;

    // Read and find group start
    char *token;
    bool found_group = nml_find_group(reader, &line_buf, &line_ptr, &line_len,
                                      &read_len, group->group_name);

    if (!found_group) {
        internal_free(line_buf);
        nml_read_error(iostat, iomsg, iomsg_len, -1,
            "End of file: namelist group '%s' not found", group->group_name);
        return;
    }

    // Parse name=value pairs
    while (1) {
        token = read_token_nml(reader, &line_buf, &line_ptr, &line_len, &read_len, NULL);
        if (!token) {
            internal_free(line_buf);
            nml_read_error(iostat, iomsg, iomsg_len, 5011, "Unexpected end of namelist");
            return;
        }

        // Check for terminator
        if (strcmp(token, "/") == 0) {
            internal_free(token);
            break;
        }
        if (strcmp(token, "&") == 0) {
            internal_free(token);
            token = read_token_nml(reader, &line_buf, &line_ptr, &line_len, &read_len, NULL);
            if (token) {
                to_lowercase(token);
                bool is_end = (strcmp(token, "end") == 0);
                internal_free(token);
                if (is_end) {
                    break;
                }
            }
            internal_free(line_buf);
            nml_read_error(iostat, iomsg, iomsg_len, 5011, "Unexpected end of namelist");
            return;
        }
        if (strcmp(token, "$") == 0) {
            internal_free(token);
            break;
        }

        // Skip comma separators (they're optional between assignments)
        if (strcmp(token, ",") == 0) {
            internal_free(token);
            continue;
        }

        // Parse designator (may include subscripts and component selectors,
        // e.g. "arr(2,3)", "arr(1)%comp", "arr(1:2)%a(1)")
        to_lowercase(token);
        char *name = token;

        nml_designator_t des;
        bool valid_des = parse_nml_designator(name, &des);
        if (!valid_des) {
            char err_name[256];
            snprintf(err_name, sizeof(err_name), "%s", name);
            internal_free(des.clean_name);
            internal_free(name);
            internal_free(line_buf);
            nml_read_error(iostat, iomsg, iomsg_len, 5015,  // LFORTRAN_IOSTAT_NML_INDEX_OUT_OF_BOUNDS
                "Array index out of bounds in namelist '%s'", err_name);
            return;
        }

        nml_matched_item_t *matched = NULL;
        if (group->n_items > 0) {
            matched = (nml_matched_item_t*)internal_malloc(
                (size_t)group->n_items * sizeof(nml_matched_item_t));
        }
        int matched_count = matched ? match_nml_designator(group, &des, matched) : 0;

        if (matched_count < 0) {
            char err_name[256];
            snprintf(err_name, sizeof(err_name), "%s", des.clean_name);
            internal_free(matched);
            internal_free(des.clean_name);
            internal_free(name);
            internal_free(line_buf);
            nml_read_error(iostat, iomsg, iomsg_len, 5015,  // LFORTRAN_IOSTAT_NML_INDEX_OUT_OF_BOUNDS
                "Array index out of bounds in namelist '%s'", err_name);
            return;
        }
        if (matched_count == 0) {
            char err_name[256];
            snprintf(err_name, sizeof(err_name), "%s", des.clean_name);
            internal_free(matched);
            internal_free(des.clean_name);
            internal_free(name);
            internal_free(line_buf);
            nml_read_error(iostat, iomsg, iomsg_len, 5012,
                "Unknown variable '%s' in namelist", err_name);
            return;
        }
        internal_free(des.clean_name);
        internal_free(name);

        // Expect '='
        token = read_token_nml(reader, &line_buf, &line_ptr, &line_len, &read_len, NULL);
        if (!token || strcmp(token, "=") != 0) {
            internal_free(matched);
            internal_free(token);
            internal_free(line_buf);
            nml_read_error(iostat, iomsg, iomsg_len, 5013, "Expected '=' in namelist");
            return;
        }
        internal_free(token);

        // The end of a record acts as a blank, so the values may start on
        // a later record. There is no value if '=' is followed by the end of
        // the group or the next name-value subsequence. A value separator
        // here ends a null value, like any other one without a value.
        skip_whitespace_nml(reader, &line_buf, &line_ptr, &line_len, &read_len);
        bool is_null_value = (!line_ptr || *line_ptr == '/' || *line_ptr == '&' ||
                              *line_ptr == '$' ||
                              peek_next_is_assignment(reader, &line_buf, &line_ptr, &line_len, &read_len));

        if (is_null_value) {
            internal_free(matched);
            continue;
        }

        nml_value_iter_t it;
        nml_value_iter_init(&it, matched, matched_count);
        int read_result = nml_read_values(reader, &line_buf, &line_ptr, &line_len, &read_len,
                            &it, true, iostat, iomsg, iomsg_len);
        internal_free(matched);
        if (read_result == 1) {
            return;  // Error occurred
        } else if (read_result == 2) {
            break;  // Terminator found, exit main loop
        }
    }

    internal_free(line_buf);
    if (iostat) *iostat = 0;
}

LFORTRAN_API void _lfortran_namelist_read(
    int32_t unit_num,
    int32_t *iostat,
    char *iomsg,
    int64_t iomsg_len,
    lfortran_nml_group_t *group)
{
    bool unit_file_bin;
    int access_id;
    int decimal_mode;
    bool read_access, write_access;
    FILE* filep = get_file_pointer_from_unit(unit_num, &unit_file_bin, &access_id, &read_access, &write_access, NULL, NULL, NULL, NULL, &decimal_mode, NULL, NULL, NULL);

    if (filep && !read_access) {
        nml_read_error(iostat, iomsg, iomsg_len, 5002,
            "Read not allowed on unit %d", unit_num);
        return;
    }

    if (!filep) {
        filep = stdin;
        use_stdin_char_mode();
    }

    if (unit_file_bin) {
        nml_read_error(iostat, iomsg, iomsg_len, 5001,
            "Namelist I/O requires formatted file");
        return;
    }

    nml_reader_t reader = {0};
    reader.fp = filep;
    namelist_read_impl(&reader, iostat, iomsg, iomsg_len, group);
    if (iostat && provided_stdin(filep) && stdin_status) {
        *iostat = input_end_status(filep);
    }
    if (unit_num != -1 && iostat && *iostat == -1) {
        struct UNIT_FILE *uf = find_unit(unit_num);
        if (uf && uf->access_id == 0) uf->after_endfile = true;
    }
}

LFORTRAN_API void _lfortran_namelist_read_str(
    const char *data,
    int64_t data_len,
    int32_t *iostat,
    char *iomsg,
    int64_t iomsg_len,
    lfortran_nml_group_t *group)
{
    nml_reader_t reader = {0};
    reader.data = data;
    reader.data_len = data_len;
    reader.offset = 0;
    reader.is_array = false;
    namelist_read_impl(&reader, iostat, iomsg, iomsg_len, group);
}

LFORTRAN_API void _lfortran_namelist_read_str_array(
    const char *data,
    int64_t elem_len,
    int64_t n_elems,
    int32_t *iostat,
    char *iomsg,
    int64_t iomsg_len,
    lfortran_nml_group_t *group)
{
    nml_reader_t reader = {0};
    reader.data = data;
    reader.elem_len = elem_len;
    reader.n_elems = n_elems;
    reader.elem_idx = 0;
    reader.is_array = true;
    namelist_read_impl(&reader, iostat, iomsg, iomsg_len, group);
}



/*
    Section below contains code for Run-Time Type Information (RTTI)
    implementation used by LFortran.

    For general runtime functions, please add them above this section. 
    Please do not add any unrelated changes below.
*/ 


/*
    =================================================================================
    
        `clang` like implementation of Run-Time Type Information (RTTI) based on
        the standard defined by the Itanium CXX ABI.

        Reference: https://itanium-cxx-abi.github.io/cxx-abi/abi.html#rtti

    =================================================================================
*/


// Compare equality of two type-info objects.
static inline bool
is_equal(const type_info* x, const type_info* y)
{
    return x == y;
}


/*
 * Checks inheritance chain of `dynamic_type` for `dst_type`.
 *
 * `dynamic_type` is the type-info object of the  current runtime type of the selector variable in
 * `select type`.
 * `dst_type` is the type-info object of the class specified in a `class is()` block.
 *
 * Our type-info object in LLVM looks like:
 *
 *     `@_Type_Info_circle = linkonce_odr unnamed_addr constant { i8*, i8* } {
 *         i8* getelementptr inbounds ([7 x i8], [7 x i8]* @_Name_circle, i32 0, i32 0),
 *         i8* bitcast ({ i8* }* @_Type_Info_shape to i8*)
 *      }, align 8`
 *
 * The `__si_class_type_info` struct portrays this layout, with field `__base_type == NULL` for
 * type-info objects of a base class.
 *
 * The search starts from the base class of `dynamic_type`, checks if it is non-null and compares
 * the type-info objects for equality. If they match, the search returns `true`, else continues
 * until a base class is encountered or the type-info objects match.
 *
 * If we reach a base class and it's type-info object does not match `dst_type`, the search stops
 * and we return `false`.
 *
 */
static inline bool
search_dst_type(const struct __si_class_type_info* dynamic_type,
                const struct __si_class_type_info* dst_type)
{    
    // Walk up the inheritance chain
    const __si_class_type_info* base_type = (const __si_class_type_info*) dynamic_type->__base_type;
    // Check each type for equality with `dst_type` until we reach a parent type
    while (base_type != NULL) {
        if (is_equal((const type_info*) base_type, (const type_info*) dst_type)) {
            return true;
        }
        base_type = (const __si_class_type_info*) base_type->__base_type;
    }

    return false;
}


/*
 * Checks whether `dst_type` is the same class as that of `static_ptr` or a parent of it.
 *
 * The function takes a pointer to the selector variable in `select type` - `static_ptr`, extracts
 * its runtime type information - `dynamic_type` from the vtable, and checks it's inheritance chain
 * for the class/type specified in a `class is()`/`type is()` block - `dst_type`.
 *
 * For a `type is()` block, we check the exact type. For `class is()`, the inheritance chain is
 * checked.
 *
 * Our vtable in LLVM looks like:
 *
 *     `@_VTable_circle = linkonce_odr unnamed_addr constant { [3 x i8*] } {
 *          [3 x i8*] [
 *            i8* null,
 *            i8* @_Type_Info_circle,
 *            i8* bitcast (float (%circle*)* @__module_select_type_13_module_circle_area to i8*)
 *          ]
 *      }, align 8`
 *
 * `static_ptr` points to the first virtual function inside the vtable, so `vtable[-1]` is the
 * type-info pointer. Here, it points to `@__module_select_type_13_module_circle_area`, so
 * `vtable[-1]` gives us `@_Type_Info_circle`.
 *
 * Similarly `vtable[-2]` gives us `offset_to_derived` which is currently null in our
 * implementation.
 *
 * We return a pointer to the same object if the type is found, else return a null
 * pointer.
 *
 */
LFORTRAN_API void*
__lfortran_dynamic_cast(const void* static_ptr,
                        const __si_class_type_info* dst_type,
                        bool match_exact_type)
{
    void** vtable = *(void* const*) static_ptr;
    ptrdiff_t offset_to_derived = (ptrdiff_t) (intptr_t) vtable[-2];
    const void* dynamic_ptr = (const char*) static_ptr + offset_to_derived;
    const __si_class_type_info* dynamic_type = (const __si_class_type_info*) vtable[-1];

    const void* dst_ptr = NULL;

    if (is_equal((const type_info*) dynamic_type, (const type_info*) dst_type)) {
        // Types are already equal, exit early.
        dst_ptr = dynamic_ptr;
    } else if (!match_exact_type) {
        // We are handling a `class is()` block and `dst_type` is not equal to the currently
        // allocated type of `static_ptr`. Start searching the inheritance chain of `dynamic_type`
        // for `dst_type`.
        if (search_dst_type((const __si_class_type_info*) dynamic_type, dst_type)) {
            dst_ptr = dynamic_ptr;
        }
    }

    return (void*) dst_ptr;
}

// The family of a type-info object: kind type parameters are not part of it.
static inline const void*
type_family(const __lfortran_type_info* type)
{
    return type->__family != NULL ? type->__family : (const void*) type;
}

// The type-info object a vtable pointer points past (see above).
static inline const __lfortran_type_info*
vtable_type_info(const void* vptr)
{
    return (const __lfortran_type_info*) ((void* const*) vptr)[-1];
}

/*
 * SAME_TYPE_AS (F2023 16.9.183) does not consider kind type parameters: the
 * dynamic types are the same if they are specializations of the same type.
 */
LFORTRAN_API int32_t
_lfortran_same_type_as(const void* vptr_a, const void* vptr_b)
{
    if (vptr_a == vptr_b) return 1;
    if (vptr_a == NULL || vptr_b == NULL) return 0;
    return type_family(vtable_type_info(vptr_a))
        == type_family(vtable_type_info(vptr_b));
}

/*
 * EXTENDS_TYPE_OF (F2023 16.9.80), which does not consider kind type
 * parameters either: whether the dynamic type of A or one of its ancestors is
 * a specialization of the same type as the dynamic type of MOLD. An
 * unallocated unlimited polymorphic MOLD is extended by any type, an
 * unallocated unlimited polymorphic A extends no other type.
 */
LFORTRAN_API int32_t
_lfortran_extends_type_of(const void* vptr_a, const void* vptr_mold)
{
    if (vptr_mold == NULL || vptr_a == vptr_mold) return 1;
    if (vptr_a == NULL) return 0;
    const void* mold_family = type_family(vtable_type_info(vptr_mold));
    const __lfortran_type_info* type = vtable_type_info(vptr_a);
    while (type != NULL) {
        if (type_family(type) == mold_family) return 1;
        type = (const __lfortran_type_info*) type->base.__base_type;
    }
    return 0;
}

LFORTRAN_API void _lfortran_reset_after_interrupt(void)
{
#ifdef LFORTRAN_INTERNAL_ALLOC_CHECK
    /* What the interrupted cell allocated and did not free is abandoned;
       later cells must not be blamed for it. */
    _internal_alloc_abandoned_serial = _internal_alloc_serial;
#else
    (void)0;
#endif
}

LFORTRAN_API void _lfortran_ieee_fmaq(const void *a, const void *b,
                                      const void *c, void *r)
{
    lf_float128 qa, qb, qc, qr;
    memcpy(&qa, a, 16);
    memcpy(&qb, b, 16);
    memcpy(&qc, c, 16);
    qr = _lfortran_f128_fma(qa, qb, qc);
    memcpy(r, &qr, 16);
}

LFORTRAN_API void _lfortran_ieee_fma10(const void *a, const void *b,
                                       const void *c, void *r)
{
#if defined(__APPLE__) && defined(__aarch64__)
    _lfortran_ieee_fmaq(a, b, c, r);
#elif defined(__APPLE__)
    double da, db, dc, dr;
    memcpy(&da, a, sizeof(da));
    memcpy(&db, b, sizeof(db));
    memcpy(&dc, c, sizeof(dc));
    dr = fma(da, db, dc);
    memcpy(r, &dr, sizeof(dr));
#else
    long double la, lb, lc, lr;
    memcpy(&la, a, sizeof(la));
    memcpy(&lb, b, sizeof(lb));
    memcpy(&lc, c, sizeof(lc));
    lr = fmal(la, lb, lc);
    memcpy(r, &lr, sizeof(lr));
#endif
}

LFORTRAN_API void _lfortran_ieee_next_afterq(const void *x, const void *y,
                                             void *r)
{
    lf_float128 qx, qy, qr;
    memcpy(&qx, x, 16);
    memcpy(&qy, y, 16);
    qr = _lfortran_f128_nextafter(qx, qy);
    memcpy(r, &qr, 16);
}

LFORTRAN_API void _lfortran_ieee_next_after10(const void *x, const void *y,
                                              void *r)
{
#if defined(__APPLE__) && defined(__aarch64__)
    _lfortran_ieee_next_afterq(x, y, r);
#elif defined(__APPLE__)
    double dx, dy, dr;
    memcpy(&dx, x, sizeof(dx));
    memcpy(&dy, y, sizeof(dy));
    dr = nextafter(dx, dy);
    memcpy(r, &dr, sizeof(dr));
#else
    long double lx, ly, lr;
    memcpy(&lx, x, sizeof(lx));
    memcpy(&ly, y, sizeof(ly));
    lr = nextafterl(lx, ly);
    memcpy(r, &lr, sizeof(lr));
#endif
}

// IEEE rounding mode codes matching lfortran_intrinsic_ieee_arithmetic:
// 0 = ieee_nearest, 1 = ieee_to_zero, 2 = ieee_up, 3 = ieee_down, 4 = ieee_other
LFORTRAN_API int32_t _lfortran_ieee_get_rounding_mode(void)
{
#if !defined(COMPILE_TO_WASM)
    int mode = fegetround();
#ifdef FE_TONEAREST
    if (mode == FE_TONEAREST) return 0;
#endif
#ifdef FE_TOWARDZERO
    if (mode == FE_TOWARDZERO) return 1;
#endif
#ifdef FE_UPWARD
    if (mode == FE_UPWARD) return 2;
#endif
#ifdef FE_DOWNWARD
    if (mode == FE_DOWNWARD) return 3;
#endif
    return 4;
#else
    return 0;
#endif
}

LFORTRAN_API void _lfortran_ieee_set_rounding_mode(int32_t mode)
{
#if !defined(COMPILE_TO_WASM)
    switch (mode) {
#ifdef FE_TONEAREST
        case 0: (void)fesetround(FE_TONEAREST); break;
#endif
#ifdef FE_TOWARDZERO
        case 1: (void)fesetround(FE_TOWARDZERO); break;
#endif
#ifdef FE_UPWARD
        case 2: (void)fesetround(FE_UPWARD); break;
#endif
#ifdef FE_DOWNWARD
        case 3: (void)fesetround(FE_DOWNWARD); break;
#endif
        default: break;
    }
#else
    (void)mode;
#endif
}

LFORTRAN_API int32_t _lfortran_ieee_support_rounding(int32_t mode)
{
#if !defined(COMPILE_TO_WASM)
    switch (mode) {
#ifdef FE_TONEAREST
        case 0: return 1;
#endif
#ifdef FE_TOWARDZERO
        case 1: return 1;
#endif
#ifdef FE_UPWARD
        case 2: return 1;
#endif
#ifdef FE_DOWNWARD
        case 3: return 1;
#endif
        default: return 0;
    }
#else
    return (mode >= 0 && mode <= 3) ? 1 : 0;
#endif
}

// IEEE exception flag codes matching lfortran_intrinsic_ieee_exceptions:
// 1 = ieee_invalid, 2 = ieee_overflow, 3 = ieee_divide_by_zero,
// 4 = ieee_underflow, 5 = ieee_inexact
#if !defined(COMPILE_TO_WASM)
static int _lfortran_ieee_flag_to_fe(int32_t flag)
{
    switch (flag) {
#ifdef FE_INVALID
        case 1: return FE_INVALID;
#endif
#ifdef FE_OVERFLOW
        case 2: return FE_OVERFLOW;
#endif
#ifdef FE_DIVBYZERO
        case 3: return FE_DIVBYZERO;
#endif
#ifdef FE_UNDERFLOW
        case 4: return FE_UNDERFLOW;
#endif
#ifdef FE_INEXACT
        case 5: return FE_INEXACT;
#endif
        default: return 0;
    }
}
#endif

#if defined(_MSC_VER) && (defined(_M_X64) || defined(_M_IX86))
static unsigned int _lfortran_ieee_flag_to_em(int32_t flag)
{
    switch (flag) {
        case 1: return _EM_INVALID;
        case 2: return _EM_OVERFLOW;
        case 3: return _EM_ZERODIVIDE;
        case 4: return _EM_UNDERFLOW;
        case 5: return _EM_INEXACT;
        default: return 0;
    }
}
#endif

LFORTRAN_API int32_t _lfortran_ieee_get_halting_mode(int32_t flag)
{
#if defined(__linux__) && defined(__GLIBC__) && !defined(COMPILE_TO_WASM) && !defined(__EMSCRIPTEN__)
    int fe = _lfortran_ieee_flag_to_fe(flag);
    if (fe == 0) return 0;
    int enabled = fegetexcept();
    return (enabled >= 0 && (enabled & fe) != 0) ? 1 : 0;
#elif defined(__APPLE__) && defined(__x86_64__) && !defined(COMPILE_TO_WASM)
    int fe = _lfortran_ieee_flag_to_fe(flag);
    if (fe == 0) return 0;
    fenv_t env;
    if (fegetenv(&env) != 0) return 0;
    return ((env.__mxcsr & ((unsigned int)fe << 7)) == 0) ? 1 : 0;
#elif defined(_MSC_VER) && (defined(_M_X64) || defined(_M_IX86))
    unsigned int em = _lfortran_ieee_flag_to_em(flag);
    if (em == 0) return 0;
    unsigned int cw = 0;
    if (_controlfp_s(&cw, 0, 0) != 0) return 0;
    return ((cw & em) == 0) ? 1 : 0;
#else
    (void)flag;
    return 0;
#endif
}

LFORTRAN_API void _lfortran_ieee_set_halting_mode(int32_t flag, int32_t halting)
{
#if defined(__linux__) && defined(__GLIBC__) && !defined(COMPILE_TO_WASM) && !defined(__EMSCRIPTEN__)
    int fe = _lfortran_ieee_flag_to_fe(flag);
    if (fe == 0) return;
    if (halting) {
        (void)feenableexcept(fe);
    } else {
        (void)fedisableexcept(fe);
    }
#elif defined(__APPLE__) && defined(__x86_64__) && !defined(COMPILE_TO_WASM)
    int fe = _lfortran_ieee_flag_to_fe(flag);
    if (fe == 0) return;
    fenv_t env;
    if (fegetenv(&env) != 0) return;
    if (halting) {
        env.__control &= (unsigned short)(~fe);
        env.__mxcsr &= ~((unsigned int)fe << 7);
    } else {
        env.__control |= (unsigned short)fe;
        env.__mxcsr |= ((unsigned int)fe << 7);
    }
    (void)fesetenv(&env);
#elif defined(_MSC_VER) && (defined(_M_X64) || defined(_M_IX86))
    unsigned int em = _lfortran_ieee_flag_to_em(flag);
    if (em == 0) return;
    unsigned int cw = 0;
    (void)_controlfp_s(&cw, halting ? 0 : em, em);
#else
    (void)flag;
    (void)halting;
#endif
}

LFORTRAN_API int32_t _lfortran_ieee_support_halting(int32_t flag)
{
#if ((defined(__linux__) && defined(__GLIBC__) && !defined(__EMSCRIPTEN__)) \
        || (defined(__APPLE__) && defined(__x86_64__))) \
    && !defined(COMPILE_TO_WASM)
    return (_lfortran_ieee_flag_to_fe(flag) != 0) ? 1 : 0;
#elif defined(_MSC_VER) && (defined(_M_X64) || defined(_M_IX86))
    return (_lfortran_ieee_flag_to_em(flag) != 0) ? 1 : 0;
#else
    (void)flag;
    return 0;
#endif
}

LFORTRAN_API int32_t _lfortran_ieee_get_flag(int32_t flag)
{
#if !defined(COMPILE_TO_WASM)
    int fe = _lfortran_ieee_flag_to_fe(flag);
    if (fe == 0) return 0;
    return (fetestexcept(fe) != 0) ? 1 : 0;
#else
    (void)flag;
    return 0;
#endif
}

LFORTRAN_API void _lfortran_ieee_set_flag(int32_t flag, int32_t value)
{
#if !defined(COMPILE_TO_WASM)
    int fe = _lfortran_ieee_flag_to_fe(flag);
    if (fe == 0) return;
    if (value) {
        (void)feraiseexcept(fe);
    } else {
        (void)feclearexcept(fe);
    }
#else
    (void)flag;
    (void)value;
#endif
}

LFORTRAN_API int32_t _lfortran_ieee_support_flag(int32_t flag)
{
#if !defined(COMPILE_TO_WASM)
    return (_lfortran_ieee_flag_to_fe(flag) != 0) ? 1 : 0;
#else
    (void)flag;
    return 0;
#endif
}

LFORTRAN_API void* _lfortran_assumed_type_pack(
    void* raw_data, int64_t elem_len, int32_t rank,
    const int64_t* dims, int32_t* is_packed_out)
{
    if (is_packed_out != NULL) *is_packed_out = 0;
    if (raw_data == NULL || elem_len <= 0 || rank <= 0 || rank > 15 || dims == NULL) {
        return raw_data;
    }
    for (int32_t d = 0; d < rank; d++) {
        if (dims[3 * d + 1] <= 0) {
            return raw_data;
        }
    }
    int64_t expected_stride = 1;
    int contiguous = 1;
    for (int32_t d = 0; d < rank; d++) {
        int64_t ext = dims[3 * d + 1];
        int64_t stride = dims[3 * d + 2];
        if (ext > 1 && stride != expected_stride) {
            contiguous = 0;
        }
        if (expected_stride > INT64_MAX / ext) {
            lfortran_error("Out of memory in _lfortran_assumed_type_pack");
            return NULL;
        }
        expected_stride *= ext;
    }
    if (contiguous) {
        return raw_data;
    }
    int64_t total_elems = expected_stride;
    if (total_elems > INT64_MAX / elem_len) {
        lfortran_error("Out of memory in _lfortran_assumed_type_pack");
        return NULL;
    }
    char* packed = (char*)_lfortran_malloc_alloc(
        _lfortran_get_default_allocator(), total_elems * elem_len);
    if (packed == NULL) {
        lfortran_error("Out of memory in _lfortran_assumed_type_pack");
        return NULL;
    }
    int64_t idx[15];
    for (int32_t d = 0; d < rank; d++) idx[d] = 0;
    const char* src = (const char*)raw_data;
    char* dst = packed;
    for (int64_t n = 0; n < total_elems; n++) {
        int64_t elem_off = 0;
        for (int32_t d = 0; d < rank; d++) {
            elem_off += idx[d] * dims[3 * d + 2];
        }
        memcpy(dst, src + elem_off * elem_len, (size_t)elem_len);
        dst += elem_len;
        for (int32_t d = 0; d < rank; d++) {
            idx[d]++;
            if (idx[d] < dims[3 * d + 1]) break;
            idx[d] = 0;
        }
    }
    if (is_packed_out != NULL) *is_packed_out = 1;
    return packed;
}

LFORTRAN_API void _lfortran_assumed_type_unpack_and_free(
    void* packed, void* raw_data, int64_t elem_len, int32_t rank,
    const int64_t* dims, int32_t is_packed, int32_t copy_out)
{
    if (!is_packed || packed == NULL) return;
    if (copy_out && raw_data != NULL && elem_len > 0 &&
            rank > 0 && rank <= 15 && dims != NULL) {
        int64_t total_elems = 1;
        for (int32_t d = 0; d < rank; d++) {
            if (dims[3 * d + 1] <= 0) {
                total_elems = 0;
                break;
            }
        }
        if (total_elems > 0) {
            for (int32_t d = 0; d < rank; d++) {
                total_elems *= dims[3 * d + 1];
            }
        }
        int64_t idx[15];
        for (int32_t d = 0; d < rank; d++) idx[d] = 0;
        const char* src = (const char*)packed;
        char* dst = (char*)raw_data;
        for (int64_t n = 0; n < total_elems; n++) {
            int64_t elem_off = 0;
            for (int32_t d = 0; d < rank; d++) {
                elem_off += idx[d] * dims[3 * d + 2];
            }
            memcpy(dst + elem_off * elem_len, src, (size_t)elem_len);
            src += elem_len;
            for (int32_t d = 0; d < rank; d++) {
                idx[d]++;
                if (idx[d] < dims[3 * d + 1]) break;
                idx[d] = 0;
            }
        }
    }
    _lfortran_free_alloc(_lfortran_get_default_allocator(), (char*)packed);
}
