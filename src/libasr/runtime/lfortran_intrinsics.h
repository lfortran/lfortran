#ifndef LFORTRAN_INTRINSICS_H
#define LFORTRAN_INTRINSICS_H

#include <stdarg.h>
#include <complex.h>
#include <inttypes.h>
#include <stdbool.h>
#include <string.h>

#ifdef __cplusplus
extern "C" {
#endif

struct _lfortran_complex_32 {
    float re, im;
};

struct _lfortran_complex_64 {
    double re, im;
};

typedef int8_t fchar;

#ifdef _MSC_VER
typedef _Fcomplex float_complex_t;
typedef _Dcomplex double_complex_t;
#else
typedef float _Complex float_complex_t;
typedef double _Complex double_complex_t;
#endif

#ifndef LFORTRAN_API
#ifdef _WIN32
#define LFORTRAN_API __declspec(dllexport)
#elif defined(__linux__)
#define LFORTRAN_API __attribute__((visibility("default")))
#else
#define LFORTRAN_API /* Nothing */
#endif
#endif



#ifndef ASSERT
#define ASSERT(cond)                                                           \
    {                                                                          \
        if (!(cond)) {                                                         \
            printf("%s%s", "ASSERT failed: ", __FILE__);                       \
            printf("%s%s", "\nfunction ", __func__);                           \
            printf("%s%d%s", "(), line number ", __LINE__, " at \n");          \
            printf("%s%s", #cond, "\n");                                       \
            exit(1);                                                           \
        }                                                                      \
    }
#endif

#ifndef ASSERT_MSG
#define ASSERT_MSG(cond, fmt, msg)                                                  \
    {                                                                          \
        if (!(cond)) {                                                         \
            printf("%s%s", "ASSERT failed: ", __FILE__);                       \
            printf("%s%s", "\nfunction ", __func__);                           \
            printf("%s%d%s", "(), line number ", __LINE__, " at \n");          \
            printf("%s%s", #cond, "\n");                                       \
            printf("%s", "ERROR MESSAGE: ");                                  \
            printf(fmt, msg);                                                  \
            printf("%s", "\n");                                                \
            exit(1);                                                           \
        }                                                                      \
    }
#endif

/*
 * Compiler-controlled allocator interface.
 *
 * The compiler passes an allocator to runtime functions so that it controls
 * both allocation and deallocation. This enables custom allocators, leak
 * checking, and arena-based allocation.
 *
 * The default allocator simply wraps malloc/realloc/free.
 */
typedef struct {
    void* (*alloc)(void* context, int64_t size);
    void* (*realloc_func)(void* context, void* ptr, int64_t new_size);
    void  (*dealloc)(void* context, void* ptr);
    void* context;
} lfortran_allocator_t;

/* Default malloc-based allocator (defined in lfortran_intrinsics.c) */
LFORTRAN_API lfortran_allocator_t* _lfortran_get_default_allocator(void);
/* Debug allocator that tracks allocations (defined in lfortran_intrinsics.c) */
LFORTRAN_API lfortran_allocator_t* _lfortran_get_compiler_mem_dbg_allocator(void);
LFORTRAN_API void _lfortran_dbg_report(void);

/* Convenience macros for calling through an allocator */
#define ALLOCATOR_ALLOC(a, size)          ((a)->alloc((a)->context, (size)))
#define ALLOCATOR_REALLOC(a, ptr, size)   ((a)->realloc_func((a)->context, (ptr), (size)))
#define ALLOCATOR_DEALLOC(a, ptr)         ((a)->dealloc((a)->context, (ptr)))

LFORTRAN_API void _lfortran_enable_fpe_traps(int32_t trap_mask);
LFORTRAN_API void _lfortran_internal_alloc_finalize(void);
LFORTRAN_API void* _lfortran_transfer_clone_descriptor(const void *src, int64_t size);

/*
 * Per-thread chunked bump-pointer arena for automatic and large local arrays.
 * LIFO scoped via save/restore marks; 64-byte aligned for AVX-512.
 */
typedef struct lfortran_arena_chunk {
    struct lfortran_arena_chunk *prev;
    char *base;
    char *top;
    char *end;
    size_t capacity;
} lfortran_arena_chunk_t;

typedef struct lfortran_arena_mark {
    lfortran_arena_chunk_t *chunk;
    char *top;
} lfortran_arena_mark_t;

LFORTRAN_API void  _lfortran_arena_save(lfortran_arena_mark_t *mark);
LFORTRAN_API void* _lfortran_arena_alloc(int64_t size);
LFORTRAN_API void  _lfortran_arena_restore(const lfortran_arena_mark_t *mark);

/* CFI allocation helpers — used by ISO_Fortran_binding.h so that
   CFI_allocate/CFI_deallocate go through the same allocator as Fortran
   allocate/deallocate (important for --detect-leaks). */
LFORTRAN_API void  _lfortran_set_cfi_debug_mode(int mode);
LFORTRAN_API void* _lfortran_cfi_calloc(size_t nmemb, size_t size);
LFORTRAN_API void  _lfortran_cfi_free(void* ptr);
LFORTRAN_API void _lfortran_random_number(int n, double *v);
LFORTRAN_API void _lfortran_init_random_clock();
LFORTRAN_API int _lfortran_init_random_seed(unsigned seed);
LFORTRAN_API double _lfortran_random();
LFORTRAN_API int _lfortran_randrange(int lower, int upper);
LFORTRAN_API int _lfortran_random_int(int lower, int upper);
LFORTRAN_API void _lfortran_printf(const char* format, const fchar* str, uint32_t str_len, int32_t str_kind, const fchar* end, uint32_t end_len);
LFORTRAN_API void _lcompilers_print_error(const char* format, ...);
LFORTRAN_API void _lfortran_complex_add_32(struct _lfortran_complex_32* a,
        struct _lfortran_complex_32* b, struct _lfortran_complex_32 *result);
LFORTRAN_API void _lfortran_complex_sub(struct _lfortran_complex_32* a,
        struct _lfortran_complex_32* b, struct _lfortran_complex_32 *result);
LFORTRAN_API void _lfortran_complex_mul(struct _lfortran_complex_32* a,
        struct _lfortran_complex_32* b, struct _lfortran_complex_32 *result);
LFORTRAN_API void _lfortran_complex_div(struct _lfortran_complex_32* a,
        struct _lfortran_complex_32* b, struct _lfortran_complex_32* result);
LFORTRAN_API void _lfortran_complex_pow(struct _lfortran_complex_32* a,
        struct _lfortran_complex_32* b, struct _lfortran_complex_32* result);

LFORTRAN_API void _lfortran_complex_add_64(struct _lfortran_complex_64* a,
        struct _lfortran_complex_64* b, struct _lfortran_complex_64 *result);
LFORTRAN_API void _lfortran_complex_sub_64(struct _lfortran_complex_64* a,
        struct _lfortran_complex_64* b, struct _lfortran_complex_64 *result);
LFORTRAN_API void _lfortran_complex_mul_64(struct _lfortran_complex_64* a,
        struct _lfortran_complex_64* b, struct _lfortran_complex_64 *result);
LFORTRAN_API void _lfortran_complex_div_64(struct _lfortran_complex_64* a,
        struct _lfortran_complex_64* b, struct _lfortran_complex_64 *result);
LFORTRAN_API void _lfortran_complex_pow_64(struct _lfortran_complex_64* a,
        struct _lfortran_complex_64* b, struct _lfortran_complex_64 *result);
LFORTRAN_API void _lfortran_complex_pow_int_32(struct _lfortran_complex_32* a,
        int64_t n, struct _lfortran_complex_32 *result);
LFORTRAN_API void _lfortran_complex_pow_int_64(struct _lfortran_complex_64* a,
        int64_t n, struct _lfortran_complex_64 *result);
LFORTRAN_API void _lfortran_complex_aimag_32(struct _lfortran_complex_32 *x, float *res);
LFORTRAN_API void _lfortran_complex_aimag_64(struct _lfortran_complex_64 *x, double *res);
LFORTRAN_API float_complex_t _lfortran_csqrt(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_zsqrt(double_complex_t x);
LFORTRAN_API float _lfortran_sexp(float x);
LFORTRAN_API double _lfortran_dexp(double x);
LFORTRAN_API float_complex_t _lfortran_cexp(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_zexp(double_complex_t x);
LFORTRAN_API float _lfortran_slog(float x);
LFORTRAN_API double _lfortran_dlog(double x);
LFORTRAN_API int32_t _lfortran_sis_nan(float x);
LFORTRAN_API int32_t _lfortran_dis_nan(double x);
/* Fortran EXPONENT of an in-memory x87 binary80 (kind 10). */
LFORTRAN_API int32_t _lfortran_exponent_f80(const void *x);
LFORTRAN_API float_complex_t _lfortran_clog(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_zlog(double_complex_t x);
LFORTRAN_API float _lfortran_serf(float x);
LFORTRAN_API double _lfortran_derf(double x);
LFORTRAN_API float _lfortran_serfc(float x);
LFORTRAN_API double _lfortran_derfc(double x);
LFORTRAN_API float _lfortran_slog10(float x);
LFORTRAN_API double _lfortran_dlog10(double x);
LFORTRAN_API float _lfortran_sgamma(float x);
LFORTRAN_API double _lfortran_dgamma(double x);
LFORTRAN_API float _lfortran_slog_gamma(float x);
LFORTRAN_API double _lfortran_dlog_gamma(double x);
LFORTRAN_API float _lfortran_ssin(float x);
LFORTRAN_API double _lfortran_dsin(double x);
LFORTRAN_API float_complex_t _lfortran_csin(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_zsin(double_complex_t x);
LFORTRAN_API float _lfortran_scos(float x);
LFORTRAN_API double _lfortran_dcos(double x);
LFORTRAN_API float_complex_t _lfortran_ccos(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_zcos(double_complex_t x);
LFORTRAN_API float _lfortran_stan(float x);
LFORTRAN_API double _lfortran_dtan(double x);
LFORTRAN_API float_complex_t _lfortran_ctan(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_ztan(double_complex_t x);
LFORTRAN_API float _lfortran_ssinh(float x);
LFORTRAN_API double _lfortran_dsinh(double x);
LFORTRAN_API float_complex_t _lfortran_csinh(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_zsinh(double_complex_t x);
LFORTRAN_API float _lfortran_scosh(float x);
LFORTRAN_API double _lfortran_dcosh(double x);
LFORTRAN_API float_complex_t _lfortran_ccosh(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_zcosh(double_complex_t x);
LFORTRAN_API float _lfortran_stanh(float x);
LFORTRAN_API double _lfortran_dtanh(double x);
LFORTRAN_API float_complex_t _lfortran_ctanh(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_ztanh(double_complex_t x);
LFORTRAN_API float _lfortran_sasin(float x);
LFORTRAN_API double _lfortran_dasin(double x);
LFORTRAN_API float_complex_t _lfortran_casin(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_zasin(double_complex_t x);
LFORTRAN_API float _lfortran_sacos(float x);
LFORTRAN_API double _lfortran_dacos(double x);
LFORTRAN_API float_complex_t _lfortran_cacos(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_zacos(double_complex_t x);
LFORTRAN_API float _lfortran_satan(float x);
LFORTRAN_API double _lfortran_datan(double x);
LFORTRAN_API float_complex_t _lfortran_catan(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_zatan(double_complex_t x);
LFORTRAN_API float _lfortran_satan2(float y, float x);
LFORTRAN_API double _lfortran_datan2(double y, double x);
LFORTRAN_API float _lfortran_sasinh(float x);
LFORTRAN_API double _lfortran_dasinh(double x);
LFORTRAN_API float_complex_t _lfortran_casinh(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_zasinh(double_complex_t x);
LFORTRAN_API float _lfortran_sacosh(float x);
LFORTRAN_API double _lfortran_dacosh(double x);
LFORTRAN_API float_complex_t _lfortran_cacosh(float_complex_t x);
LFORTRAN_API float _lfortran_sfmod(float x, float y);
LFORTRAN_API double _lfortran_dfmod(double x, double y);
LFORTRAN_API double_complex_t _lfortran_zacosh(double_complex_t x);
LFORTRAN_API float _lfortran_satanh(float x);
LFORTRAN_API double _lfortran_datanh(double x);
LFORTRAN_API float_complex_t _lfortran_catanh(float_complex_t x);
LFORTRAN_API double_complex_t _lfortran_zatanh(double_complex_t x);
LFORTRAN_API float _lfortran_strunc(float x);
LFORTRAN_API double _lfortran_dtrunc(double x);
LFORTRAN_API float _lfortran_sfix(float x);
LFORTRAN_API double _lfortran_dfix(double x);
LFORTRAN_API float _lfortran_cphase(float_complex_t x);
LFORTRAN_API double _lfortran_zphase(double_complex_t x);
LFORTRAN_API int _lfortran_str_compare(char *s1, int64_t s1_len, char *s2, int64_t s2_len);
LFORTRAN_API int _lfortran_str_compare_kind(char *s1, int64_t s1_len, char *s2, int64_t s2_len, int32_t kind);
LFORTRAN_API int _lfortran_str_compare_c(const char *s1, const char *s2);
LFORTRAN_API char* _lfortran_float_to_str8_alloc(lfortran_allocator_t* al, double num);
LFORTRAN_API char* _lfortran_float_to_str4_alloc(lfortran_allocator_t* al, float num);
LFORTRAN_API char* _lfortran_int_to_str1_alloc(lfortran_allocator_t* al, int8_t num);
LFORTRAN_API char* _lfortran_int_to_str2_alloc(lfortran_allocator_t* al, int16_t num);
LFORTRAN_API char* _lfortran_int_to_str4_alloc(lfortran_allocator_t* al, int32_t num);
LFORTRAN_API char* _lfortran_int_to_str8_alloc(lfortran_allocator_t* al, int64_t num);
LFORTRAN_API char* _lfortran_int_to_str16_alloc(lfortran_allocator_t* al, const uint8_t* a);
LFORTRAN_API int32_t _lpython_bit_length1(int8_t num);
LFORTRAN_API int32_t _lpython_bit_length2(int16_t num);
LFORTRAN_API int32_t _lpython_bit_length4(int32_t num);
LFORTRAN_API int32_t _lpython_bit_length8(int64_t num);
LFORTRAN_API void _lfortran_strrepeat_alloc(lfortran_allocator_t* al, char* s, int64_t s_len, int32_t n, char** dest);
LFORTRAN_API char* _lfortran_strrepeat_c_alloc(lfortran_allocator_t* al, char* s, int32_t n);
LFORTRAN_API char* _lfortran_strcat_alloc(lfortran_allocator_t* al, char* s1, int64_t s1_len, char* s2, int64_t s2_len);
LFORTRAN_API void _lfortran_strcpy_alloc(lfortran_allocator_t* al, char** lhs, int64_t* lhs_len, bool is_lhs_allocatable, bool is_lhs_deferred, char* rhs, int64_t rhs_len, int32_t char_kind);
LFORTRAN_API void _lfortran_strcpy_c_alloc(lfortran_allocator_t* al, char** lhs, int64_t lhs_len, bool is_deferred, const char* rhs);
LFORTRAN_API void _lfortran_str_slice_assign_c_alloc(lfortran_allocator_t* al, char** lhs, int64_t lhs_len, int64_t left, int64_t right, const char* rhs);
LFORTRAN_API char* _lfortran_str_convert_kind(lfortran_allocator_t* al, const char* src, int64_t src_len, int32_t src_kind, int32_t dest_kind);
LFORTRAN_API int32_t _lfortran_getcwd(char* buffer, int64_t length);
LFORTRAN_API void _lfortran_getlog(char* buffer, int64_t length);
LFORTRAN_API int32_t _lfortran_chdir(char* name, int64_t length);
LFORTRAN_API int32_t _lfortran_rename(char* path1, int64_t length1, char* path2, int64_t length2);
LFORTRAN_API int32_t _lfortran_getpid(void);
LFORTRAN_API void _lfortran_fdate(char* buffer, int64_t length);
LFORTRAN_API int32_t _lfortran_hostnm(char* buffer, int64_t length);
LFORTRAN_API void _lfortran_copy_str_and_pad(char* lhs, int64_t lhs_len, char* rhs, int64_t rhs_len, int32_t char_kind);
LFORTRAN_API int64_t _lfortran_str_len(char* s);
static inline int64_t _lfortran_str_len_clamp(int64_t len) {
    return len > 0 ? len : 0;
}
// Length of the elements of a character array, for the C backend. It does not
// store the length of a deferred-length array, so it is the one of the longest
// element. Elements without a value yet are NULL.
static inline int64_t _lfortran_str_array_len(char** data, int64_t n) {
    int64_t len = 0;
    if (data == NULL) return 0;
    for (int64_t i = 0; i < n; i++) {
        int64_t element_len = data[i] == NULL ? 0 : (int64_t)strlen(data[i]);
        if (element_len > len) len = element_len;
    }
    return len;
}
LFORTRAN_API int _lfortran_str_ord(char** s);
LFORTRAN_API int _lfortran_str_ord_c(char* s);
LFORTRAN_API char* _lfortran_str_chr_alloc(lfortran_allocator_t* al, uint8_t c);
LFORTRAN_API int _lfortran_str_to_int(char** s);
LFORTRAN_API void _lfortran_memset(void* s, int32_t c, int32_t size);
LFORTRAN_API void* _lfortran_malloc_alloc(lfortran_allocator_t* al, int64_t size);
LFORTRAN_API void* _lfortran_string_malloc_alloc(lfortran_allocator_t* al, int64_t length);
LFORTRAN_API int8_t* _lfortran_realloc_alloc(lfortran_allocator_t* al, int8_t* ptr, int64_t size);
LFORTRAN_API int8_t* _lfortran_calloc_alloc(lfortran_allocator_t* al, int64_t count, int64_t size);
LFORTRAN_API void _lfortran_free_alloc(lfortran_allocator_t* al, char* ptr);
LFORTRAN_API char* _lfortran_str_item_alloc(lfortran_allocator_t* al, char* s, int64_t s_len, int64_t idx);
LFORTRAN_API char* _lfortran_str_item_c_alloc(lfortran_allocator_t* al, char* s, int64_t idx);
LFORTRAN_API char* _lfortran_str_slice_fortran_alloc(lfortran_allocator_t* al, char* s, int64_t start, int64_t end);
LFORTRAN_API char* _lfortran_str_slice_alloc(lfortran_allocator_t* al, char* s, int64_t s_len,
                        int64_t idx1, int64_t idx2, int64_t step,
                        bool idx1_present, bool idx2_present);
LFORTRAN_API char* _lfortran_str_slice_c_alloc(lfortran_allocator_t* al, char* s,
                        int64_t idx1, int64_t idx2, int64_t step,
                        bool idx1_present, bool idx2_present);
LFORTRAN_API char* _lfortran_str_slice_assign_alloc(lfortran_allocator_t* al, char* s, int64_t s_len,
         char *r, int64_t r_len, int32_t idx1, int32_t idx2, int32_t step,
         bool idx1_present, bool idx2_present);
LFORTRAN_API int32_t _lfortran_mvbits32(int32_t from, int32_t frompos,
                                        int32_t len, int32_t to, int32_t topos);
LFORTRAN_API int64_t _lfortran_mvbits64(int64_t from, int32_t frompos,
                                        int32_t len, int64_t to, int32_t topos);
LFORTRAN_API int32_t _lfortran_ibits32(int32_t i, int32_t pos, int32_t len);
LFORTRAN_API int64_t _lfortran_ibits64(int64_t i, int32_t pos, int32_t len);
LFORTRAN_API double _lfortran_d_cpu_time();
LFORTRAN_API float _lfortran_s_cpu_time();
LFORTRAN_API float _lfortran_etime(float *user_time, float *sys_time);
LFORTRAN_API float _lfortran_dtime(float *user_time, float *sys_time);
LFORTRAN_API void _lfortran_i32sys_clock(
        int32_t *count, int32_t *rate, int32_t *max);
LFORTRAN_API void _lfortran_i64sys_clock(
        uint64_t *count, int64_t *rate, int64_t *max);
LFORTRAN_API void _lfortran_i64r64sys_clock(
        uint64_t *count, double *rate, int64_t *max);
LFORTRAN_API void _lfortran_date(char* result);
LFORTRAN_API void _lfortran_time(char* result);
LFORTRAN_API void _lfortran_zone(char* result);
LFORTRAN_API int32_t _lfortran_values(int32_t n);
LFORTRAN_API void _lfortran_itime(int32_t *hour, int32_t *minute, int32_t *second);
LFORTRAN_API float _lfortran_sp_rand_num();
LFORTRAN_API double _lfortran_dp_rand_num();
LFORTRAN_API void _lfortran_random_seed_put_i32(int32_t value, int32_t index);
LFORTRAN_API int32_t _lfortran_random_seed_get_i32(int32_t index);
LFORTRAN_API int64_t _lpython_open(char *path, char *flags);
LFORTRAN_API int64_t _lfortran_open(int32_t unit_num,
    char* f_name, int64_t f_name_len,
    char* status, int64_t status_len,
    char* form, int64_t form_len,
    char* access, int64_t access_len,
    char* iomsg, int64_t iomsg_len,
    int32_t *iostat,
    char* action, int64_t action_len,
    char* delim, int64_t delim_len,
    char* position, int64_t position_len,
    char* blank, int64_t blank_len,
    char* encoding, int64_t encoding_len,
    int32_t *recl,
    char* sign, int64_t sign_len,
    char* decimal, int64_t decimal_len,
    char* round, int64_t round_len,
    char* pad, int64_t pad_len,
    char* convert, int64_t convert_len
);
LFORTRAN_API void _lfortran_flush(int32_t unit_num, int32_t* iostat, char* iomsg, int64_t iomsg_len);
LFORTRAN_API void _lfortran_flush_if_connected(int32_t unit_num);
LFORTRAN_API void _lfortran_rewind(int32_t unit_num, int32_t* iostat, char* iomsg, int64_t iomsg_len);
LFORTRAN_API void _lfortran_endfile(int32_t unit_num, int32_t *iostat, char *iomsg, int64_t iomsg_len);
LFORTRAN_API void _lfortran_backspace(int32_t unit_num, int32_t *iostat, char *iomsg,  int64_t iomsg_len);
LFORTRAN_API void _lfortran_abort();
LFORTRAN_API void _lfortran_exit(int32_t status);
LFORTRAN_API void _lfortran_sleep(int32_t seconds);
LFORTRAN_API void _lfortran_pause_string(const char* code, int64_t code_len);
LFORTRAN_API void _lfortran_pause_numeric(int64_t code);
LFORTRAN_API int32_t _lfortran_get_decimal_mode(int32_t unit_num);
LFORTRAN_API void _lfortran_set_transfer_decimal_mode(int32_t decimal_mode);
LFORTRAN_API int32_t _lfortran_decimal_mode_from_str(const fchar* value, int64_t value_len);
LFORTRAN_API int32_t _lfortran_get_sign_mode(int32_t unit_num);
LFORTRAN_API int32_t _lfortran_get_round_mode(int32_t unit_num);
LFORTRAN_API void _lfortran_inquire(
    const fchar* f_name_data, int64_t f_name_len,
    bool *exists, int32_t unit_num,
    bool *opened, int64_t *size, int64_t *pos,
    char *write, int64_t write_len,
    char *read, int64_t read_len,
    char *readwrite, int64_t readwrite_len,
    char *access, int64_t access_len,
    char *name, int64_t name_len,
    char *blank, int64_t blank_len,
    int32_t *recl,
    int32_t *number, bool *named,
    char *sequential, int64_t sequential_len,
    char *direct, int64_t direct_len,
    char *form, int64_t form_len,
    char *formatted, int64_t formatted_len,
    char *unformatted, int64_t unformatted_len,
    int32_t *iostat, int32_t *nextrec,
    char *decimal, int64_t decimal_len,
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
    char *delim, int64_t delim_len
);
LFORTRAN_API void _lfortran_seek_record(int32_t unit_num, int32_t rec, int32_t *iostat);
LFORTRAN_API void _lfortran_seek_record_for_read(int32_t unit_num, int32_t rec, int32_t *iostat);
// Formatted READ: pad/pad_len specify PAD for this statement.
// If pad is NULL/len==0, the unit's PAD mode is used.
LFORTRAN_API void _lfortran_formatted_read(int32_t unit_num, int32_t* iostat, int32_t* chunk, fchar* advance, int64_t advance_length, fchar* fmt, int64_t fmt_len, int32_t no_of_args, char* pad, int64_t pad_len, ...);
LFORTRAN_API void _lfortran_string_formatted_read(fchar* src_data, int64_t src_len, int32_t* iostat, int32_t* chunk, fchar* advance, int64_t advance_length, fchar* fmt, int64_t fmt_len, int32_t no_of_args, char* pad, int64_t pad_len, ...);
LFORTRAN_API void _lfortran_string_array_formatted_read(fchar* data, int64_t elem_len, int64_t n_elems, int32_t* iostat, int32_t* chunk, fchar* advance, int64_t advance_length, fchar* fmt, int64_t fmt_len, int32_t no_of_args, char* pad, int64_t pad_len, ...);
// The same in steps: begin, any number of calls with items, end.
LFORTRAN_API void* _lfortran_formatted_read_begin(int32_t unit_num, int32_t* iostat, int32_t* chunk, fchar* advance, int64_t advance_length, fchar* fmt, int64_t fmt_len, char* pad, int64_t pad_len);
LFORTRAN_API void* _lfortran_string_formatted_read_begin(fchar* src_data, int64_t src_len, int32_t* iostat, int32_t* chunk, fchar* advance, int64_t advance_length, fchar* fmt, int64_t fmt_len, char* pad, int64_t pad_len);
LFORTRAN_API void* _lfortran_string_array_formatted_read_begin(fchar* data, int64_t elem_len, int64_t n_elems, int32_t* iostat, int32_t* chunk, fchar* advance, int64_t advance_length, fchar* fmt, int64_t fmt_len, char* pad, int64_t pad_len);
LFORTRAN_API void _lfortran_formatted_read_items(void* state, int32_t no_of_args, ...);
LFORTRAN_API void _lfortran_formatted_read_end(void* state);
LFORTRAN_API void _lfortran_read_target_list_push(void** list, int32_t type_code, void* ptr, int64_t len, int32_t kind);
LFORTRAN_API void _lfortran_read_target_list_push_array(void** list, int32_t type_code, void* data, int32_t n_elems, int32_t rank, int32_t* extents, int32_t* strides, int64_t elem_len, int32_t char_kind);
LFORTRAN_API void _lfortran_read_target_list_free(void* list);
LFORTRAN_API char* _lpython_read_alloc(lfortran_allocator_t* al, int64_t fd, int64_t n);
LFORTRAN_API void _lfortran_read_int8(int8_t *p, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_int16(int16_t *p, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_int32(int32_t *p, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_int64(int64_t *p, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_int128(uint8_t *p, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_array_logical(void *p, int array_size, int kind, int32_t stride, int32_t unit_num, int32_t *iostat);
LFORTRAN_API int64_t _lfortran_element_stride(char *first, char *last, int64_t count, int64_t size);
LFORTRAN_API void _lfortran_read_array_int8(int8_t *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_array_int16(int16_t *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_array_int32(int32_t *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_array_int64(int64_t *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_array_int128(uint8_t *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_double(double *p, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_float(float *p, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_complex_float(struct _lfortran_complex_32 *p, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_complex_double(struct _lfortran_complex_64 *p, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_array_float(float *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_array_double(double *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_array_complex_float(struct _lfortran_complex_32 *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_array_complex_double(struct _lfortran_complex_64 *p, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_array_char(char *p, int64_t length, int array_size, int32_t stride, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_read_char(char **p, int64_t p_len, int32_t unit_num, int32_t *iostat);
LFORTRAN_API void _lfortran_string_write(lfortran_allocator_t* al, char **str_holder, bool is_allocatable, bool is_deferred,
        bool is_array_unit, int32_t char_kind, int64_t array_size, int64_t* len, int32_t* iostat, const char* format,
        int64_t format_len, ...);
LFORTRAN_API void _lfortran_file_write(int32_t unit_num, int32_t* iostat, const char* format_data, int64_t format_len, ...);
LFORTRAN_API void _lfortran_set_child_io(int32_t unit_num, int32_t is_child);
LFORTRAN_API void _lfortran_dtio_internal_read_connect(int32_t* unit);
LFORTRAN_API void _lfortran_dtio_internal_read_rewind(int32_t* unit);
LFORTRAN_API void _lfortran_dtio_list_directed_skip_blanks(int32_t* unit, int32_t* iostat, int32_t* report_flags);
LFORTRAN_API void _lfortran_dtio_formatted_read_begin(int32_t* unit);
LFORTRAN_API void _lfortran_dtio_formatted_read_end(int32_t* unit, int32_t* advance_no);
LFORTRAN_API void _lfortran_dtio_unformatted_read_begin(int32_t* unit);
LFORTRAN_API void _lfortran_dtio_unformatted_read_end(int32_t* unit, int32_t* iostat, int32_t* has_iostat);
LFORTRAN_API void _lfortran_dtio_unformatted_write_begin(int32_t* unit);
LFORTRAN_API void _lfortran_dtio_unformatted_write_end(int32_t* unit, int32_t* iostat);
LFORTRAN_API void _lfortran_file_write_newline(int32_t unit_num);
LFORTRAN_API void _lfortran_string_read_i8(char *str, int64_t len, char *format, int8_t *i, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_i16(char *str, int64_t len, char *format, int16_t *i, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_i32(char *str, int64_t len, char *format, int32_t *i, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_i8_array(char *str, int64_t len, char *format, int8_t *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_i16_array(char *str, int64_t len, char *format, int16_t *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_i32_array(char *str, int64_t len, char *format, int32_t *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_i64(char *str, int64_t len, char *format, int64_t *i, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_i64_array(char *str, int64_t len, char *format, int64_t *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_i128(char *str, int64_t len, char *format, uint8_t *i, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_i128_array(char *str, int64_t len, char *format, uint8_t *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_f32(char *str, int64_t len, char *format, float *f, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_f32_array(char *str, int64_t len, char *format, float *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_f64(char *str, int64_t len, char *format, double *f, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_f64_array(char *str, int64_t len, char *format, double *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_f80(char *str, int64_t len, char *format, void *f, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_f80_array(char *str, int64_t len, char *format, void *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_str(char *src_data, int64_t src_len, char *dest_data, int64_t dest_len, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_str_array(char *str, int64_t len, char *format, char *arr, int64_t elem_len, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_bool(char *str, int64_t len, char *format, int32_t *i, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_bool_array(char *str, int64_t len, char *format, void *arr, int32_t kind, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_c32(char *str, int64_t len, char *format, struct _lfortran_complex_32 *c, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_c32_array(char *str, int64_t len, char *format, struct _lfortran_complex_32 *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_c64(char *str, int64_t len, char *format, struct _lfortran_complex_64 *c, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_string_read_c64_array(char *str, int64_t len, char *format, struct _lfortran_complex_64 *arr, int64_t array_size, int64_t stride, int32_t *iostat, int64_t *offset);
LFORTRAN_API void _lfortran_empty_read(int32_t unit_num, int32_t* iostat, int32_t no_values);
LFORTRAN_API void _lfortran_finish_failed_read(int32_t unit_num);
LFORTRAN_API void _lfortran_formatted_finish_record(int32_t unit_num, int32_t* iostat, fchar* advance, int64_t advance_length, int32_t no_values);
LFORTRAN_API bool _lfortran_is_streql_NCS(char* s1, int64_t s1_len, char* s2, int64_t s2_len);
LFORTRAN_API void _lfortran_set_read_iomsg(int32_t iostat, char* iomsg, int64_t iomsg_len);
LFORTRAN_API void _lfortran_io_take_iomsg(char* iomsg, int64_t iomsg_len);
LFORTRAN_API void _lfortran_file_seek(int32_t unit_num, int64_t pos, int32_t* iostat, char* iomsg, int64_t iomsg_len);
LFORTRAN_API void _lfortran_connect_unit_for_read(int32_t unit_num, int32_t unformatted, int32_t* iostat);
LFORTRAN_API void _lpython_close(int64_t fd);
LFORTRAN_API void _lfortran_close(int32_t unit_num, char* status, int64_t status_len, int32_t* iostat);
LFORTRAN_API int32_t _lfortran_ichar(char *c);
LFORTRAN_API int32_t _lfortran_iachar(char *c);
LFORTRAN_API void _lpython_set_argv(int32_t argc_1, char *argv_1[]);
LFORTRAN_API void _lpython_free_argv();
LFORTRAN_API void _lfortran_set_use_runtime_colors(int use_colors);
// Returns the context of the hooks it replaces.
LFORTRAN_API void* _lfortran_set_display_hooks(
    void (*display_data)(void* context, const char* mime_type, const char* data),
    void (*clear_output)(void* context),
    void* context);
// Supplies the text of a source that is not a file, such as an interactive
// cell, from which a runtime error quotes its line: returns it and sets
// `length`, or returns NULL to read the file of that name.
typedef const char* (*lfortran_source_provider)(void* context,
    const char* filename, size_t* length);
LFORTRAN_API void _lfortran_set_source_provider(lfortran_source_provider provider,
    void* context);
LFORTRAN_API void lfortran_display_data(const char* mime_type, const char* data);
LFORTRAN_API void lfortran_clear_output(void);
LFORTRAN_API int32_t _lpython_get_argc();
LFORTRAN_API char *_lpython_get_argv(int32_t index);
LFORTRAN_API void _lpython_call_initial_functions(int32_t argc_1, char *argv_1[]);
LFORTRAN_API void _lfortran_print_stacktrace_addresses(char *filename, bool use_colors);
LFORTRAN_API char *_lfortran_get_env_variable(char *name);
LFORTRAN_API void _lfortran_get_environment_variable(fchar *name, int32_t name_len, char* receiver);
LFORTRAN_API int32_t _lfortran_get_environment_variable_status(fchar *name, int32_t name_len);
LFORTRAN_API int32_t _lfortran_get_environment_variable_status_value(fchar *name, int32_t name_len, int32_t value_len);
LFORTRAN_API int _lfortran_exec_command(fchar *cmd, int64_t len);
LFORTRAN_API void _lfortran_get_command_command(char* receiver);
LFORTRAN_API int32_t _lfortran_get_command_length();
LFORTRAN_API int32_t _lfortran_get_command_status(int32_t command_len, int32_t length);

// Namelist I/O support
typedef enum {
    LFORTRAN_NML_INT1,
    LFORTRAN_NML_INT2,
    LFORTRAN_NML_INT4,
    LFORTRAN_NML_INT8,
    LFORTRAN_NML_REAL4,
    LFORTRAN_NML_REAL8,
    LFORTRAN_NML_LOGICAL1,
    LFORTRAN_NML_LOGICAL2,
    LFORTRAN_NML_LOGICAL4,
    LFORTRAN_NML_LOGICAL8,
    LFORTRAN_NML_COMPLEX4,
    LFORTRAN_NML_COMPLEX8,
    LFORTRAN_NML_CHAR,
    LFORTRAN_NML_INT16,
    LFORTRAN_NML_CHAR_DESC,
    LFORTRAN_NML_CHAR_ARRAY_DESC
} lfortran_nml_type_t;

// An array of a derived type that encloses a namelist item
typedef struct {
    const char *name;          // name segment, e.g. "x" or "%inner"
    int32_t rank;
    int64_t stride;            // byte stride between its elements
    const int64_t *shape;      // rank-sized array of extents (Fortran order)
    const int64_t *lbound;     // rank-sized array of lower bounds
    const int64_t *dim_stride; // rank-sized array of strides in elements (NULL means contiguous)
} lfortran_nml_level_t;

typedef struct {
    const char *name;          // lower-case, null-terminated
    lfortran_nml_type_t type;
    int32_t rank;              // 0 for scalar
    int64_t elem_len;          // for character (len), else 0
    int64_t stride;            // byte stride between array elements
    void *data;                // scalar ptr or base address of array
    const int64_t *shape;      // rank-sized array of extents (Fortran order)
    const int64_t *lbound;     // rank-sized array of lower bounds (NULL means all 1)
    // If n_levels > 0, the item is a component of the elements of the
    // enclosing derived-type arrays `levels` (outermost first): `name` is
    // the last name segment (e.g. "%a"), `data` addresses it in their first
    // elements, and the runtime walks `levels` in array-element order for
    // both READ and WRITE.
    int32_t n_levels;
    const lfortran_nml_level_t *levels;
    const int64_t *dim_stride; // rank-sized array of strides in elements (NULL means contiguous)
} lfortran_nml_item_t;

typedef struct {
    const char *group_name;    // lower-case, null-terminated
    int32_t n_items;
    lfortran_nml_item_t *items;
} lfortran_nml_group_t;

LFORTRAN_API void _lfortran_namelist_write(
    int32_t unit_num,
    int32_t *iostat,
    const lfortran_nml_group_t *group,
    const char *delim,
    int64_t delim_len
);

LFORTRAN_API void _lfortran_namelist_write_str_array(
    char *data,
    int64_t elem_len,
    int64_t n_elems,
    int32_t *iostat,
    const lfortran_nml_group_t *group,
    const char *delim,
    int64_t delim_len
);

LFORTRAN_API void _lfortran_namelist_read(
    int32_t unit_num,
    int32_t *iostat,
    char *iomsg,
    int64_t iomsg_len,
    lfortran_nml_group_t *group
);

LFORTRAN_API void _lfortran_namelist_read_str(
    const char *data,
    int64_t data_len,
    int32_t *iostat,
    char *iomsg,
    int64_t iomsg_len,
    lfortran_nml_group_t *group
);

LFORTRAN_API void _lfortran_namelist_read_str_array(
    const char *data,
    int64_t elem_len,
    int64_t n_elems,
    int32_t *iostat,
    char *iomsg,
    int64_t iomsg_len,
    lfortran_nml_group_t *group
);

typedef struct Span {
    const char *filename;
    uint32_t start_l, start_c;
    uint32_t last_l, last_c;
    // The file and line of the code that was compiled, whose text is shown.
    // After a line directive, `filename` and `start_l` are the logical ones.
    const char *source_filename;
    uint32_t source_l;
} Span;

typedef struct lfortran_runtime_error_label {
    uint8_t primary; // 1 for the primary label
    const char *message; // format string
    const Span *spans;
    uint32_t n_spans;
} lfortran_runtime_error_label;

// Constant description of one runtime check, emitted by the compiler
typedef struct lfortran_runtime_error_info {
    const char *message; // format string
    const lfortran_runtime_error_label *labels;
    uint32_t n_labels;
} lfortran_runtime_error_info;

// Prints the runtime error described by `info` and exits with status 1.
// The variadic arguments are those of `info->message` followed by those of
// each label's message, in order.
LFORTRAN_API void _lcompilers_runtime_error_exit(const lfortran_runtime_error_info *info, ...);
// Exits with status 1 after a runtime error that was already printed. In an
// interactive cell, both end only the cell (lfortran_interrupt.h).
LFORTRAN_API void _lcompilers_error_exit(void);

// IOSTAT error codes for namelist operations
#define LFORTRAN_IOSTAT_NML_FORMATTED_FILE_REQUIRED 5001  // Binary file (formatted required)
#define LFORTRAN_IOSTAT_NML_READ_NOT_ALLOWED        5002  // Read access not allowed
#define LFORTRAN_IOSTAT_NML_WRITE_NOT_ALLOWED       5003  // Write access not allowed
#define LFORTRAN_IOSTAT_NML_GROUP_NOT_FOUND         5010  // Namelist group not found
#define LFORTRAN_IOSTAT_NML_UNEXPECTED_END          5011  // Unexpected end of namelist
#define LFORTRAN_IOSTAT_NML_UNKNOWN_VARIABLE        5012  // Unknown variable in namelist
#define LFORTRAN_IOSTAT_NML_EXPECTED_EQUALS         5013  // Expected '=' after variable name
#define LFORTRAN_IOSTAT_NML_INVALID_REPEAT          5014  // Invalid repeat count
#define LFORTRAN_IOSTAT_NML_INDEX_OUT_OF_BOUNDS     5015  // Array index out of bounds
#define LFORTRAN_IOSTAT_NML_TYPE_MISMATCH           5016  // Type mismatch during read
#define LFORTRAN_IOSTAT_NML_INVALID_COMPLEX         5017  // Invalid complex number format
#define LFORTRAN_IOSTAT_NML_PARSE_ERROR             5018  // General parsing error
#define LFORTRAN_IOSTAT_NML_INVALID_DELIM           5019  // WRITE DELIM= is not none/apostrophe/quote

// A defined output procedure as the formatter calls it (a callback the
// `dtio_callbacks` pass builds for each binding of a StringFormat): the
// character arguments' lengths follow the other arguments.
typedef void (*lfortran_dtio_write_fn)(void *dtv, int32_t *unit,
    const char *iotype, int32_t *n_v, int32_t *v_list, int32_t *iostat,
    char *iomsg, int64_t iotype_len, int64_t iomsg_len);

// `dtio_unit` is the unit a defined output procedure is called with, or
// INT32_MIN when the parent statement writes to an internal file.
LFORTRAN_API char* _lcompilers_string_format_fortran(lfortran_allocator_t* al, const char* format, int64_t format_len, const char* serialization_string, int64_t *result_size, int32_t array_sizes_cnt, int32_t string_lengths_cnt, int32_t decimal_mode, int32_t sign_mode, int32_t round_mode, int32_t leading_blank, int32_t dtio_unit, int32_t n_dtio, lfortran_dtio_write_fn *dtio_procs, ...);
LFORTRAN_API char* _lfortran_alloc_copy_free(lfortran_allocator_t* al, char* malloc_buf, int64_t size);


typedef struct type_info {
    char* name;  // Pointer to a null-terminated string representing the type name
    uint8_t* size;   // Size of the dynamic type
} type_info;

typedef struct __si_class_type_info {
    type_info base;                               // Inherits from type_info
    const struct __class_type_info* __base_type;  // Pointer to base class' type info
} __si_class_type_info;

static inline bool
is_equal(const struct type_info* x, const struct type_info* y);

static inline bool
search_dst_type(const struct __si_class_type_info* dynamic_type,
                const struct __si_class_type_info* dst_type);

LFORTRAN_API void*
__lfortran_dynamic_cast(const void* static_ptr,
                        const struct __si_class_type_info* dst_type,
                        bool match_exact_type);

// A type-info object as the LLVM backend emits it: `__family` is shared by
// all the specializations of a derived type with kind type parameters, and
// is NULL for any other type, which is its own family.
typedef struct __lfortran_type_info {
    __si_class_type_info base;
    const void* __family;
} __lfortran_type_info;

// SAME_TYPE_AS and EXTENDS_TYPE_OF of objects whose vtable pointers (or NULL
// for an unallocated unlimited polymorphic object) are given.
LFORTRAN_API int32_t _lfortran_same_type_as(const void* vptr_a,
                                            const void* vptr_b);
LFORTRAN_API int32_t _lfortran_extends_type_of(const void* vptr_a,
                                               const void* vptr_mold);

LFORTRAN_API void _lfortran_ieee_fmaq(const void *a, const void *b,
                                      const void *c, void *r);
LFORTRAN_API void _lfortran_ieee_fma10(const void *a, const void *b,
                                       const void *c, void *r);
LFORTRAN_API void _lfortran_ieee_next_afterq(const void *x, const void *y,
                                             void *r);
LFORTRAN_API void _lfortran_ieee_next_after10(const void *x, const void *y,
                                              void *r);
LFORTRAN_API int32_t _lfortran_ieee_get_rounding_mode(void);
LFORTRAN_API void _lfortran_ieee_set_rounding_mode(int32_t mode);
LFORTRAN_API int32_t _lfortran_ieee_support_rounding(int32_t mode);
LFORTRAN_API int32_t _lfortran_ieee_get_halting_mode(int32_t flag);
LFORTRAN_API void _lfortran_ieee_set_halting_mode(int32_t flag, int32_t halting);
LFORTRAN_API int32_t _lfortran_ieee_support_halting(int32_t flag);
LFORTRAN_API int32_t _lfortran_ieee_get_flag(int32_t flag);
LFORTRAN_API void _lfortran_ieee_set_flag(int32_t flag, int32_t value);
LFORTRAN_API int32_t _lfortran_ieee_support_flag(int32_t flag);

// Copy-in/copy-out helpers for passing a non-contiguous assumed-type
// (type(*)) array descriptor to an assumed-size type(*) buf(*) dummy.
// `dims` points to `rank` triples of {lower_bound, extent, stride} (CFI_dim_t
// layout with strides counted in elements of `elem_len` bytes).
LFORTRAN_API void* _lfortran_assumed_type_pack(
    void* raw_data, int64_t elem_len, int32_t rank,
    const int64_t* dims, int32_t* is_packed_out);
LFORTRAN_API void _lfortran_assumed_type_unpack_and_free(
    void* packed, void* raw_data, int64_t elem_len, int32_t rank,
    const int64_t* dims, int32_t is_packed, int32_t copy_out);


#ifdef __cplusplus
}
#endif

#endif
