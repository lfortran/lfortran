#ifndef LFORTRAN_PASS_INTRINSIC_ARRAY_FUNCTIONS_H
#define LFORTRAN_PASS_INTRINSIC_ARRAY_FUNCTIONS_H

#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/asr_utils.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/casting_utils.h>

#include <cmath>
#include <cstring>
#include <string>
#include <numeric>
#include <tuple>
#include <type_traits>

namespace LCompilers {

namespace ASRUtils {


// Converts an integer constant to the host element type used when folding
// array intrinsics; integer kinds must fit their bit width.
template <typename T>
inline T array_element_from_integer(int64_t value) {
    if constexpr (std::is_integral_v<T> && !std::is_same_v<T, bool>) {
        return checked_bit_pattern_cast<T>(value);
    } else {
        return static_cast<T>(value);
    }
}

// Converts a complex constant to the (real, imaginary) pair of the host
// precision used when folding array intrinsics.
template <typename T>
inline T complex_element_from_constant(const ASR::ComplexConstant_t *c) {
    return T(static_cast<typename T::first_type>(c->m_re),
        static_cast<typename T::second_type>(c->m_im));
}

// The largest number of elements of an array result that a bounded array
// intrinsic folder (`spread`) folds to an ArrayConstant. Folding huge array
// results at compile time bloats the generated binary with static constant
// data, while evaluating the call at run time compiles in milliseconds with
// low memory and binary size. Larger results are left to run time; in a
// constant expression they are then rejected as not constant.
constexpr int64_t array_fold_size_limit = 4096;

/************************* Intrinsic Array Functions **************************/
enum class IntrinsicArrayFunctions : int64_t {
    Any,
    All,
    Iany,
    Iall,
    Norm2,
    MatMul,
    MaxLoc,
    MaxVal,
    MinLoc,
    MinVal,
    FindLoc,
    Product,
    Shape,
    Coshape,
    Sum,
    Iparity,
    Transpose,
    Pack,
    Unpack,
    Count,
    Parity,
    DotProduct,
    Cshift,
    Eoshift,
    Spread,
    Reduce,
    ThisImageCoarray,
    ImageIndex,
    // ...
};

#define ARRAY_INTRINSIC_NAME_CASE(X)                                            \
    case (static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::X)) : {       \
        return #X;                                                              \
    }

inline std::string get_array_intrinsic_name(int64_t x) {
    switch (x) {
        ARRAY_INTRINSIC_NAME_CASE(Any)
        ARRAY_INTRINSIC_NAME_CASE(All)
        ARRAY_INTRINSIC_NAME_CASE(Iany)
        ARRAY_INTRINSIC_NAME_CASE(Iall)
        ARRAY_INTRINSIC_NAME_CASE(Norm2)
        ARRAY_INTRINSIC_NAME_CASE(MatMul)
        ARRAY_INTRINSIC_NAME_CASE(MaxLoc)
        ARRAY_INTRINSIC_NAME_CASE(MaxVal)
        ARRAY_INTRINSIC_NAME_CASE(MinLoc)
        ARRAY_INTRINSIC_NAME_CASE(MinVal)
        ARRAY_INTRINSIC_NAME_CASE(FindLoc)
        ARRAY_INTRINSIC_NAME_CASE(Product)
        ARRAY_INTRINSIC_NAME_CASE(Shape)
        ARRAY_INTRINSIC_NAME_CASE(Coshape)
        ARRAY_INTRINSIC_NAME_CASE(ThisImageCoarray)
        ARRAY_INTRINSIC_NAME_CASE(ImageIndex)
        ARRAY_INTRINSIC_NAME_CASE(Sum)
        ARRAY_INTRINSIC_NAME_CASE(Iparity)
        ARRAY_INTRINSIC_NAME_CASE(Transpose)
        ARRAY_INTRINSIC_NAME_CASE(Pack)
        ARRAY_INTRINSIC_NAME_CASE(Unpack)
        ARRAY_INTRINSIC_NAME_CASE(Count)
        ARRAY_INTRINSIC_NAME_CASE(Parity)
        ARRAY_INTRINSIC_NAME_CASE(DotProduct)
        ARRAY_INTRINSIC_NAME_CASE(Cshift)
        ARRAY_INTRINSIC_NAME_CASE(Eoshift)
        ARRAY_INTRINSIC_NAME_CASE(Spread)
        ARRAY_INTRINSIC_NAME_CASE(Reduce)
        default : {
            throw LCompilersException("pickle: intrinsic_id not implemented");
        }
    }
}

typedef ASR::expr_t* (ASRBuilder::*elemental_operation_func)(ASR::expr_t*,
    ASR::expr_t*);

typedef void (*verify_array_func)(ASR::expr_t*, ASR::ttype_t*,
    const Location&, diag::Diagnostics&,
    ASRUtils::IntrinsicArrayFunctions);

typedef void (*verify_array_function)(
    const ASR::IntrinsicArrayFunction_t&,
    diag::Diagnostics&);

namespace ArrIntrinsic {

static inline void verify_array_int_real_cmplx(ASR::expr_t* array, ASR::ttype_t* return_type,
    const Location& loc, diag::Diagnostics& diagnostics, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
    std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
    ASR::ttype_t* array_type = ASRUtils::expr_type(array);
    ASRUtils::require_impl(ASRUtils::is_integer(*array_type) ||
        ASRUtils::is_real(*array_type) ||
        ASRUtils::is_complex(*array_type),
        "Input to " + intrinsic_func_name + " intrinsic must be of integer, real or complex type, found: " +
        ASRUtils::get_type_code(array_type), loc, diagnostics);
    int array_n_dims = ASRUtils::extract_n_dims_from_ttype(array_type);
    ASRUtils::require_impl(array_n_dims > 0, "Input to " + intrinsic_func_name + " intrinsic must always be an array",
        loc, diagnostics);
    // `check_equal_type` will return `false` automatically for types that are not same, so pass `nullptr` for `expr`
    ASRUtils::require_impl(ASRUtils::check_equal_type(
        return_type, array_type, nullptr, nullptr, false),
        intrinsic_func_name + " intrinsic must return an output of the same type as input", loc, diagnostics);
    int return_n_dims = ASRUtils::extract_n_dims_from_ttype(return_type);
    ASRUtils::require_impl(return_n_dims == 0,
    intrinsic_func_name + " intrinsic output for array only input should be a scalar, found an array of " +
    std::to_string(return_n_dims), loc, diagnostics);
}

static inline void verify_array_int_real(ASR::expr_t* array, ASR::ttype_t* return_type,
    const Location& loc, diag::Diagnostics& diagnostics, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
    std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
    ASR::ttype_t* array_type = ASRUtils::expr_type(array);
    ASRUtils::require_impl(ASRUtils::is_integer(*array_type) ||
        ASRUtils::is_real(*array_type),
        "Input to " + intrinsic_func_name + " intrinsic must be of integer or real type, found: " +
        ASRUtils::get_type_code(array_type), loc, diagnostics);
    int array_n_dims = ASRUtils::extract_n_dims_from_ttype(array_type);
    ASRUtils::require_impl(array_n_dims > 0, "Input to " + intrinsic_func_name + " intrinsic must always be an array",
        loc, diagnostics);
    // `check_equal_type` will return `false` automatically for types that are not same, so pass `nullptr` for `expr`
    ASRUtils::require_impl(ASRUtils::check_equal_type(
        return_type, array_type, nullptr, nullptr, false),
        intrinsic_func_name + " intrinsic must return an output of the same type as input", loc, diagnostics);
    int return_n_dims = ASRUtils::extract_n_dims_from_ttype(return_type);
    ASRUtils::require_impl(return_n_dims == 0,
    intrinsic_func_name + " intrinsic output for array only input should be a scalar, found an array of " +
    std::to_string(return_n_dims), loc, diagnostics);
}

static inline void verify_array_dim(ASR::expr_t* array, ASR::expr_t* dim,
    ASR::ttype_t* return_type, const Location& loc, diag::Diagnostics& diagnostics, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
    std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
    ASR::ttype_t* array_type = ASRUtils::expr_type(array);
    ASRUtils::require_impl(ASRUtils::is_integer(*array_type) ||
        ASRUtils::is_real(*array_type) || ASRUtils::is_complex(*array_type),
        "Input to `" + intrinsic_func_name + "` intrinsic must be of integer, real or complex type, found: " +
    ASRUtils::get_type_code(array_type), loc, diagnostics);
    int array_n_dims = ASRUtils::extract_n_dims_from_ttype(array_type);
    ASRUtils::require_impl(array_n_dims > 0, "Input to `" + intrinsic_func_name + "` intrinsic must always be an array",
        loc, diagnostics);

    ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(dim)),
        "`dim` argument must be an integer", loc, diagnostics);

    // `check_equal_type` will return `false` automatically for types that are not same, so pass `nullptr` for `expr`
    ASRUtils::require_impl(ASRUtils::check_equal_type(
        return_type, array_type, nullptr, nullptr, false),
        intrinsic_func_name + " intrinsic must return an output of the same type as input", loc, diagnostics);
    int return_n_dims = ASRUtils::extract_n_dims_from_ttype(return_type);
    ASRUtils::require_impl(array_n_dims == return_n_dims + 1,
        intrinsic_func_name + " intrinsic output must return an array with dimension "
        "only 1 less than that of input array",
        loc, diagnostics);
}

static inline ASR::ttype_t* reduce_array_element_base_type(ASR::ttype_t* array_type) {
    ASR::ttype_t* elem = ASRUtils::type_get_past_allocatable_pointer(array_type);
    while (ASRUtils::is_array(elem)) {
        elem = ASRUtils::type_get_past_array(elem);
    }
    return elem;
}

static inline void verify_reduce_array(ASR::expr_t* array, ASR::ttype_t* return_type,
    const Location& loc, diag::Diagnostics& diagnostics, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
    std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
    ASR::ttype_t* array_type = ASRUtils::expr_type(array);
    ASR::ttype_t* elem = reduce_array_element_base_type(array_type);
    ASRUtils::require_impl(ASRUtils::is_integer(*elem) ||
        ASRUtils::is_real(*elem) ||
        ASRUtils::is_complex(*elem) ||
        ASR::is_a<ASR::StructType_t>(*elem),
        "Input to " + intrinsic_func_name + " intrinsic must be of integer, real, complex, or derived type, found: " +
        ASRUtils::get_type_code(array_type), loc, diagnostics);
    int array_n_dims = ASRUtils::extract_n_dims_from_ttype(array_type);
    ASRUtils::require_impl(array_n_dims > 0, "Input to " + intrinsic_func_name + " intrinsic must always be an array",
        loc, diagnostics);
    ASRUtils::require_impl(ASRUtils::check_equal_type(
        return_type, array_type, nullptr, nullptr, false),
        intrinsic_func_name + " intrinsic must return an output of the same type as input", loc, diagnostics);
    int return_n_dims = ASRUtils::extract_n_dims_from_ttype(return_type);
    ASRUtils::require_impl(return_n_dims == 0,
    intrinsic_func_name + " intrinsic output for array only input should be a scalar, found an array of " +
    std::to_string(return_n_dims), loc, diagnostics);
}

static inline void verify_reduce_array_dim(ASR::expr_t* array, ASR::expr_t* dim,
    ASR::ttype_t* return_type, const Location& loc, diag::Diagnostics& diagnostics, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
    std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
    ASR::ttype_t* array_type = ASRUtils::expr_type(array);
    ASR::ttype_t* elem = reduce_array_element_base_type(array_type);
    ASRUtils::require_impl(ASRUtils::is_integer(*elem) ||
        ASRUtils::is_real(*elem) ||
        ASRUtils::is_complex(*elem) ||
        ASR::is_a<ASR::StructType_t>(*elem),
        "Input to `" + intrinsic_func_name + "` intrinsic must be of integer, real, complex, or derived type, found: " +
    ASRUtils::get_type_code(array_type), loc, diagnostics);
    int array_n_dims = ASRUtils::extract_n_dims_from_ttype(array_type);
    ASRUtils::require_impl(array_n_dims > 0, "Input to `" + intrinsic_func_name + "` intrinsic must always be an array",
        loc, diagnostics);

    ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(dim)),
        "`dim` argument must be an integer", loc, diagnostics);

    ASRUtils::require_impl(ASRUtils::check_equal_type(
        return_type, array_type, nullptr, nullptr, false),
        intrinsic_func_name + " intrinsic must return an output of the same type as input", loc, diagnostics);
    int return_n_dims = ASRUtils::extract_n_dims_from_ttype(return_type);
    ASRUtils::require_impl(array_n_dims == return_n_dims + 1,
        intrinsic_func_name + " intrinsic output must return an array with dimension "
        "only 1 less than that of input array",
        loc, diagnostics);
}

static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x, diag::Diagnostics& diagnostics,
    ASRUtils::IntrinsicArrayFunctions intrinsic_func_id, verify_array_func verify_array) {
    std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
    ASRUtils::require_impl(x.n_args >= 1, intrinsic_func_name + " intrinsic must accept at least one argument",
        x.base.base.loc, diagnostics);
    ASRUtils::require_impl(x.m_args[0] != nullptr, "`array` argument to `" + intrinsic_func_name + "` intrinsic cannot be nullptr",
        x.base.base.loc, diagnostics);
    const int64_t id_array = 0, id_array_dim = 1, id_array_mask = 2, id_array_dim_mask = 3;
    switch( x.m_overload_id ) {
        case id_array: {
            break;
        }
        case id_array_mask: {
            ASRUtils::require_impl((x.n_args == 2 || x.n_args == 3) && x.m_args[1] != nullptr,
                "`mask` argument cannot be nullptr", x.base.base.loc, diagnostics);
            if (x.n_args == 3) {
                ASRUtils::require_impl(x.m_args[2] != nullptr &&
                    ASRUtils::is_logical(*ASRUtils::expr_type(x.m_args[2])) &&
                    !ASRUtils::is_array(ASRUtils::expr_type(x.m_args[2])),
                    "`mask` presence guard must be a scalar logical", x.base.base.loc, diagnostics);
            }
            verify_array(x.m_args[0], x.m_type, x.base.base.loc, diagnostics, intrinsic_func_id);
            break;
        }
        case id_array_dim: {
            break;
        }
        case id_array_dim_mask: {
            ASRUtils::require_impl((x.n_args == 3 || x.n_args == 4) && x.m_args[2] != nullptr,
                "`mask` argument cannot be nullptr", x.base.base.loc, diagnostics);
            ASRUtils::require_impl(x.n_args >= 2 && x.m_args[1] != nullptr,
                "`dim` argument to any intrinsic cannot be nullptr",
                x.base.base.loc, diagnostics);
            if (x.n_args == 4) {
                ASRUtils::require_impl(x.m_args[3] != nullptr &&
                    ASRUtils::is_logical(*ASRUtils::expr_type(x.m_args[3])) &&
                    !ASRUtils::is_array(ASRUtils::expr_type(x.m_args[3])),
                    "`mask` presence guard must be a scalar logical", x.base.base.loc, diagnostics);
            }
            verify_array_dim(x.m_args[0], x.m_args[1], x.m_type, x.base.base.loc, diagnostics, intrinsic_func_id);
            break;
        }
        default: {
            require_impl(false, "Unrecognised overload id in " + intrinsic_func_name + " intrinsic",
                         x.base.base.loc, diagnostics);
        }
    }
    if( x.m_overload_id == id_array_mask || x.m_overload_id == id_array_dim_mask ) {
        ASR::expr_t* mask = nullptr;
        if( x.m_overload_id == id_array_mask ) {
            mask = x.m_args[1];
        } else if( x.m_overload_id == id_array_dim_mask ) {
            mask = x.m_args[2];
        }
        ASR::dimension_t *array_dims, *mask_dims;
        ASR::ttype_t* array_type = ASRUtils::expr_type(x.m_args[0]);
        ASR::ttype_t* mask_type = ASRUtils::expr_type(mask);
        size_t array_n_dims = ASRUtils::extract_dimensions_from_ttype(array_type, array_dims);
        size_t mask_n_dims = ASRUtils::extract_dimensions_from_ttype(mask_type, mask_dims);
        if (mask_n_dims != 0) {
            ASRUtils::require_impl(ASRUtils::dimensions_compatible(array_dims, array_n_dims, mask_dims, mask_n_dims),
                "The dimensions of `array` and `mask` arguments of `" + intrinsic_func_name + "` intrinsic must be same",
                x.base.base.loc, diagnostics);
        }
    }
}

template<typename T>
T find_sum(size_t size, T* data, bool* mask = nullptr) {
    T result = 0;
    if (mask) {
        for (size_t i = 0; i < size; i++) {
            if (mask[i]) {
                result += data[i];
            }
        }
    } else {
        for (size_t i = 0; i < size; i++) {
            result += data[i];
        }
    }
    return result;
}

template<typename T>
T find_product(size_t size, T* data, bool* mask = nullptr) {
    T result = 1;
    if (mask) {
        for (size_t i = 0; i < size; i++) {
            if (mask[i]) {
                result *= data[i];
            }
        }
    } else {
        for (size_t i = 0; i < size; i++) {
            result *= data[i];
        }
    }
    return result;
}

template<typename T>
T find_iparity(size_t size, T* data, bool* mask = nullptr) {
    T result = 0;
    if (mask) {
        for (size_t i = 0; i < size; i++) {
            if (mask[i]) {
                result ^= data[i];
            }
        }
    } else {
        for (size_t i = 0; i < size; i++) {
            result ^= data[i];
        }
    }
    return result;
}

template<typename T>
T find_iany(size_t size, T* data, bool* mask = nullptr) {
    T result = 0;
    for (size_t i = 0; i < size; i++) {
        if (!mask || mask[i]) {
            result |= data[i];
        }
    }
    return result;
}

template<typename T>
T find_iall(size_t size, T* data, bool* mask = nullptr) {
    T result = ~T(0);
    for (size_t i = 0; i < size; i++) {
        if (!mask || mask[i]) {
            result &= data[i];
        }
    }
    return result;
}

// MINVAL (is_max = false) or MAXVAL (is_max = true) of the elements selected
// by `mask`. The reduction starts from the first selected element that is not
// a NaN and skips NaNs. If nothing is selected the result is the largest
// (MINVAL) or the most negative (MAXVAL) value of T, and if every selected
// element is a NaN the result is a NaN.
template<typename T, bool is_max>
T find_minval_maxval(size_t size, T* data, bool* mask) {
    T result = is_max ? std::numeric_limits<T>::lowest() : std::numeric_limits<T>::max();
    bool selected = false, found = false;
    for (size_t i = 0; i < size; i++) {
        if (mask && !mask[i]) continue;
        selected = true;
        if constexpr (std::is_floating_point<T>::value) {
            if (std::isnan(data[i])) continue;
        }
        if (!found || (is_max ? data[i] > result : data[i] < result)) {
            result = data[i];
            found = true;
        }
    }
    if (selected && !found) {
        // only reachable for a floating point T
        return std::numeric_limits<T>::quiet_NaN();
    }
    return result;
}

template<typename T>
T find_minval(size_t size, T* data, bool* mask = nullptr) {
    return find_minval_maxval<T, false>(size, data, mask);
}

template<typename T>
T find_maxval(size_t size, T* data, bool* mask = nullptr) {
    return find_minval_maxval<T, true>(size, data, mask);
}

// Folds sum, product, maxval and minval of a real(10), real(16) or
// complex(16) array constant exactly, in its host value type `T` (see
// ASRUtils::ExtendedReal). Nothing selected by the mask gives -huge for
// maxval and +huge for minval. Returns nullptr when the reduction is left to
// run time (a NaN operand).
template <typename T>
static inline ASR::expr_t *eval_extended_reduction(Allocator &al, const Location &loc,
        ASR::ttype_t *t, ASR::ArrayConstant_t *a, size_t size, const bool *mask_data,
        ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
    using F = ASRUtils::IntrinsicArrayFunctions;
    using R = ASRUtils::ExtendedReal<T>;
    bool is_complex = ASRUtils::is_complex(*ASRUtils::extract_type(t));
    T zero = R::from_double(0.0), one = R::from_double(1.0);
    T re = zero, im = zero;
    bool seen = false;
    for (size_t i = 0; i < size; i++) {
        if (mask_data && !mask_data[i]) continue;
        ASR::expr_t* e = ASRUtils::fetch_ArrayConstant_value(al, a, i);
        T x_re, x_im = zero;
        if (is_complex) {
            if (!R::get_complex(e, x_re, x_im)) return nullptr;
        } else {
            x_re = R::get(e);
        }
        if (R::isnan(x_re) || R::isnan(x_im)) return nullptr;
        if (!seen && intrinsic_func_id != F::Sum) {
            re = x_re; im = x_im;
            seen = true;
            continue;
        }
        seen = true;
        switch (intrinsic_func_id) {
            case F::Sum:
                re = R::add(re, x_re);
                im = R::add(im, x_im);
                break;
            case F::Product: {
                T new_re = R::sub(R::mul(re, x_re), R::mul(im, x_im));
                T new_im = R::add(R::mul(re, x_im), R::mul(im, x_re));
                re = new_re; im = new_im;
                break;
            }
            case F::MaxVal:
                if (R::cmp(x_re, re) > 0) re = x_re;
                break;
            case F::MinVal:
                if (R::cmp(x_re, re) < 0) re = x_re;
                break;
            default: return nullptr;
        }
    }
    if (!seen) {
        if (intrinsic_func_id == F::Sum) {
            re = zero; im = zero;
        } else if (intrinsic_func_id == F::Product) {
            re = one; im = zero;
        } else if (intrinsic_func_id == F::MaxVal) {
            return ASRUtils::get_minimum_value_with_given_type(al, t);
        } else if (intrinsic_func_id == F::MinVal) {
            return ASRUtils::get_maximum_value_with_given_type(al, t);
        } else {
            return nullptr;
        }
    }
    if (is_complex) {
        return R::make_complex(al, loc, re, im, t);
    }
    return R::make(al, loc, re, t);
}

static inline ASR::expr_t *eval_ArrIntrinsic(Allocator & al,
    const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
    diag::Diagnostics& diag, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id);

// The rank-1 sections along `dim` of a constant-shape array of type
// `array_type`, in column-major order of the other dimensions: section `r`
// has `extent` elements, the first at `first(r)` and consecutive ones
// `stride` apart. `size` is the size of the array and `result_extents` the
// shape of an array with one element per section.
struct DimSections {
    int64_t stride = 1, extent = 0, size = 1, result_size = 1;
    std::vector<int64_t> result_extents;
    int64_t first(int64_t r) const {
        return r % stride + (r / stride) * stride * extent;
    }
};

// Fills `s` for `dim` of `array_type`; false when a dimension is not a
// constant or `dim` is out of range.
static inline bool get_dim_sections(ASR::ttype_t *array_type, int64_t dim,
        DimSections &s) {
    ASR::dimension_t *dims = nullptr;
    int rank = checked_integer_cast<int>(
        ASRUtils::extract_dimensions_from_ttype(array_type, dims));
    if (dim < 1 || dim > rank) {
        return false;
    }
    for (int i = 0; i < rank; i++) {
        int64_t length = -1;
        if (!dims[i].m_length || !ASRUtils::extract_value(
                ASRUtils::expr_value(dims[i].m_length), length) || length < 0) {
            return false;
        }
        s.size *= length;
        if (i + 1 < dim) {
            s.stride *= length;
        }
        if (i + 1 == dim) {
            s.extent = length;
        } else {
            s.result_extents.push_back(length);
            s.result_size *= length;
        }
    }
    return true;
}

// A constant `dim` must be between 1 and the rank of `mask`. A rank that is
// not known here is not checked.
static inline bool check_mask_dim(ASR::expr_t* mask,
                                  ASR::expr_t* dim,
                                  const std::string& intrinsic_name,
                                  diag::Diagnostics& diag)
{
    int64_t dim_val = 0;
    int n_dims = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(mask));
    if (!dim || n_dims == 0
        || !ASRUtils::extract_int64_from_constant(ASRUtils::expr_value(dim), dim_val)
        || (dim_val > 0 && dim_val <= n_dims)) {
        return true;
    }
    diag.add(diag::Diagnostic("`dim` argument of the `" + intrinsic_name
                                  + "` intrinsic is out of bounds",
                              diag::Level::Error,
                              diag::Stage::Semantic,
                              { diag::Label("must have 0 < dim <= " + std::to_string(n_dims)
                                                + " for array of rank " + std::to_string(n_dims),
                                            { dim->base.loc }) }));
    return false;
}

// Folds a reduction of a constant logical `mask` (`args[0]`), such as count,
// any, all or parity. `reduce` maps the mask elements, in array element
// order, to the constant of type `element_type`. For a scalar result `t` it
// gets the whole mask; for an array result each element of the result is
// `reduce` of a rank-1 section of the mask along the constant `dim`
// (`args[1]`). Returns nullptr when the mask, its shape or `dim` is not
// constant.
template <typename Reduce>
static inline ASR::expr_t *eval_mask_reduction(Allocator &al,
        const Location &loc, ASR::ttype_t *t, Vec<ASR::expr_t*> &args,
        Reduce reduce) {
    if (args.size() < 1 || !args[0] || !ASR::is_a<ASR::ArrayConstant_t>(*args[0])) {
        return nullptr;
    }
    ASR::ArrayConstant_t *mask = ASR::down_cast<ASR::ArrayConstant_t>(args[0]);
    // Logical data is stored as one `bool` per element, whatever the kind.
    bool *data = (bool *) mask->m_data;
    int64_t size = ASRUtils::get_fixed_size_of_array(mask->m_type);
    ASR::ttype_t *element_type = ASRUtils::extract_type(t);
    if (!ASRUtils::is_array(t)) {
        return reduce(std::vector<bool>(data, data + size), element_type);
    }
    DimSections s;
    int64_t dim_val = 0;
    if (args.size() < 2 || !args[1] ||
            !ASRUtils::extract_int64_from_constant(args[1], dim_val) ||
            !get_dim_sections(mask->m_type, dim_val, s) ||
            s.size != size || static_cast<int>(s.result_extents.size()) !=
                ASRUtils::extract_n_dims_from_ttype(t)) {
        return nullptr;
    }
    std::vector<ASR::expr_t*> results;
    for (int64_t r = 0; r < s.result_size; r++) {
        std::vector<bool> section;
        for (int64_t k = 0; k < s.extent; k++) {
            section.push_back(data[s.first(r) + k * s.stride]);
        }
        results.push_back(reduce(section, element_type));
    }
    ASRBuilder b(al, loc);
    return b.ArrayConstant(results, element_type, false,
        b.Array(s.result_extents, element_type));
}

// With `dim` and an array of rank > 1 the result is an array: each element
// is the reduction of a rank-1 section of `array` (and of an array `mask`)
// along `dim`, in column-major order of the other dimensions. Every section
// is folded by `eval_section(section_args, element_type)`, the evaluation
// without `dim`, so all types and kinds, masks and zero-size sections are
// folded the same way as there. Returns nullptr when any section is left to
// run time.
template <typename EvalSection>
static inline ASR::expr_t *eval_reduction_along_dim(Allocator & al,
    const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
    EvalSection eval_section) {
    int64_t dim = 0;
    if (args.size() < 2 || !args[0] || !ASR::is_a<ASR::ArrayConstant_t>(*args[0]) ||
            !args[1] || !ASRUtils::extract_int64_from_constant(args[1], dim)) {
        return nullptr;
    }
    ASR::ArrayConstant_t *a = ASR::down_cast<ASR::ArrayConstant_t>(args[0]);
    ASR::expr_t *mask = args.size() > 2 ? args[2] : nullptr;
    ASR::ArrayConstant_t *mask_array = nullptr;
    if (mask) {
        if (ASR::is_a<ASR::ArrayConstant_t>(*mask)) {
            mask_array = ASR::down_cast<ASR::ArrayConstant_t>(mask);
        } else if (!ASR::is_a<ASR::LogicalConstant_t>(*mask)) {
            return nullptr;
        }
    }
    DimSections s;
    if (!get_dim_sections(a->m_type, dim, s) ||
            static_cast<int>(s.result_extents.size()) !=
                ASRUtils::extract_n_dims_from_ttype(t)) {
        return nullptr;
    }
    if (s.size != ASRUtils::get_fixed_size_of_array(a->m_type) || (mask_array &&
            s.size != ASRUtils::get_fixed_size_of_array(mask_array->m_type))) {
        return nullptr;
    }
    ASRBuilder b(al, loc);
    ASR::ttype_t *element_type = ASRUtils::extract_type(t);
    ASR::ttype_t *array_element_type = ASRUtils::extract_type(a->m_type);
    std::vector<ASR::expr_t*> results;
    for (int64_t r = 0; r < s.result_size; r++) {
        int64_t first = s.first(r);
        std::vector<ASR::expr_t*> section, mask_section;
        for (int64_t k = 0; k < s.extent; k++) {
            section.push_back(ASRUtils::fetch_ArrayConstant_value(al, a, first + k * s.stride));
            if (mask_array) {
                mask_section.push_back(ASRUtils::fetch_ArrayConstant_value(al,
                    mask_array, first + k * s.stride));
            }
        }
        Vec<ASR::expr_t*> section_args; section_args.reserve(al, 2);
        section_args.push_back(al, b.ArrayConstant(section, array_element_type, false));
        if (mask_array) {
            section_args.push_back(al, b.ArrayConstant(mask_section,
                ASRUtils::extract_type(mask_array->m_type), false));
        } else if (mask) {
            section_args.push_back(al, mask);
        }
        ASR::expr_t *value = eval_section(section_args, element_type);
        if (!value) return nullptr;
        results.push_back(value);
    }
    return b.ArrayConstant(results, element_type, false,
        b.Array(s.result_extents, element_type));
}

static inline ASR::expr_t *eval_ArrIntrinsic_along_dim(Allocator & al,
    const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
    diag::Diagnostics& diag, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
    return eval_reduction_along_dim(al, loc, t, args,
        [&](Vec<ASR::expr_t*>& section_args, ASR::ttype_t *element_type) {
            return eval_ArrIntrinsic(al, loc, element_type, section_args,
                diag, intrinsic_func_id);
        });
}

static inline ASR::expr_t *eval_ArrIntrinsic(Allocator & al,
    const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
    diag::Diagnostics& diag, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
    ASRBuilder b(al, loc);
    if (args.size() < 1) return nullptr;
    ASR::expr_t* array = args[0];
    if (!array) return nullptr;
    if (ASRUtils::is_array(t)) {
        return eval_ArrIntrinsic_along_dim(al, loc, t, args, diag, intrinsic_func_id);
    }
    ASR::expr_t* value = nullptr, *args_value0 = nullptr;
    ASR::ArrayConstant_t *a = nullptr;
    size_t size = 0;
    int64_t kind = ASRUtils::extract_kind_from_ttype_t(t);
    if (ASR::is_a<ASR::ArrayConstant_t>(*array)) {
        a = ASR::down_cast<ASR::ArrayConstant_t>(array);
        size = ASRUtils::get_fixed_size_of_array(a->m_type);
        if (size == 0 && (intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::Iparity ||
                intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::Iany)) {
            return ASRUtils::make_IntegerConstant_util(al, loc, 0, t);
        }
        if (size == 0 && intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::Iall) {
            return ASRUtils::make_IntegerConstant_util(al, loc, -1, t);
        }
        bool is_max_or_min = intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::MaxVal ||
                             intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::MinVal;
        if (size == 0 && is_max_or_min && ASRUtils::is_character(*t)) {
            // MAXVAL of a zero sized character array is a string of char(0) and
            // MINVAL of one is a string of char(n - 1), the last character of
            // the collating sequence (Fortran 2018, 16.9.126 and 16.9.135).
            // A length or a kind we cannot fold gives nullptr, leaving the
            // reduction to be evaluated at runtime.
            ASR::ttype_t* string_type = ASRUtils::extract_type(t);
            if (ASRUtils::extract_kind_from_ttype_t(string_type) != 1) {
                return nullptr;
            }
            return ASRUtils::get_string_filled_with_char(al, string_type,
                intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::MinVal ? 0xff : 0);
        }
        if (size == 0 && intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::MaxVal) {
            return ASRUtils::get_minimum_value_with_given_type(al, t);
        }
        if (size == 0 && intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::MinVal) {
            return ASRUtils::get_maximum_value_with_given_type(al, t);
        }
        if (size == 0 && intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::Product) {
            return ASRUtils::get_constant_one_with_given_type(al, t);
        }
        if (size == 0 && intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::Sum) {
            return ASRUtils::get_constant_zero_with_given_type(al, t);
        }
        args_value0 = ASRUtils::fetch_ArrayConstant_value(al, a, 0);
        if (!args_value0) return nullptr;
    } else {
        return nullptr;
    }
    ASR::ArrayConstant_t *mask = nullptr;
    ASR::expr_t* dim = b.i32(1);
    if (args.size() > 1 && args[1] && is_logical(*ASRUtils::expr_type(args[1]))) {
        if (ASR::is_a<ASR::ArrayConstant_t>(*args[1])) {
            mask = ASR::down_cast<ASR::ArrayConstant_t>(args[1]);
        } else if (ASR::is_a<ASR::LogicalConstant_t>(*args[1])) {
            std::vector<ASR::expr_t*> mask_values(size, args[1]);
            ASR::expr_t *arr = b.ArrayConstant(mask_values, logical, false);
            mask = ASR::down_cast<ASR::ArrayConstant_t>(arr);
        } else {
            return nullptr;
        }
    } else if (args.size() > 2 && args[2]) {
        if (ASR::is_a<ASR::ArrayConstant_t>(*args[2])) {
            mask = ASR::down_cast<ASR::ArrayConstant_t>(args[2]);
        } else if (ASR::is_a<ASR::LogicalConstant_t>(*args[2])) {
            std::vector<ASR::expr_t*> mask_values(size, args[2]);
            ASR::expr_t *arr = b.ArrayConstant(mask_values, logical, false);
            mask = ASR::down_cast<ASR::ArrayConstant_t>(arr);
        } else {
            return nullptr;
        }
    }
    bool *mask_data = nullptr;
    bool is_kind16 = ASRUtils::is_kind16_array_constant(array);
    bool is_real10 = ASRUtils::is_real10_array_constant(array);
    if ((is_kind16 || is_real10) && !ASRUtils::is_array(t) &&
            (intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::Sum ||
             intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::Product ||
             intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::MaxVal ||
             intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::MinVal)) {
        bool *reduction_mask = mask ? (bool*)(mask->m_data) : nullptr;
        return is_kind16
            ? eval_extended_reduction<lf_float128>(al, loc, t, a, size,
                reduction_mask, intrinsic_func_id)
            : eval_extended_reduction<long double>(al, loc, t, a, size,
                reduction_mask, intrinsic_func_id);
    }
    if (is_real10) return nullptr;
    switch( intrinsic_func_id ) {
        case ASRUtils::IntrinsicArrayFunctions::Sum: {
            if (mask) mask_data = (bool*)(mask->m_data);
            if (ASR::is_a<ASR::ArrayConstant_t>(*array) && ASR::is_a<ASR::IntegerConstant_t>(*dim)) {
                if (ASR::is_a<ASR::IntegerConstant_t>(*args_value0)) {
                    if (kind == 16) {
                        lf_int128 acc = lf_i128_zero();
                        const uint8_t* raw = static_cast<const uint8_t*>(a->m_data);
                        for (size_t i = 0; i < size; i++) {
                            if (!mask_data || mask_data[i]) {
                                lf_int128 elem;
                                std::memcpy(elem.bytes, raw + 16 * i, 16);
                                acc = lf_i128_add(acc, elem);
                            }
                        }
                        return ASRUtils::make_IntegerConstant_i16(al, loc, acc, t);
                    }
                    int64_t result = 0;
                    switch (kind) {
                        case 1: result = find_sum(size, (int8_t*)(a->m_data), mask_data); break;
                        case 2: result = find_sum(size, (int16_t*)(a->m_data), mask_data); break;
                        case 4: result = find_sum(size, (int32_t*)(a->m_data), mask_data); break;
                        case 8: result = find_sum(size, (int64_t*)(a->m_data), mask_data); break;
                        default: break;
                    }
                    value = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
                        loc, result, t));
                } else if (ASR::is_a<ASR::RealConstant_t>(*args_value0)) {
                    if (kind == 4) {
                        float result = 0.0;
                        result += find_sum(size, (float*)(a->m_data), mask_data);
                        value = ASRUtils::EXPR(ASR::make_RealConstant_t(al,
                            loc, result, t));
                    } else if (kind == 8) {
                        double result = 0.0;
                        result += find_sum(size, (double*)(a->m_data), mask_data);
                        value = ASRUtils::EXPR(ASR::make_RealConstant_t(al,
                            loc, result, t));
                    }
                } else if (ASR::is_a<ASR::ComplexConstant_t>(*args_value0)) {
                    if (kind == 4) {
                        std::complex<float> result = {0.0, 0.0};
                        if (mask) {
                            for (size_t i = 0; i < size; i++) {
                                if (mask_data[i]) {
                                    result.real(result.real() + *(((float*)(a->m_data)) + 2*i));
                                    result.imag(result.imag() + *(((float*)(a->m_data)) + 2*i + 1));
                                }
                            }
                        } else {
                            for (size_t i = 0; i < size; i++) {
                                result.real(result.real() + *(((float*)(a->m_data)) + 2*i));
                                result.imag(result.imag() + *(((float*)(a->m_data)) + 2*i + 1));
                            }
                        }
                        value = ASRUtils::EXPR(ASRUtils::make_ComplexConstant_util(al,
                            loc, result.real(), result.imag(), t));
                    } else if (ASRUtils::extract_kind_from_ttype_t(t) == 8) {
                        std::complex<double> result = {0.0, 0.0};
                        if (mask) {
                            for (size_t i = 0; i < size; i++) {
                                if (mask_data[i]) {
                                    result.real(result.real() + *(((double*)(a->m_data)) + 2*i));
                                    result.imag(result.imag() + *(((double*)(a->m_data)) + 2*i + 1));
                                }
                            }
                        } else {
                            for (size_t i = 0; i < size; i++) {
                                result.real(result.real() + *(((double*)(a->m_data)) + 2*i));
                                result.imag(result.imag() + *(((double*)(a->m_data)) + 2*i + 1));
                            }
                        }
                        value = ASRUtils::EXPR(ASRUtils::make_ComplexConstant_util(al,
                            loc, result.real(), result.imag(), t));
                    }
                }
            }
            return value;
        }
        case ASRUtils::IntrinsicArrayFunctions::Product: {
            if (mask) mask_data = (bool*)(mask->m_data);
            if (ASR::is_a<ASR::ArrayConstant_t>(*array)) {
                if (ASR::is_a<ASR::IntegerConstant_t>(*args_value0)) {
                    if (kind == 16) {
                        lf_int128 acc = lf_i128_one();
                        const uint8_t* raw = static_cast<const uint8_t*>(a->m_data);
                        for (size_t i = 0; i < size; i++) {
                            if (!mask_data || mask_data[i]) {
                                lf_int128 elem;
                                std::memcpy(elem.bytes, raw + 16 * i, 16);
                                acc = lf_i128_mul(acc, elem);
                            }
                        }
                        return ASRUtils::make_IntegerConstant_i16(al, loc, acc, t);
                    }
                    int64_t result = 1;
                    switch (kind) {
                        case 1: result = find_product(size, (int8_t*)(a->m_data), mask_data); break;
                        case 2: result = find_product(size, (int16_t*)(a->m_data), mask_data); break;
                        case 4: result = find_product(size, (int32_t*)(a->m_data), mask_data); break;
                        case 8: result = find_product(size, (int64_t*)(a->m_data), mask_data); break;
                        default: break;
                    }
                    value = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
                        loc, result, t));
                } else if (ASR::is_a<ASR::RealConstant_t>(*args_value0)) {
                    if (kind == 4) {
                        float result = 1.0;
                        result = find_product(size, (float*)(a->m_data), mask_data);
                        value = ASRUtils::EXPR(ASR::make_RealConstant_t(al,
                            loc, result, t));
                    } else if (kind == 8) {
                        double result = 1.0;
                        result = find_product(size, (double*)(a->m_data), mask_data);
                        value = ASRUtils::EXPR(ASR::make_RealConstant_t(al,
                            loc, result, t));
                    }
                } else if (ASR::is_a<ASR::ComplexConstant_t>(*args_value0)) {
                    if (ASRUtils::extract_kind_from_ttype_t(t) == 4) {
                        std::complex<float> result = {*(float*)(a->m_data), *((float*)(a->m_data) + 1)};
                        float temp_real = result.real();
                        float temp_imag = result.imag();
                        if (mask) {
                            for (size_t i = 1; i < size; i++) {
                                if (mask_data[i]) {
                                    result.real(temp_real * *(((float*)(a->m_data)) + 2*i) - temp_imag * *(((float*)(a->m_data)) + 2*i + 1));
                                    result.imag(temp_real * *(((float*)(a->m_data)) + 2*i + 1) + temp_imag * *(((float*)(a->m_data)) + 2*i));
                                    temp_real = result.real();
                                    temp_imag = result.imag();
                                }
                            }
                        } else {
                            for (size_t i = 1; i < size; i++) {
                                result.real(temp_real * *(((float*)(a->m_data)) + 2*i) - temp_imag * *(((float*)(a->m_data)) + 2*i + 1));
                                result.imag(temp_real * *(((float*)(a->m_data)) + 2*i + 1) + temp_imag * *(((float*)(a->m_data)) + 2*i));
                                temp_real = result.real();
                                temp_imag = result.imag();
                            }
                        }
                        value = ASRUtils::EXPR(ASRUtils::make_ComplexConstant_util(al,
                            loc, result.real(), result.imag(), t));
                    } else if (ASRUtils::extract_kind_from_ttype_t(t) == 8) {
                        std::complex<double> result = {*(double*)(a->m_data), *((double*)(a->m_data) + 1)};
                        double temp_real = result.real();
                        double temp_imag = result.imag();
                        if (mask) {
                            for (size_t i =  1; i < size; i++) {
                                if (mask_data[i]) {
                                    // x1*x2 - y1*y2 + i(x1*y2 + x2*y1)
                                    result.real(temp_real * *(((double*)(a->m_data)) + 2*i) - temp_imag * *(((double*)(a->m_data)) + 2*i + 1));
                                    result.imag(temp_real * *(((double*)(a->m_data)) + 2*i + 1) + temp_imag * *(((double*)(a->m_data)) + 2*i));
                                    temp_real = result.real();
                                    temp_imag = result.imag();
                                }
                            }
                        } else {
                            for (size_t i = 1; i < size; i++) {
                                result.real(temp_real * *(((double*)(a->m_data)) + 2*i) - temp_imag * *(((double*)(a->m_data)) + 2*i + 1));
                                result.imag(temp_real * *(((double*)(a->m_data)) + 2*i + 1) + temp_imag * *(((double*)(a->m_data)) + 2*i));
                                temp_real = result.real();
                                temp_imag = result.imag();
                            }
                        }
                        value = ASRUtils::EXPR(ASRUtils::make_ComplexConstant_util(al,
                            loc, result.real(), result.imag(), t));
                    }
                }
            }
            return value;
        }
        case ASRUtils::IntrinsicArrayFunctions::Iparity: {
            if (mask) mask_data = (bool*)(mask->m_data);
            if (ASR::is_a<ASR::ArrayConstant_t>(*array)) {
                if (kind == 16) {
                    lf_int128 acc = lf_i128_zero();
                    const uint8_t* raw = static_cast<const uint8_t*>(a->m_data);
                    for (size_t i = 0; i < size; i++) {
                        if (!mask_data || mask_data[i]) {
                            lf_int128 elem;
                            std::memcpy(elem.bytes, raw + 16 * i, 16);
                            acc = lf_i128_xor(acc, elem);
                        }
                    }
                    return ASRUtils::make_IntegerConstant_i16(al, loc, acc, t);
                }
                int64_t result = 0;
                switch (kind) {
                    case 1: result = find_iparity(size, (int8_t*)(a->m_data), mask_data); break;
                    case 2: result = find_iparity(size, (int16_t*)(a->m_data), mask_data); break;
                    case 4: result = find_iparity(size, (int32_t*)(a->m_data), mask_data); break;
                    case 8: result = find_iparity(size, (int64_t*)(a->m_data), mask_data); break;
                    default: break;
                }
                value = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
                    loc, result, t));
            }
            return value;
        }
        case ASRUtils::IntrinsicArrayFunctions::Iany: {
            if (mask) mask_data = (bool*)(mask->m_data);
            if (kind == 16) {
                lf_int128 acc = lf_i128_zero();
                const uint8_t* raw = static_cast<const uint8_t*>(a->m_data);
                for (size_t i = 0; i < size; i++) {
                    if (!mask_data || mask_data[i]) {
                        lf_int128 elem;
                        std::memcpy(elem.bytes, raw + 16 * i, 16);
                        acc = lf_i128_or(acc, elem);
                    }
                }
                return ASRUtils::make_IntegerConstant_i16(al, loc, acc, t);
            }
            int64_t result = 0;
            switch (kind) {
                case 1: result = find_iany(size, (int8_t*)(a->m_data), mask_data); break;
                case 2: result = find_iany(size, (int16_t*)(a->m_data), mask_data); break;
                case 4: result = find_iany(size, (int32_t*)(a->m_data), mask_data); break;
                case 8: result = find_iany(size, (int64_t*)(a->m_data), mask_data); break;
                default: return nullptr;
            }
            return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, result, t));
        }
        case ASRUtils::IntrinsicArrayFunctions::Iall: {
            if (mask) mask_data = (bool*)(mask->m_data);
            if (kind == 16) {
                lf_int128 acc = lf_i128_from_i64(-1);
                const uint8_t* raw = static_cast<const uint8_t*>(a->m_data);
                for (size_t i = 0; i < size; i++) {
                    if (!mask_data || mask_data[i]) {
                        lf_int128 elem;
                        std::memcpy(elem.bytes, raw + 16 * i, 16);
                        acc = lf_i128_and(acc, elem);
                    }
                }
                return ASRUtils::make_IntegerConstant_i16(al, loc, acc, t);
            }
            int64_t result = -1;
            switch (kind) {
                case 1: result = find_iall(size, (int8_t*)(a->m_data), mask_data); break;
                case 2: result = find_iall(size, (int16_t*)(a->m_data), mask_data); break;
                case 4: result = find_iall(size, (int32_t*)(a->m_data), mask_data); break;
                case 8: result = find_iall(size, (int64_t*)(a->m_data), mask_data); break;
                default: return nullptr;
            }
            return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, result, t));
        }
        case ASRUtils::IntrinsicArrayFunctions::MinVal: {
            if (ASR::is_a<ASR::ArrayConstant_t>(*array)) {
                if (mask) mask_data = (bool*)(mask->m_data);
                if (ASR::is_a<ASR::IntegerConstant_t>(*args_value0)) {
                    if (kind == 16) {
                        lf_int128 acc = lf_i128_max();
                        const uint8_t* raw = static_cast<const uint8_t*>(a->m_data);
                        for (size_t i = 0; i < size; i++) {
                            if (!mask_data || mask_data[i]) {
                                lf_int128 elem;
                                std::memcpy(elem.bytes, raw + 16 * i, 16);
                                if (lf_i128_cmp(elem, acc) < 0) acc = elem;
                            }
                        }
                        return ASRUtils::make_IntegerConstant_i16(al, loc, acc, t);
                    }
                    int64_t result = std::numeric_limits<int64_t>::max();
                    switch (kind) {
                        case 1: result = find_minval(size, (int8_t*)(a->m_data), mask_data); break;
                        case 2: result = find_minval(size, (int16_t*)(a->m_data), mask_data); break;
                        case 4: result = find_minval(size, (int32_t*)(a->m_data), mask_data); break;
                        case 8: result = find_minval(size, (int64_t*)(a->m_data), mask_data); break;
                        default: break;
                    }
                    value = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
                        loc, result, t));
                } else if (ASR::is_a<ASR::RealConstant_t>(*args_value0)) {
                    if (kind == 4) {
                        float result = find_minval(size, (float*)(a->m_data), mask_data);
                        value = ASRUtils::EXPR(ASR::make_RealConstant_t(al,
                            loc, result, t));
                    } else if (kind == 8) {
                        double result = find_minval(size, (double*)(a->m_data), mask_data);
                        value = ASRUtils::EXPR(ASR::make_RealConstant_t(al,
                            loc, result, t));
                    }
                }
            }
            return value;
        }
        case ASRUtils::IntrinsicArrayFunctions::MaxVal: {
            if (ASR::is_a<ASR::ArrayConstant_t>(*array)) {
                if (mask) mask_data = (bool*)(mask->m_data);
                if (ASR::is_a<ASR::IntegerConstant_t>(*args_value0)) {
                    if (kind == 16) {
                        lf_int128 acc = lf_i128_min();
                        const uint8_t* raw = static_cast<const uint8_t*>(a->m_data);
                        for (size_t i = 0; i < size; i++) {
                            if (!mask_data || mask_data[i]) {
                                lf_int128 elem;
                                std::memcpy(elem.bytes, raw + 16 * i, 16);
                                if (lf_i128_cmp(elem, acc) > 0) acc = elem;
                            }
                        }
                        return ASRUtils::make_IntegerConstant_i16(al, loc, acc, t);
                    }
                    int64_t result = std::numeric_limits<int64_t>::min();
                    switch (kind) {
                        case 1: result = find_maxval(size, (int8_t*)(a->m_data), mask_data); break;
                        case 2: result = find_maxval(size, (int16_t*)(a->m_data), mask_data); break;
                        case 4: result = find_maxval(size, (int32_t*)(a->m_data), mask_data); break;
                        case 8: result = find_maxval(size, (int64_t*)(a->m_data), mask_data); break;
                        default: break;
                    }
                    value = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
                        loc, result, t));
                } else if (ASR::is_a<ASR::RealConstant_t>(*args_value0)) {
                    if (kind == 4) {
                        float result = find_maxval(size, (float*)(a->m_data), mask_data);
                        value = ASRUtils::EXPR(ASR::make_RealConstant_t(al,
                            loc, result, t));
                    } else if (kind == 8) {
                        double result = find_maxval(size, (double*)(a->m_data), mask_data);
                        value = ASRUtils::EXPR(ASR::make_RealConstant_t(al,
                            loc, result, t));
                    }
                }
            }
            return value;
        }
        default: {
            return value;
        }
    }
    return nullptr;
}

static inline void fill_dimensions_for_ArrIntrinsic(Allocator& al, size_t n_dims,
    ASR::expr_t* array, ASR::expr_t* dim, diag::Diagnostics& diag, bool runtime_dim,
    Vec<ASR::dimension_t>& dims) {
    Location loc; loc.first = 1, loc.last = 1;
    dims.reserve(al, n_dims);
    for( size_t it = 0; it < n_dims; it++ ) {
        Vec<ASR::expr_t*> args_merge; args_merge.reserve(al, 3);
        ASRUtils::ASRBuilder b(al, loc);
        args_merge.push_back(al, b.ArraySize(array, b.i32(it+1), int32));
        args_merge.push_back(al, b.ArraySize(array, b.i32(it+2), int32));
        args_merge.push_back(al, b.Lt(b.i32(it+1), dim));
        ASR::expr_t* merge = EXPR(Merge::create_Merge(al, loc, args_merge, diag));
        ASR::dimension_t dim;
        dim.loc = array->base.loc;
        dim.m_start = b.i32(1);
        dim.m_length = runtime_dim ? merge : nullptr;
        dims.push_back(al, dim);
    }
}

// The result of an array-valued intrinsic is indexed from 1 whatever the
// lower bounds of its arguments, so a result dimension takes only the extent
// of the argument dimension it comes from, never its lower bound. A dimension
// whose extent is not known here stays deferred.
static inline ASR::dimension_t result_dim(ASRBuilder& b, ASR::expr_t* length) {
    return b.set_dim(length ? b.i32(1) : nullptr, length);
}

static inline bool is_same_shape(ASR::expr_t* &array, ASR::expr_t* &mask, const std::string &intrinsic_func_name, diag::Diagnostics &diag, const std::vector<Location> &location) {
    ASR::ttype_t* array_type = ASRUtils::expr_type(array);
    ASR::ttype_t* mask_type = ASRUtils::expr_type(mask);
    ASR::dimension_t* mask_dims = nullptr;
    ASR::dimension_t* array_dims = nullptr;
    int array_n_dims = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(array_type, array_dims));
    int mask_n_dims = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(mask_type, mask_dims));
    if (array_n_dims != mask_n_dims) {
        diag.add(diag::Diagnostic("The ranks of the `array` and `mask` arguments of the `" + intrinsic_func_name + "` intrinsic must be the same",
        diag::Level::Error,
        diag::Stage::Semantic,
        {diag::Label("`array` is rank " + std::to_string(array_n_dims) + ", but `mask` is rank " + std::to_string(mask_n_dims), location)}));
        return false;
    }
    for (int i = 0; i < array_n_dims; i++) {
        if (array_dims[i].m_length != nullptr && mask_dims[i].m_length != nullptr && !(ASRUtils::expr_equal(array_dims[i].m_length, mask_dims[i].m_length))) {
                diag.add(diag::Diagnostic("The shapes of the `array` and `mask` arguments of the `" + intrinsic_func_name + "` intrinsic must be the same",
                diag::Level::Error,
                diag::Stage::Semantic,
                {diag::Label("`array` has shape " + ASRUtils::type_encode_dims(array_n_dims, array_dims) +
                ", but `mask` has shape " + ASRUtils::type_encode_dims(mask_n_dims, mask_dims), location)}));
                return false;
        }
    }
    return true;
}

// Whether `expr` is a pure designator (a variable or chain of scalar
// derived-type component references rooted at a variable) that can be
// queried with `allocated` or `associated` without re-evaluating calls.
static inline bool is_pure_designator(ASR::expr_t* expr) {
    while (expr != nullptr && ASR::is_a<ASR::StructInstanceMember_t>(*expr)) {
        ASR::StructInstanceMember_t* m =
            ASR::down_cast<ASR::StructInstanceMember_t>(expr);
        if (ASRUtils::is_array(ASRUtils::expr_type(m->m_v))) {
            return false;
        }
        expr = ASRUtils::get_past_array_physical_cast(m->m_v);
    }
    return expr != nullptr && ASR::is_a<ASR::Var_t>(*expr);
}

// Per Fortran 2018 15.5.2.12, an absent optional dummy argument, an
// unallocated allocatable, or a disassociated pointer passed to a
// nonallocatable nonpointer optional dummy (such as `mask` or `back` of an
// array intrinsic) must be treated as absent. Returns a scalar logical(4)
// expression that is `.true.` iff `arg` is present at run time, or nullptr
// when `arg` is statically guaranteed to be present.
static inline ASR::expr_t* optional_arg_presence(Allocator& al, ASR::expr_t* arg) {
    if (arg == nullptr) {
        return nullptr;
    }
    ASR::expr_t* base = ASRUtils::get_past_array_physical_cast(arg);
    ASR::Variable_t* var = ASRUtils::expr_to_variable_or_null(base);
    bool is_optional_dummy = var != nullptr &&
        var->m_presence == ASR::presenceType::Optional;
    ASR::ttype_t* base_type = ASRUtils::expr_type(base);
    bool pure_desig = is_pure_designator(base);
    bool is_alloc = pure_desig && ASRUtils::is_allocatable(base_type);
    bool is_ptr = pure_desig && ASRUtils::is_pointer(base_type);
    if (!is_optional_dummy && !is_alloc && !is_ptr) {
        return nullptr;
    }
    const Location& loc = arg->base.loc;
    ASR::ttype_t* log4 = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
    ASR::expr_t* is_present = nullptr;
    if (is_optional_dummy) {
        Vec<ASR::expr_t*> present_args; present_args.reserve(al, 1);
        present_args.push_back(al, base);
        is_present = ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(
            al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::Present),
            present_args.p, present_args.n, 0, log4, nullptr));
    }
    ASR::expr_t* is_status_present = nullptr;
    if (is_alloc) {
        Vec<ASR::expr_t*> alloc_args; alloc_args.reserve(al, 1);
        alloc_args.push_back(al, base);
        is_status_present = ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(
            al, loc, static_cast<int64_t>(IntrinsicImpureFunctions::Allocated),
            alloc_args.p, alloc_args.n, 0, log4, nullptr));
    } else if (is_ptr) {
        is_status_present = ASRUtils::EXPR(ASR::make_PointerAssociated_t(
            al, loc, base, nullptr, log4, nullptr));
    }
    if (is_present && is_status_present) {
        ASRBuilder b(al, loc);
        return ASRUtils::EXPR(ASR::make_IfExp_t(al, loc, is_present,
            is_status_present, b.bool_t(false, log4), log4, nullptr));
    }
    return is_present ? is_present : is_status_present;
}

// An absent optional dummy passed as a scalar argument of an intrinsic function
// that has a default value counts as absent there (F2023 15.5.2.13), so it
// becomes `present(arg) ? arg : default_val`. Any other `arg` is returned as is.
static inline ASR::expr_t* scalar_or_default_if_absent(Allocator& al,
        ASR::expr_t* arg, double default_val) {
    ASR::Variable_t* var = ASRUtils::expr_to_variable_or_null(arg);
    if (!var || var->m_presence != ASR::presenceType::Optional) {
        return arg;
    }
    ASR::ttype_t* arg_type = ASRUtils::type_get_past_allocatable_pointer(
        ASRUtils::expr_type(arg));
    // The type of an invalid argument is reported later.
    if (!ASR::is_a<ASR::Integer_t>(*arg_type) && !ASR::is_a<ASR::Real_t>(*arg_type) &&
            !ASR::is_a<ASR::Logical_t>(*arg_type)) {
        return arg;
    }
    const Location& loc = arg->base.loc;
    ASR::ttype_t* log4 = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
    Vec<ASR::expr_t*> present_args; present_args.reserve(al, 1);
    present_args.push_back(al, arg);
    ASR::expr_t* is_present = ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(
        al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::Present),
        present_args.p, present_args.n, 0, log4, nullptr));
    // Both arms have to be values of the result type. `arg` can be allocatable
    // or a pointer, also only later, when it is shared in an OpenMP region.
    ASR::cast_kindType to_value = ASR::is_a<ASR::Integer_t>(*arg_type)
        ? ASR::cast_kindType::IntegerToInteger : ASR::is_a<ASR::Real_t>(*arg_type)
        ? ASR::cast_kindType::RealToReal : ASR::cast_kindType::LogicalToLogical;
    ASR::expr_t* arg_value = ASRUtils::EXPR(ASR::make_Cast_t(al, loc, arg,
        to_value, arg_type, nullptr, nullptr));
    ASRBuilder b(al, loc);
    return ASRUtils::EXPR(ASR::make_IfExp_t(al, loc, is_present, arg_value,
        b.constant_t(default_val, arg_type), arg_type, nullptr));
}

// An absent optional dummy passed as a scalar logical intrinsic argument
// (such as scalar `mask` or `back`) becomes `present(arg) ? arg : default_val`.
static inline ASR::expr_t* scalar_logical_or_default_if_absent(Allocator& al,
        ASR::expr_t* arg, bool default_val) {
    if (arg == nullptr) {
        return nullptr;
    }
    ASR::ttype_t* raw_type = ASRUtils::expr_type(arg);
    if (ASRUtils::is_allocatable(raw_type) || ASRUtils::is_pointer(raw_type)) {
        return arg;
    }
    return scalar_or_default_if_absent(al, arg, default_val);
}

static inline ASR::asr_t* create_ArrIntrinsic(
    Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args,
    diag::Diagnostics& diag, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
    std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
    int64_t id_array = 0, id_array_dim = 1, id_array_mask = 2, id_array_dim_mask = 3;
    int64_t overload_id = id_array;

    ASR::expr_t* array = args[0];
    ASR::expr_t *dim = nullptr;
    ASR::expr_t *mask = nullptr;
    ASR::ttype_t* array_type = ASRUtils::expr_type(array);
    if (!is_array(array_type)){
        append_error(diag, "Argument to intrinsic `" + intrinsic_func_name + "` is expected to be an array, found: " + type_to_str_fortran_expr(array_type, array), loc);
        return nullptr;
    }
    if (args[1]) {
        if (is_integer(*ASRUtils::expr_type(args[1]))) {
            dim = args[1];
            if ( ASRUtils::is_value_constant(dim) ) {
                int64_t dim_val = extract_dim_value_int(dim);
                int n_dims = ASRUtils::extract_n_dims_from_ttype(array_type);
                if (dim_val <= 0 || dim_val > n_dims) {
                    diag.add(diag::Diagnostic("`dim` argument of the `" + intrinsic_func_name + "` intrinsic is out of bounds",
                    diag::Level::Error,
                    diag::Stage::Semantic,
                    {diag::Label("Must have 0 < dim <= " + std::to_string(n_dims) + " for array of rank " + std::to_string(n_dims), { args[1]->base.loc })}));
                    return nullptr;
                }
            }
            if (args[2] && is_logical(*ASRUtils::expr_type(args[2]))) {
                mask = args[2];
                if (!ASRUtils::is_value_constant(mask) && ASRUtils::is_array(ASRUtils::expr_type(mask))) {
                    if (!is_same_shape(array, mask, intrinsic_func_name, diag, {args[0]->base.loc, args[2]->base.loc})) {
                        return nullptr;
                    }
                }
            } else if (args[2]) {
                append_error(diag, "`mask` argument to `" + intrinsic_func_name + "` must be a scalar or array of logical type",
                    args[2]->base.loc);
                return nullptr;
            }
        } else if (is_logical(*ASRUtils::expr_type(args[1]))) {
            if (args[2]) {
                append_error(diag, "`dim` argument of `" + intrinsic_func_name + "` intrinsic must be INTEGER",
                    args[1]->base.loc);
                return nullptr;
            }
            mask = args[1];
            if (!ASRUtils::is_value_constant(mask) && ASRUtils::is_array(ASRUtils::expr_type(mask))) {
                if (!is_same_shape(array, mask, intrinsic_func_name, diag, {args[0]->base.loc, args[1]->base.loc})) {
                    return nullptr;
                }
            }
        } else {
            append_error(diag, "`dim` argument of `" + intrinsic_func_name + "` intrinsic must be INTEGER",
                args[1]->base.loc);
            return nullptr;
        }
    } else if (args[2]) {
        if (!is_logical(*ASRUtils::expr_type(args[2]))) {
            diag.add(diag::Diagnostic("'mask' argument of '" + to_lower(intrinsic_func_name) +
                "' intrinsic must be logical",
                diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {loc})}));
            return nullptr;
        }
        mask = args[2];
    }
    if (dim) {
        size_t dim_rank = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(dim));
        if( dim_rank != 0 || !is_integer(*ASRUtils::expr_type(dim))) {
            append_error(diag, "`dim` argument to `" + intrinsic_func_name + "` must be a scalar and of integer type",
                dim->base.loc);
            return nullptr;
        }
        overload_id = id_array_dim;
    }
    ASR::expr_t* mask_present = nullptr;
    if (mask) {
        if(!is_logical(*ASRUtils::expr_type(mask))) {
            append_error(diag, "`mask` argument to `" + intrinsic_func_name + "` must be a scalar or array of logical type",
                mask->base.loc);
            return nullptr;
        }
        if (!ASRUtils::is_array(ASRUtils::expr_type(mask))) {
            mask = scalar_logical_or_default_if_absent(al, mask, true);
            ASR::expr_t* mask_val = ASRUtils::expr_value(mask);
            if (mask_val && ASR::is_a<ASR::LogicalConstant_t>(*mask_val)) {
                bool mask_bool = ASR::down_cast<ASR::LogicalConstant_t>(mask_val)->m_value;
                if (mask_bool) {
                    mask = nullptr;
                }
            }
        } else {
            mask_present = optional_arg_presence(al, mask);
        }
        if (mask) {
            overload_id = id_array_mask;
        }
    }
    if (dim && mask) {
        overload_id = id_array_dim_mask;
    }
    if (overload_id != id_array && ASRUtils::is_character(*ASRUtils::expr_type(array))) {
        append_error(diag, "`dim` and `mask` arguments to `" + intrinsic_func_name +
            "` are not implemented yet for arrays of character type", loc);
        return nullptr;
    }

    ASR::expr_t *value = nullptr;
    bool runtime_dim = false;
    bool can_eval_compile_time = true;
    Vec<ASR::expr_t*> arg_values;
    arg_values.reserve(al, 3);
    ASR::expr_t *array_value = ASRUtils::expr_value(array);
    if (!array_value) {
        can_eval_compile_time = false;
    }
    arg_values.push_back(al, array_value);
    if( dim ) {
        ASR::expr_t *dim_value = ASRUtils::expr_value(dim);
        runtime_dim = dim_value == nullptr;
        if (!dim_value) {
            can_eval_compile_time = false;
        }
        arg_values.push_back(al, dim_value);
    }
    if( mask ) {
        ASR::expr_t *mask_value = ASRUtils::expr_value(mask);
        if (!mask_value || mask_present != nullptr) {
            can_eval_compile_time = false;
        }
        arg_values.push_back(al, mask_value);
    }

    ASR::ttype_t* return_type = nullptr;
    if( overload_id == id_array || overload_id == id_array_mask ) {
        ASR::ttype_t* type = ASRUtils::type_get_past_allocatable(
        ASRUtils::type_get_past_pointer(array_type));
        return_type = ASRUtils::duplicate_type_without_dims(al, type, loc);
        if (ASR::is_a<ASR::String_t>(*return_type) &&
            ASR::down_cast<ASR::String_t>(return_type)->m_len_kind ==
                ASR::string_length_kindType::DeferredLength) {
            // A deferred length string is only representable as an allocatable;
            // the reduction allocates it to `len(array)`
            return_type = ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc, return_type));
        }
    } else if( overload_id == id_array_dim || overload_id == id_array_dim_mask ) {
        Vec<ASR::dimension_t> dims;
        size_t n_dims = ASRUtils::extract_n_dims_from_ttype(array_type);
        fill_dimensions_for_ArrIntrinsic(al, (int64_t) n_dims - 1,
            args[0], args[1], diag, runtime_dim, dims);
        ASR::ttype_t* base_array_type = ASRUtils::type_get_past_allocatable_pointer(array_type);
        return_type = ASRUtils::duplicate_type(al, base_array_type, &dims, ASR::array_physical_typeType::DescriptorArray, true);
        if ( (int64_t) n_dims == 1 ) {
            // For the arrays of rank 1, we return a scalar value
            // instead of an array. Currently `return_type` in case of
            // allocatable will be `Allocatable( integer 4 )` and hence
            // we need to remove the allocatable part.
            return_type = ASRUtils::type_get_past_pointer(
                ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_array(return_type)));
        }
    }
    if (can_eval_compile_time) {
        value = eval_ArrIntrinsic(al, loc, return_type, arg_values, diag, intrinsic_func_id);
        if (value && ASRUtils::is_array(return_type)) {
            // The folded value has the extents of the result, which are
            // deferred in `return_type`
            return_type = ASRUtils::duplicate_type(al, ASRUtils::expr_type(value));
        }
    }

    Vec<ASR::expr_t*> arr_intrinsic_args;
    arr_intrinsic_args.reserve(al, 4);
    arr_intrinsic_args.push_back(al, array);
    if( dim ) {
        arr_intrinsic_args.push_back(al, dim);
    }
    if( mask ) {
        arr_intrinsic_args.push_back(al, mask);
        if( mask_present ) {
            arr_intrinsic_args.push_back(al, mask_present);
        }
    }
    return ASRUtils::make_IntrinsicArrayFunction_t_util(al, loc,
        static_cast<int64_t>(intrinsic_func_id),
        arr_intrinsic_args.p, arr_intrinsic_args.n, overload_id, return_type, value);
}

// A deferred length, or a length expression that is not a constant
static inline bool has_non_constant_length(ASR::String_t* str_type) {
    return str_type->m_len_kind == ASR::string_length_kindType::DeferredLength
        || (str_type->m_len_kind == ASR::string_length_kindType::ExpressionLength
            && !ASRUtils::is_value_constant(str_type->m_len));
}

// A dummy of a generated array intrinsic can have neither a deferred length
// nor a length expression of the caller, so it gets an assumed length
static inline ASR::ttype_t* assumed_length_if_not_constant(Allocator& al, ASR::ttype_t* type) {
    ASR::ttype_t* element_type = ASRUtils::extract_type(type);
    if (!ASR::is_a<ASR::String_t>(*element_type)) {
        return type;
    }
    ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(element_type);
    if (!has_non_constant_length(str_type)) {
        return type;
    }
    ASRBuilder b(al, type->base.loc);
    ASR::ttype_t* assumed_length_type = b.String(nullptr,
        ASR::string_length_kindType::AssumedLength, str_type->m_physical_type,
        str_type->m_kind);
    if (!ASRUtils::is_array(type)) {
        return assumed_length_type;
    }
    ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(
        ASRUtils::type_get_past_allocatable_pointer(type));
    return ASRUtils::make_Array_t_util(al, type->base.loc, assumed_length_type,
        array_type->m_dims, array_type->n_dims, ASR::abiType::Source, true,
        array_type->m_physical_type, true);
}

// The `result` dummy of a generated array intrinsic is declared with an assumed
// length unless it is allocatable or a pointer; the caller passes a temporary
// that already has the length.
static inline ASR::ttype_t* result_dummy_type(Allocator& al, ASR::ttype_t* type) {
    if (ASRUtils::is_allocatable_or_pointer(type)) {
        return type;
    }
    return assumed_length_if_not_constant(al, type);
}

// Seeds a character reduction with its identity value: a string as long as the
// elements of `array` with every character equal to `fill`. Every element of
// `array` compares greater than a string of char(0) and smaller than a string
// of char(255), so seeding this way also gives an empty `array` (a zero sized
// array, or one fully masked out) the result the standard requires
// (Fortran 2018, 16.9.126 and 16.9.135).
static inline void seed_string_reduction(Allocator& al, const Location& loc,
    SymbolTable* fn_scope, Vec<ASR::stmt_t*>& fn_body, ASRBuilder& b,
    ASR::expr_t* return_var, ASR::expr_t* array, unsigned char fill) {
    ASR::ttype_t* return_type = ASRUtils::expr_type(return_var);
    ASR::expr_t* identity = ASRUtils::get_string_filled_with_char(al,
        ASRUtils::extract_type(return_type), fill);
    if (identity) {
        fn_body.push_back(al, b.Assignment(return_var, identity));
        return;
    }
    // The length of the elements of `array` is only known at runtime
    if (ASRUtils::is_allocatable(return_type)) {
        fn_body.push_back(al, b.Allocate(return_var, nullptr, 0, b.StringLen(array)));
    }
    ASR::expr_t* idx = b.Variable(fn_scope,
        fn_scope->get_unique_name("_lcompilers_string_seed_idx", false),
        int32, ASR::intentType::Local);
    fn_body.push_back(al, b.DoLoop(idx, b.i32(1), b.StringLen(array), {
        b.Assignment(b.StringSection(return_var, idx, idx),
            b.StringConstant(std::string(1, (char) fill), character(1)))
    }));
}

// Whether the reduction of `array` with `elemental_operation` is MAXVAL or
// MINVAL of a real array.
static inline bool is_real_extremum(elemental_operation_func elemental_operation,
        ASR::expr_t* array) {
    return (elemental_operation == &ASRBuilder::Max ||
            elemental_operation == &ASRBuilder::Min) &&
        ASRUtils::is_real(*ASRUtils::expr_type(array));
}

// `result` updated with `element`. MAXVAL and MINVAL of a real array replace
// `result` only with an element that is better, so that a NaN is skipped. This
// is a single compare and select, which LLVM can vectorize.
static inline ASR::expr_t* accumulate_element(ASRBuilder& b,
        elemental_operation_func elemental_operation, ASR::expr_t* result,
        ASR::expr_t* element) {
    return is_real_extremum(elemental_operation, element) ?
        (b.*elemental_operation)(element, result) :
        (b.*elemental_operation)(result, element);
}

// The update of the second loop of MAXVAL and MINVAL of a real array (see
// refine_real_extremum): the first element is taken as it is, whatever its
// value, and a later one if it is better or the result is a NaN.
static inline ASR::stmt_t* select_real_extremum(ASRBuilder& b,
        elemental_operation_func elemental_operation, ASR::expr_t* result,
        ASR::expr_t* element, ASR::expr_t* found) {
    ASR::expr_t* is_better = elemental_operation == &ASRBuilder::Max ?
        b.Gt(element, result) : b.Lt(element, result);
    return b.If(b.Or(b.Not(found), b.Or(is_better, b.NotEq(result, result))), {
        b.Assignment(result, element),
        b.Assignment(found, b.logical_true())
    }, {});
}

// MAXVAL (MINVAL) of a real array starts from -huge (huge), which is the
// result when no element is selected, but which no -Infinity (Infinity) or
// NaN element replaces. So if the result is still the initial value after the
// loop over `array`, the elements are visited again to find the largest
// (smallest) of them, or NaN if there is nothing else:
//     if (result == initial_value) then
//         found = .false.
//         do ...
//             if (mask(...)) select_real_extremum(result, array(...), found)
//         end do
//     end if
// With `dim`, this is done for each element of the result. `dim` and `mask`
// are nullptr if not present. Other reductions need no second loop.
static inline void refine_real_extremum(Allocator& al, const Location& loc,
    ASR::expr_t* array, ASR::expr_t* dim, ASR::expr_t* mask, ASR::expr_t* result,
    SymbolTable* fn_scope, Vec<ASR::stmt_t*>& fn_body,
    get_initial_value_func get_initial_value, elemental_operation_func elemental_operation,
    int index_kind) {
    if (!is_real_extremum(elemental_operation, array)) {
        return;
    }
    ASRBuilder b(al, loc);
    ASR::ttype_t* array_type = ASRUtils::expr_type(array);
    int n_dims = ASRUtils::extract_n_dims_from_ttype(array_type);
    Vec<ASR::expr_t*> idx_vars;
    PassUtils::create_idx_vars(idx_vars, n_dims, loc, al, fn_scope, "_k", index_kind);
    ASR::expr_t* found = b.Variable(fn_scope, fn_scope->get_unique_name("found", false),
        logical, ASR::intentType::Local);

    // A loop nest over the dimensions `dims`, the first one innermost
    auto loop_over = [&](std::vector<int> dims, auto body) {
        Vec<ASR::expr_t*> loop_vars;
        loop_vars.reserve(al, dims.size());
        for (int d: dims) {
            loop_vars.push_back(al, idx_vars[d - 1]);
        }
        Vec<ASR::stmt_t*> doloop_body;
        return b.create_do_loop(loc, array, loop_vars, dims, doloop_body,
            [&]() { doloop_body.push_back(al, body()); }, index_kind);
    };
    auto refine = [&](ASR::expr_t* result_ref, std::vector<int> reduced_dims) {
        ASR::stmt_t* loop = loop_over(reduced_dims, [&]() {
            ASR::stmt_t* select = select_real_extremum(b, elemental_operation, result_ref,
                PassUtils::create_array_ref(array, idx_vars, al), found);
            if (mask == nullptr) {
                return select;
            }
            return b.If(ASRUtils::is_array(ASRUtils::expr_type(mask)) ?
                PassUtils::create_array_ref(mask, idx_vars, al) : mask, {select}, {});
        });
        ASR::expr_t* initial_val = get_initial_value(al,
            ASRUtils::duplicate_type_without_dims(al, array_type, loc));
        return b.If(b.Eq(result_ref, initial_val),
            {b.Assignment(found, b.logical_false()), loop}, {});
    };

    if (dim == nullptr) {
        std::vector<int> all_dims;
        for (int i = 1; i <= n_dims; i++) {
            all_dims.push_back(i);
        }
        fn_body.push_back(al, refine(result, all_dims));
        return;
    }
    std::vector<ASR::stmt_t*> else_body;
    for (int i = 1; i <= n_dims; i++) {
        std::vector<int> result_dims;
        Vec<ASR::expr_t*> result_idx_vars;
        result_idx_vars.reserve(al, n_dims);
        for (int j = 1; j <= n_dims; j++) {
            if (j != i) {
                result_dims.push_back(j);
                result_idx_vars.push_back(al, idx_vars[j - 1]);
            }
        }
        ASR::expr_t* result_ref = PassUtils::create_array_ref(result, result_idx_vars, al);
        auto refine_element = [&]() { return refine(result_ref, {i}); };
        ASR::stmt_t* stmt = result_dims.empty() ? refine_element() :
            loop_over(result_dims, refine_element);
        else_body = {b.If(b.Eq(dim, b.i_t(i, ASRUtils::expr_type(dim))), {stmt}, else_body)};
    }
    fn_body.push_back(al, else_body[0]);
}

static inline void generate_body_for_array_input(Allocator& al, const Location& loc,
    ASR::expr_t* array, ASR::expr_t* return_var, SymbolTable* fn_scope,
    Vec<ASR::stmt_t*>& fn_body, get_initial_value_func get_initial_value, elemental_operation_func elemental_operation,
    int index_kind = 4) {
    ASRBuilder builder(al, loc);
    Vec<ASR::expr_t*> idx_vars;
    Vec<ASR::stmt_t*> doloop_body;
    builder.generate_reduction_intrinsic_stmts_for_scalar_output(loc,
        array, fn_scope, fn_body, idx_vars, doloop_body,
        [=, &al, &fn_body, &builder] {
            ASR::ttype_t* array_type = ASRUtils::expr_type(array);
            ASR::ttype_t* element_type = ASRUtils::duplicate_type_without_dims(al, array_type, loc);
            if (ASR::is_a<ASR::String_t>(*element_type)) {
                seed_string_reduction(al, loc, fn_scope, fn_body, builder,
                    return_var, array,
                    elemental_operation == &ASRBuilder::Min ? 0xff : 0);
            } else {
                ASR::expr_t* initial_val = get_initial_value(al, element_type);
                ASR::stmt_t* return_var_init = builder.Assignment(return_var, initial_val);
                fn_body.push_back(al, return_var_init);
            }
        },
        [=, &al, &idx_vars, &doloop_body, &builder] () {
            ASR::expr_t* array_ref = PassUtils::create_array_ref(array, idx_vars, al);
            ASR::ttype_t* array_type = ASRUtils::expr_type(array);
            ASR::ttype_t* element_type = ASRUtils::duplicate_type_without_dims(al, array_type, loc);
            if (ASR::is_a<ASR::String_t>(*element_type)) {
                ASR::expr_t* cond = nullptr;
                if (elemental_operation == &ASRBuilder::Min) {
                    cond = builder.Lt(array_ref, return_var);
                } else {
                    cond = builder.Gt(array_ref, return_var);
                }
                std::vector<ASR::stmt_t*> if_body;
                if_body.push_back(builder.Assignment(return_var, array_ref));
                doloop_body.push_back(al, builder.If(cond, if_body, {}));
            } else {
                ASR::expr_t* elemental_operation_val = accumulate_element(
                    builder, elemental_operation, return_var, array_ref);
                ASR::stmt_t* loop_invariant = builder.Assignment(return_var, elemental_operation_val);
                doloop_body.push_back(al, loop_invariant);
            }
        }, index_kind);
    refine_real_extremum(al, loc, array, nullptr, nullptr, return_var, fn_scope, fn_body,
        get_initial_value, elemental_operation, index_kind);
}

static inline void generate_body_for_array_mask_input(Allocator& al, const Location& loc,
    ASR::expr_t* array, ASR::expr_t* mask, ASR::expr_t* return_var, SymbolTable* fn_scope,
    Vec<ASR::stmt_t*>& fn_body, get_initial_value_func get_initial_value, elemental_operation_func elemental_operation,
    int index_kind = 4) {
    ASRBuilder builder(al, loc);
    Vec<ASR::expr_t*> idx_vars;
    Vec<ASR::stmt_t*> doloop_body;
    builder.generate_reduction_intrinsic_stmts_for_scalar_output(loc,
        array, fn_scope, fn_body, idx_vars, doloop_body,
        [=, &al, &fn_body, &builder] {
            ASR::ttype_t* array_type = ASRUtils::expr_type(array);
            ASR::ttype_t* element_type = ASRUtils::duplicate_type_without_dims(al, array_type, loc);
            ASR::expr_t* initial_val = get_initial_value(al, element_type);
            ASR::stmt_t* return_var_init = builder.Assignment(return_var, initial_val);
            fn_body.push_back(al, return_var_init);
        },
        [=, &al, &idx_vars, &doloop_body, &builder] () {
            ASR::expr_t* array_ref = PassUtils::create_array_ref(array, idx_vars, al);
            ASR::expr_t* mask_ref = ASRUtils::is_array(ASRUtils::expr_type(mask)) ?
                PassUtils::create_array_ref(mask, idx_vars, al) : mask;
            ASR::expr_t* elemental_operation_val = accumulate_element(
                builder, elemental_operation, return_var, array_ref);
            ASR::stmt_t* loop_invariant = builder.Assignment(return_var, elemental_operation_val);
            Vec<ASR::stmt_t*> if_mask;
            if_mask.reserve(al, 1);
            if_mask.push_back(al, loop_invariant);
            ASR::stmt_t* if_mask_ = ASRUtils::STMT(ASR::make_If_t(al, loc,
                                        nullptr,
                                        mask_ref, if_mask.p, if_mask.size(),
                                        nullptr, 0));
            doloop_body.push_back(al, if_mask_);
    }, index_kind);
    refine_real_extremum(al, loc, array, nullptr, mask, return_var, fn_scope, fn_body,
        get_initial_value, elemental_operation, index_kind);
}

static inline void generate_body_for_array_dim_input(
    Allocator& al, const Location& loc,
    ASR::expr_t* array, ASR::expr_t* dim, ASR::expr_t* result,
    SymbolTable* fn_scope, Vec<ASR::stmt_t*>& fn_body, get_initial_value_func get_initial_value,
    elemental_operation_func elemental_operation, int index_kind = 4) {
    ASRBuilder builder(al, loc);
    Vec<ASR::expr_t*> idx_vars, target_idx_vars;
    Vec<ASR::stmt_t*> doloop_body;
    builder.generate_reduction_intrinsic_stmts_for_array_output(
        loc, array, dim, fn_scope, fn_body,
        idx_vars, target_idx_vars, doloop_body,
        [=, &al, &fn_body, &builder] () {
            ASR::ttype_t* array_type = ASRUtils::expr_type(array);
            ASR::expr_t* initial_val = get_initial_value(al, array_type);
            ASR::stmt_t* result_init = builder.Assignment(result, initial_val);
            fn_body.push_back(al, result_init);
        },
        [=, &al, &idx_vars, &target_idx_vars, &doloop_body, &builder, &result] () {
            ASR::expr_t* result_ref = PassUtils::create_array_ref(result, target_idx_vars, al);
            ASR::expr_t* array_ref = PassUtils::create_array_ref(array, idx_vars, al);
            ASR::expr_t* elemental_operation_val = accumulate_element(
                builder, elemental_operation, result_ref, array_ref);
            ASR::stmt_t* loop_invariant = builder.Assignment(result_ref, elemental_operation_val);
            doloop_body.push_back(al, loop_invariant);
        }, index_kind);
    refine_real_extremum(al, loc, array, dim, nullptr, result, fn_scope, fn_body,
        get_initial_value, elemental_operation, index_kind);
}

static inline void generate_body_for_array_dim_mask_input(
    Allocator& al, const Location& loc,
    ASR::expr_t* array, ASR::expr_t* dim,
    ASR::expr_t* mask, ASR::expr_t* result,
    SymbolTable* fn_scope, Vec<ASR::stmt_t*>& fn_body,
    get_initial_value_func get_initial_value, elemental_operation_func elemental_operation,
    int index_kind = 4) {
    ASRBuilder builder(al, loc);
    Vec<ASR::expr_t*> idx_vars, target_idx_vars;
    Vec<ASR::stmt_t*> doloop_body;
    builder.generate_reduction_intrinsic_stmts_for_array_output(
        loc, array, dim, fn_scope, fn_body,
        idx_vars, target_idx_vars, doloop_body,
        [=, &al, &fn_body, &builder] () {
            ASR::ttype_t* array_type = ASRUtils::expr_type(array);
            ASR::expr_t* initial_val = get_initial_value(al, array_type);
            ASR::stmt_t* result_init = builder.Assignment(result, initial_val);
            fn_body.push_back(al, result_init);
        },
        [=, &al, &idx_vars, &target_idx_vars, &doloop_body, &builder, &result] () {
            ASR::expr_t* result_ref = PassUtils::create_array_ref(result, target_idx_vars, al);
            ASR::expr_t* array_ref = PassUtils::create_array_ref(array, idx_vars, al);
            ASR::expr_t* mask_ref = ASRUtils::is_array(ASRUtils::expr_type(mask)) ?
                PassUtils::create_array_ref(mask, idx_vars, al) : mask;
            ASR::expr_t* elemental_operation_val = accumulate_element(
                builder, elemental_operation, result_ref, array_ref);
            ASR::stmt_t* loop_invariant = builder.Assignment(result_ref, elemental_operation_val);
            Vec<ASR::stmt_t*> if_mask;
            if_mask.reserve(al, 1);
            if_mask.push_back(al, loop_invariant);
            ASR::stmt_t* if_mask_ = ASRUtils::STMT(ASR::make_If_t(al, loc,
                                        nullptr,
                                        mask_ref, if_mask.p, if_mask.size(),
                                        nullptr, 0));
            doloop_body.push_back(al, if_mask_);
        }, index_kind
    );
    refine_real_extremum(al, loc, array, dim, mask, result, fn_scope, fn_body,
        get_initial_value, elemental_operation, index_kind);
}

static inline ASR::symbol_t* get_procedure_sym_from_expr(ASR::expr_t* op_expr) {
    if (ASR::is_a<ASR::Var_t>(*op_expr)) {
        return ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::Var_t>(op_expr)->m_v);
    }
    return nullptr;
}

static inline ASR::expr_t* make_reduce_op_call(Allocator& al, const Location& loc,
        ASRBuilder& builder, ASR::expr_t* op_var,
        ASR::expr_t* lhs, ASR::expr_t* rhs, ASR::ttype_t* result_elem_type) {
    ASR::symbol_t* op_sym = get_procedure_sym_from_expr(op_var);
    LCOMPILERS_ASSERT(op_sym);
    Vec<ASR::call_arg_t> ca;
    ca.reserve(al, 2);
    ASR::call_arg_t a1, a2;
    a1.loc = loc;
    a1.m_value = lhs;
    a2.loc = loc;
    a2.m_value = rhs;
    ca.push_back(al, a1);
    ca.push_back(al, a2);
    return builder.Call(op_sym, ca, result_elem_type, nullptr);
}

// Returns the derived type of the elements `reduce` is applied to, or nullptr
// if they are not of a derived type.
static inline ASR::symbol_t* get_reduce_struct_sym(ASR::expr_t* array_expr,
        ASR::symbol_t* caller_array_struct_sym) {
    if (!ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(
            ASRUtils::expr_type(array_expr)))) {
        return nullptr;
    }
    ASR::symbol_t* s = ASRUtils::get_struct_sym_from_struct_expr(array_expr);
    if (s == nullptr) {
        s = caller_array_struct_sym;
    }
    if (s == nullptr) {
        throw LCompilersException("reduce: cannot resolve derived type for array argument");
    }
    return s;
}

// Assigns the zero a reduction starts from to `target`, whose derived type
// is `struct_sym`, or nullptr if it has none.
//
// A derived type is zeroed component by component, parent components first,
// and an array of a derived type element by element. Allocatable and pointer
// components are left unallocated or disassociated. Any other array is
// assigned a scalar zero, so the zero is never built element by element.
static inline void push_reduce_zero_assignment(Allocator& al, const Location& loc,
        ASRBuilder& builder, ASR::expr_t* target, ASR::symbol_t* struct_sym,
        SymbolTable* fn_scope, Vec<ASR::stmt_t*>& body) {
    ASR::ttype_t* target_type = ASRUtils::expr_type(target);
    if (struct_sym == nullptr) {
        body.push_back(al, builder.Assignment(target,
            ASRUtils::get_constant_zero_with_given_type(al, target_type)));
        return;
    }
    if (ASRUtils::is_array(target_type)) {
        int n_dims = ASRUtils::extract_n_dims_from_ttype(target_type);
        Vec<ASR::expr_t*> idx_vars;
        PassUtils::create_idx_vars(idx_vars, n_dims, loc, al, fn_scope, "_z");
        Vec<ASR::stmt_t*> element_body;
        element_body.reserve(al, 1);
        push_reduce_zero_assignment(al, loc, builder,
            PassUtils::create_array_ref(target, idx_vars, al, fn_scope),
            struct_sym, fn_scope, element_body);
        if (element_body.size() == 0) {
            return;
        }
        // The first dimension varies fastest, so its loop is innermost.
        std::vector<ASR::stmt_t*> loop_body(element_body.p,
            element_body.p + element_body.size());
        for (int d = 0; d < n_dims; d++) {
            loop_body = {builder.DoLoop(idx_vars[d],
                PassUtils::get_bound(target, d + 1, "lbound", al),
                PassUtils::get_bound(target, d + 1, "ubound", al), loop_body)};
        }
        body.push_back(al, loop_body[0]);
        return;
    }
    ASR::Struct_t* derived = ASR::down_cast<ASR::Struct_t>(
        ASRUtils::symbol_get_past_external(struct_sym));
    if (derived->m_parent != nullptr) {
        push_reduce_zero_assignment(al, loc, builder, target, derived->m_parent,
            fn_scope, body);
    }
    for (size_t i = 0; i < derived->n_members; i++) {
        ASR::symbol_t* member = derived->m_symtab->get_symbol(derived->m_members[i]);
        if (!ASR::is_a<ASR::Variable_t>(*member)) {
            continue;
        }
        ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(member);
        if (ASRUtils::is_allocatable(v->m_type) || ASRUtils::is_pointer(v->m_type)) {
            continue;
        }
        ASR::symbol_t* member_struct_sym = nullptr;
        if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(v->m_type))) {
            member_struct_sym = v->m_type_declaration;
            if (member_struct_sym == nullptr) {
                continue;
            }
        }
        ASR::expr_t* member_ref = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
            al, loc, target, ASRUtils::import_struct_instance_member(al, member, fn_scope),
            ASRUtils::symbol_type(member), nullptr));
        push_reduce_zero_assignment(al, loc, builder, member_ref, member_struct_sym,
            fn_scope, body);
    }
}

static inline void generate_body_for_reduce_array_input(Allocator& al, const Location& loc,
    ASR::expr_t* array, ASR::expr_t* operation, ASR::expr_t* return_var, SymbolTable* fn_scope,
    Vec<ASR::stmt_t*>& fn_body,
    ASR::symbol_t* caller_array_struct_sym,
    int index_kind = 4) {
    ASRBuilder builder(al, loc);
    Vec<ASR::expr_t*> idx_vars;
    Vec<ASR::stmt_t*> doloop_body;
    builder.generate_reduction_intrinsic_stmts_for_scalar_output(loc,
        array, fn_scope, fn_body, idx_vars, doloop_body,
        [=, &al, &fn_body, &builder] {
            push_reduce_zero_assignment(al, loc, builder, return_var,
                get_reduce_struct_sym(array, caller_array_struct_sym), fn_scope, fn_body);
        },
        [=, &al, &idx_vars, &doloop_body, &builder, &operation] () {
            ASR::expr_t* array_ref = PassUtils::create_array_ref(array, idx_vars, al);
            ASR::ttype_t* array_type = ASRUtils::expr_type(array);
            ASR::ttype_t* element_type = ASRUtils::duplicate_type_without_dims(al, array_type, loc);
            ASR::expr_t* reduce_val = make_reduce_op_call(al, loc, builder, operation,
                return_var, array_ref, element_type);
            ASR::stmt_t* loop_invariant = builder.Assignment(return_var, reduce_val);
            doloop_body.push_back(al, loop_invariant);
        }, index_kind);
}

static inline void generate_body_for_reduce_array_mask_input(Allocator& al, const Location& loc,
    ASR::expr_t* array, ASR::expr_t* mask, ASR::expr_t* operation, ASR::expr_t* return_var,
    SymbolTable* fn_scope, Vec<ASR::stmt_t*>& fn_body,
    ASR::symbol_t* caller_array_struct_sym,
    int index_kind = 4) {
    ASRBuilder builder(al, loc);
    Vec<ASR::expr_t*> idx_vars;
    Vec<ASR::stmt_t*> doloop_body;
    builder.generate_reduction_intrinsic_stmts_for_scalar_output(loc,
        array, fn_scope, fn_body, idx_vars, doloop_body,
        [=, &al, &fn_body, &builder] {
            push_reduce_zero_assignment(al, loc, builder, return_var,
                get_reduce_struct_sym(array, caller_array_struct_sym), fn_scope, fn_body);
        },
        [=, &al, &idx_vars, &doloop_body, &builder, &operation] () {
            ASR::expr_t* array_ref = PassUtils::create_array_ref(array, idx_vars, al);
            ASR::expr_t* mask_ref = ASRUtils::is_array(ASRUtils::expr_type(mask)) ?
                PassUtils::create_array_ref(mask, idx_vars, al) : mask;
            ASR::ttype_t* array_type = ASRUtils::expr_type(array);
            ASR::ttype_t* element_type = ASRUtils::duplicate_type_without_dims(al, array_type, loc);
            ASR::expr_t* reduce_val = make_reduce_op_call(al, loc, builder, operation,
                return_var, array_ref, element_type);
            ASR::stmt_t* loop_invariant = builder.Assignment(return_var, reduce_val);
            Vec<ASR::stmt_t*> if_mask;
            if_mask.reserve(al, 1);
            if_mask.push_back(al, loop_invariant);
            ASR::stmt_t* if_mask_ = ASRUtils::STMT(ASR::make_If_t(al, loc,
                                        nullptr,
                                        mask_ref, if_mask.p, if_mask.size(),
                                        nullptr, 0));
            doloop_body.push_back(al, if_mask_);
    }, index_kind);
}

static inline void generate_body_for_reduce_array_dim_input(
    Allocator& al, const Location& loc,
    ASR::expr_t* array, ASR::expr_t* dim, ASR::expr_t* operation, ASR::expr_t* result,
    SymbolTable* fn_scope, Vec<ASR::stmt_t*>& fn_body,
    ASR::symbol_t* caller_array_struct_sym,
    int index_kind = 4) {
    ASRBuilder builder(al, loc);
    Vec<ASR::expr_t*> idx_vars, target_idx_vars;
    Vec<ASR::stmt_t*> doloop_body;
    builder.generate_reduction_intrinsic_stmts_for_array_output(
        loc, array, dim, fn_scope, fn_body,
        idx_vars, target_idx_vars, doloop_body,
        [=, &al, &fn_body, &builder] () {
            push_reduce_zero_assignment(al, loc, builder, result,
                get_reduce_struct_sym(array, caller_array_struct_sym), fn_scope, fn_body);
        },
        [=, &al, &idx_vars, &target_idx_vars, &doloop_body, &builder, &result, &operation] () {
            ASR::expr_t* result_ref = PassUtils::create_array_ref(result, target_idx_vars, al);
            ASR::expr_t* array_ref = PassUtils::create_array_ref(array, idx_vars, al);
            ASR::ttype_t* array_type = ASRUtils::expr_type(array);
            ASR::ttype_t* element_type = ASRUtils::duplicate_type_without_dims(al, array_type, loc);
            ASR::expr_t* reduce_val = make_reduce_op_call(al, loc, builder, operation,
                result_ref, array_ref, element_type);
            ASR::stmt_t* loop_invariant = builder.Assignment(result_ref, reduce_val);
            doloop_body.push_back(al, loop_invariant);
        }, index_kind);
}

static inline void generate_body_for_reduce_array_dim_mask_input(
    Allocator& al, const Location& loc,
    ASR::expr_t* array, ASR::expr_t* dim,
    ASR::expr_t* mask, ASR::expr_t* operation, ASR::expr_t* result,
    SymbolTable* fn_scope, Vec<ASR::stmt_t*>& fn_body,
    ASR::symbol_t* caller_array_struct_sym,
    int index_kind = 4) {
    ASRBuilder builder(al, loc);
    Vec<ASR::expr_t*> idx_vars, target_idx_vars;
    Vec<ASR::stmt_t*> doloop_body;
    builder.generate_reduction_intrinsic_stmts_for_array_output(
        loc, array, dim, fn_scope, fn_body,
        idx_vars, target_idx_vars, doloop_body,
        [=, &al, &fn_body, &builder] () {
            push_reduce_zero_assignment(al, loc, builder, result,
                get_reduce_struct_sym(array, caller_array_struct_sym), fn_scope, fn_body);
        },
        [=, &al, &idx_vars, &target_idx_vars, &doloop_body, &builder, &result, &operation] () {
            ASR::expr_t* result_ref = PassUtils::create_array_ref(result, target_idx_vars, al);
            ASR::expr_t* array_ref = PassUtils::create_array_ref(array, idx_vars, al);
            ASR::expr_t* mask_ref = ASRUtils::is_array(ASRUtils::expr_type(mask)) ?
                PassUtils::create_array_ref(mask, idx_vars, al) : mask;
            ASR::ttype_t* array_type = ASRUtils::expr_type(array);
            ASR::ttype_t* element_type = ASRUtils::duplicate_type_without_dims(al, array_type, loc);
            ASR::expr_t* reduce_val = make_reduce_op_call(al, loc, builder, operation,
                result_ref, array_ref, element_type);
            ASR::stmt_t* loop_invariant = builder.Assignment(result_ref, reduce_val);
            Vec<ASR::stmt_t*> if_mask;
            if_mask.reserve(al, 1);
            if_mask.push_back(al, loop_invariant);
            ASR::stmt_t* if_mask_ = ASRUtils::STMT(ASR::make_If_t(al, loc,
                                        nullptr,
                                        mask_ref, if_mask.p, if_mask.size(),
                                        nullptr, 0));
            doloop_body.push_back(al, if_mask_);
        }, index_kind
    );
}

static inline ASR::expr_t* instantiate_ArrIntrinsic(Allocator &al,
        const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
        ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args,
        int64_t overload_id, int index_kind, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id,
        get_initial_value_func get_initial_value,
        elemental_operation_func elemental_operation) {
    std::string intrinsic_func_name = "_lcompilers_" + ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
    ASRBuilder builder(al, loc);
    ASRBuilder& b = builder;
    int64_t id_array = 0, id_array_dim = 1, id_array_mask = 2, id_array_dim_mask = 3;

    if( overload_id == id_array_dim || overload_id == id_array_dim_mask ) {
        // The generated function takes `dim` as an integer of the index kind,
        // so convert an actual `dim` of any other kind
        ASR::ttype_t* dim_type = ASRUtils::expr_type(new_args[1].m_value);
        if( ASRUtils::extract_kind_from_ttype_t(dim_type) != index_kind ) {
            ASR::ttype_t* index_type = b.int_type(index_kind);
            new_args.p[1].m_value = b.i2i_t(new_args[1].m_value, index_type);
            arg_types.p[1] = index_type;
        }
    }

    if (extract_n_dims_from_ttype(return_type) == 0) {
        ASR::ttype_t* result_type = ASRUtils::extract_type(return_type);
        if (ASR::is_a<ASR::String_t>(*result_type) && !ASRUtils::is_allocatable(return_type)
            && (ASR::down_cast<ASR::String_t>(result_type)->m_len_kind ==
                    ASR::string_length_kindType::AssumedLength
                || has_non_constant_length(ASR::down_cast<ASR::String_t>(result_type)))) {
            // An allocatable, deferred-length result, allocated to `len(array)`
            // when the reduction is seeded; all such arrays share one function
            ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(result_type);
            return_type = b.allocatable(b.String(nullptr,
                ASR::string_length_kindType::DeferredLength,
                str_type->m_physical_type, str_type->m_kind));
        }
    }

    bool has_mask_present =
        (overload_id == id_array_mask && new_args.size() == 3) ||
        (overload_id == id_array_dim_mask && new_args.size() == 4);
    ASR::ttype_t* arg_type = ASRUtils::type_get_past_allocatable(
        ASRUtils::type_get_past_pointer(arg_types[0]));
    int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
    int rank = ASRUtils::extract_n_dims_from_ttype(arg_type);
    std::string new_name = intrinsic_func_name + "_" + std::to_string(kind) +
                            "_" + std::to_string(rank) +
                            "_" + std::to_string(overload_id) +
                            "_idx" + std::to_string(index_kind);
    if (has_mask_present) {
        new_name += "_optmask";
    }
    ASR::ttype_t* arg_element_type = ASRUtils::extract_type(arg_type);
    if (ASR::is_a<ASR::String_t>(*arg_element_type)) {
        // Two character arrays whose elements differ only in length compare
        // equal with `types_equal`, so make the length part of the name of the
        // generated function to avoid reusing one written for another length
        ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(arg_element_type);
        int64_t str_len = -1;
        if (str_type->m_len && ASRUtils::extract_value(str_type->m_len, str_len)) {
            new_name += "_len" + std::to_string(str_len);
        } else {
            new_name += "_lenstar";
        }
    }
    // Check if Function is already defined.
    {
        std::string new_func_name = new_name;
        int i = 1;
        while (scope->get_symbol(new_func_name) != nullptr) {
            ASR::symbol_t *s = scope->get_symbol(new_func_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            int orig_array_rank = ASRUtils::extract_n_dims_from_ttype(
                                    ASRUtils::expr_type(f->m_args[0]));
            bool same_allocatable_type = (ASRUtils::is_allocatable(arg_type) ==
                                    ASRUtils::is_allocatable(ASRUtils::expr_type(f->m_args[0])));
            int mask_arg_idx = overload_id == id_array_mask ? 1 :
                (overload_id == id_array_dim_mask ? 2 : -1);
            bool same_mask_rank = mask_arg_idx == -1 ||
                ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(f->m_args[mask_arg_idx])) ==
                ASRUtils::extract_n_dims_from_ttype(arg_types[mask_arg_idx]);
            bool same_mask_kind = mask_arg_idx == -1 ||
                ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(f->m_args[mask_arg_idx])) ==
                ASRUtils::extract_kind_from_ttype_t(arg_types[mask_arg_idx]);
            bool same_dim_kind = !(overload_id == id_array_dim || overload_id == id_array_dim_mask) ||
                ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(f->m_args[1])) ==
                ASRUtils::extract_kind_from_ttype_t(arg_types[1]);
            size_t expected_n_args = new_args.size() +
                (extract_n_dims_from_ttype(return_type) > 0 ? 1 : 0);
            bool same_n_args = f->n_args == expected_n_args;
            if (same_n_args && same_allocatable_type && same_mask_rank && same_mask_kind && same_dim_kind && ASRUtils::types_equal(ASRUtils::expr_type(f->m_args[0]),
                    arg_type, f->m_args[0], new_args[0].m_value) && orig_array_rank == rank) {
                return builder.Call(s, new_args, return_type, nullptr);
            } else {
                new_func_name += std::to_string(i);
                i++;
            }
        }
    }

    new_name = scope->get_unique_name(new_name, false);
    SymbolTable *fn_symtab = al.make_new<SymbolTable>(scope);

    Vec<ASR::expr_t*> args;
    args.reserve(al, 1);

    ASR::ttype_t* array_type = assumed_length_if_not_constant(al,
        ASRUtils::duplicate_type_with_empty_dims(al, arg_type));
    fill_func_arg("array", array_type)
    if( overload_id == id_array_dim || overload_id == id_array_dim_mask ) {
        ASR::ttype_t* dim_type = arg_types[1];
        fill_func_arg("dim", dim_type)
    }
    if( overload_id == id_array_mask || overload_id == id_array_dim_mask ) {
        // `mask` may also be a scalar (conformable with any array), and of
        // any logical kind
        ASR::ttype_t* mask_arg_type = arg_types[overload_id == id_array_dim_mask ? 2 : 1];
        int mask_rank = ASRUtils::extract_n_dims_from_ttype(mask_arg_type);
        Vec<ASR::dimension_t> mask_dims;
        mask_dims.reserve(al, rank);
        for( int i = 0; i < mask_rank; i++ ) {
            ASR::dimension_t mask_dim;
            mask_dim.loc = arg_type->base.loc;
            mask_dim.m_start = nullptr;
            mask_dim.m_length = nullptr;
            mask_dims.push_back(al, mask_dim);
        }
        ASR::ttype_t* mask_type = ASRUtils::TYPE(ASR::make_Logical_t(
            al, arg_type->base.loc, ASRUtils::extract_kind_from_ttype_t(mask_arg_type)));
        if( mask_dims.size() > 0 ) {
            mask_type = ASRUtils::make_Array_t_util(al, arg_type->base.loc,
                mask_type, mask_dims.p, mask_dims.size());
        }
        fill_func_arg("mask", mask_type)
        if (has_mask_present) {
            fill_func_arg("__libasr_is_present_mask",
                ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)))
        }
    }

    int result_dims = extract_n_dims_from_ttype(return_type);
    ASR::expr_t* return_var = nullptr;
    if( result_dims > 0 ) {
        ASR::ttype_t* return_type_ = return_type;
        if( !ASRUtils::is_fixed_size_array(return_type) ) {
            bool is_allocatable = ASRUtils::is_allocatable(return_type);
            Vec<ASR::dimension_t> empty_dims;
            empty_dims.reserve(al, result_dims);
            for( int idim = 0; idim < result_dims; idim++ ) {
                ASR::dimension_t empty_dim;
                empty_dim.loc = loc;
                empty_dim.m_start = nullptr;
                empty_dim.m_length = nullptr;
                empty_dims.push_back(al, empty_dim);
            }
            return_type_ = ASRUtils::make_Array_t_util(al, loc,
                ASRUtils::extract_type(return_type_), empty_dims.p, empty_dims.size());
            if( is_allocatable ) {
                return_type_ = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc, return_type_));
            }
        }
        ASR::expr_t *result = declare("result", return_type_, Out);
        args.push_back(al, result);
    } else if( result_dims == 0 ) {
        return_var = declare("result", return_type, ReturnVar);
    }

    Vec<ASR::stmt_t*> body;
    body.reserve(al, 1);
    ASR::expr_t* output_var = nullptr;
    if( return_var ) {
        output_var = return_var;
    } else {
        output_var = args[(int) args.size() - 1];
    }
    if( overload_id == id_array ) {
        generate_body_for_array_input(al, loc, args[0], output_var,
                                      fn_symtab, body, get_initial_value, elemental_operation, index_kind);
    } else if( overload_id == id_array_dim ) {
        generate_body_for_array_dim_input(al, loc, args[0], args[1], output_var,
                                          fn_symtab, body, get_initial_value, elemental_operation, index_kind);
    } else if( overload_id == id_array_dim_mask ) {
        if (has_mask_present) {
            Vec<ASR::stmt_t*> then_body; then_body.reserve(al, 1);
            Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 1);
            generate_body_for_array_dim_mask_input(al, loc, args[0], args[1], args[2],
                output_var, fn_symtab, then_body, get_initial_value, elemental_operation, index_kind);
            generate_body_for_array_dim_input(al, loc, args[0], args[1], output_var,
                fn_symtab, else_body, get_initial_value, elemental_operation, index_kind);
            body.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                args[3], then_body.p, then_body.size(), else_body.p, else_body.size())));
        } else {
            generate_body_for_array_dim_mask_input(al, loc, args[0], args[1], args[2],
                                                   output_var, fn_symtab, body, get_initial_value, elemental_operation, index_kind);
        }
    } else if( overload_id == id_array_mask ) {
        if (has_mask_present) {
            Vec<ASR::stmt_t*> then_body; then_body.reserve(al, 1);
            Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 1);
            generate_body_for_array_mask_input(al, loc, args[0], args[1], output_var,
                fn_symtab, then_body, get_initial_value, elemental_operation, index_kind);
            generate_body_for_array_input(al, loc, args[0], output_var,
                fn_symtab, else_body, get_initial_value, elemental_operation, index_kind);
            body.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                args[2], then_body.p, then_body.size(), else_body.p, else_body.size())));
        } else {
            generate_body_for_array_mask_input(al, loc, args[0], args[1], output_var,
                                               fn_symtab, body, get_initial_value, elemental_operation, index_kind);
        }
    }

    Vec<char *> dep;
    dep.reserve(al, 1);
    // TODO: fill dependencies

    ASR::symbol_t *new_symbol = nullptr;
    if( return_var ) {
        new_symbol = make_ASR_Function_t(new_name, fn_symtab, dep, args,
            body, return_var, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
    } else {
        new_symbol = make_Function_Without_ReturnVar_t(
            new_name, fn_symtab, dep, args,
            body, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
    }
    scope->add_symbol(new_name, new_symbol);
    return builder.Call(new_symbol, new_args, return_type, nullptr);
}

static inline void verify_MaxMinLoc_args(const ASR::IntrinsicArrayFunction_t& x,
        diag::Diagnostics& diagnostics) {
    std::string intrinsic_name = get_array_intrinsic_name(
        static_cast<int64_t>(x.m_arr_intrinsic_id));
    require_impl(x.n_args >= 1 && x.n_args <= 6, "`"+ intrinsic_name +"` intrinsic "
        "must accept at least one argument", x.base.base.loc, diagnostics);
    require_impl(x.m_args[0], "`array` argument of `"+ intrinsic_name
        + "` intrinsic cannot be nullptr", x.base.base.loc, diagnostics);
    require_impl(x.n_args > 1 ? x.m_args[1] != nullptr : true, "`dim` argument of `" + intrinsic_name
        + "` intrinsic cannot be nullptr", x.base.base.loc, diagnostics);
    if (x.n_args == 6) {
        require_impl(x.m_args[5] != nullptr &&
            ASRUtils::is_logical(*ASRUtils::expr_type(x.m_args[5])) &&
            !ASRUtils::is_array(ASRUtils::expr_type(x.m_args[5])),
            "`mask` presence guard of `" + intrinsic_name + "` must be a scalar logical",
            x.base.base.loc, diagnostics);
    }
}

// Sets `result` to the 0-based position, within the section of `arr` made of
// the elements `first + k * stride` (k = 0, ..., extent - 1), of the maximum
// (is_max) or minimum of the elements selected by `mask`: the first one, or
// the last one with `back`; -1 when `mask` selects no element. real(10) and
// real(16) elements are compared exactly, in their host value type. Returns
// false to leave the location to run time (a selected real(10) or real(16)
// NaN or an element that is not a constant).
static inline bool maxminloc_section_index(Allocator &al, ASR::ArrayConstant_t *arr,
        int64_t first, int64_t stride, int64_t extent, const std::vector<bool> &mask,
        bool is_max, bool back, int64_t &result) {
    result = -1;
    bool foldable = true;
    auto element = [&](int64_t k) {
        return ASRUtils::fetch_ArrayConstant_value(al, arr, first + k * stride);
    };
    // `value_of` converts an element to a comparable value and `cmp(x, y)`
    // is positive if x > y, zero if x == y and negative otherwise
    auto select = [&](auto value_of, auto cmp) {
        decltype(value_of(element(0))) best{};
        for (int64_t k = 0; k < extent; k++) {
            if (!mask[first + k * stride]) continue;
            auto value = value_of(element(k));
            if (!foldable) return;
            if (result >= 0) {
                int c = is_max ? cmp(value, best) : cmp(best, value);
                if (c < 0 || (c == 0 && !back)) continue;
            }
            best = value;
            result = k;
        }
    };
    // Compares the elements exactly, in their host value type `T` (see
    // ASRUtils::ExtendedReal)
    auto select_extended = [&](auto zero) {
        using T = decltype(zero);
        using R = ASRUtils::ExtendedReal<T>;
        select([&](ASR::expr_t *e) {
            T v = R::get(e);
            if (R::isnan(v)) foldable = false;
            return v;
        }, [](const T &x, const T &y) {
            return R::cmp(x, y);
        });
    };
    if (ASRUtils::is_kind16_array_constant(&arr->base)) {
        select_extended(lf_float128{});
    } else if (ASRUtils::is_real10_array_constant(&arr->base)) {
        select_extended(0.0L);
    } else if (ASRUtils::is_integer(*arr->m_type) &&
            ASRUtils::extract_kind_from_ttype_t(arr->m_type) == 16) {
        select([](ASR::expr_t *e) {
            return ASRUtils::extract_int128_value(e);
        }, [](const lf_int128 &x, const lf_int128 &y) {
            return lf_i128_cmp(x, y);
        });
    } else if (ASRUtils::is_character(*arr->m_type)) {
        select([](ASR::expr_t *e) {
            return ASR::down_cast<ASR::StringConstant_t>(e);
        }, [](const ASR::StringConstant_t *x, const ASR::StringConstant_t *y) {
            return ASRUtils::compare_string_values(x, y);
        });
    } else {
        select([&](ASR::expr_t *e) {
            double v = 0;
            if (!ASRUtils::extract_value(e, v)) foldable = false;
            return v;
        }, [](double x, double y) {
            return x > y ? 1 : (x == y ? 0 : -1);
        });
    }
    return foldable;
}

// Folds maxloc (MaxLoc) or minloc of an array constant of any rank. Without
// `dim` the result holds the subscripts of the selected element, all zero
// when `mask` selects no element. With `dim` each result element is the
// location within the rank-1 section of `array` along `dim`, in column-major
// order of the other dimensions.
static inline ASR::expr_t *eval_MaxMinLoc(Allocator &al, const Location &loc,
        ASR::ttype_t *type, Vec<ASR::expr_t*> &args, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
    if (args.size() > 5) return nullptr;
    ASRBuilder b(al, loc);
    ASR::expr_t* array = ASRUtils::expr_value(args[0]);
    if (!array || !ASR::is_a<ASR::ArrayConstant_t>(*array)) return nullptr;
    ASR::ArrayConstant_t *arr = ASR::down_cast<ASR::ArrayConstant_t>(array);
    int64_t arr_size = ASRUtils::get_fixed_size_of_array(arr->m_type);
    // The value of a multi-dimensional array may be flattened to a rank-1
    // ArrayConstant, so the shape is taken from the array argument's type
    // when it is known.
    std::vector<int64_t> shape;
    auto get_shape = [&](ASR::ttype_t *t) {
        shape.clear();
        ASR::dimension_t *dims = nullptr;
        int n_dims = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(t, dims));
        int64_t size = 1;
        for (int i = 0; i < n_dims; i++) {
            int64_t length = -1;
            if (!dims[i].m_length || !ASRUtils::extract_value(
                    ASRUtils::expr_value(dims[i].m_length), length) || length < 0) {
                return false;
            }
            shape.push_back(length);
            size *= length;
        }
        return n_dims > 0 && size == arr_size;
    };
    if (!get_shape(ASRUtils::expr_type(args[0])) && !get_shape(arr->m_type)) {
        return nullptr;
    }
    int64_t rank = shape.size();
    int64_t dim = -1;
    ASR::expr_t *dim_value = ASRUtils::expr_value(args[1]);
    if (!dim_value || !ASRUtils::extract_value(dim_value, dim)) return nullptr;
    ASR::expr_t *back_value = ASRUtils::expr_value(args[4]);
    if (!back_value || !ASR::is_a<ASR::LogicalConstant_t>(*back_value)) return nullptr;
    bool back = ASR::down_cast<ASR::LogicalConstant_t>(back_value)->m_value;
    // The mask is a scalar, an array of the shape of `array` or the default
    // size-1 array; an array mask is often wrapped in an ArrayPhysicalCast
    // without a value. A mask not known at compile time is not folded.
    std::vector<bool> mask(arr_size, true);
    ASR::expr_t *mask_arg = args[2];
    if (mask_arg && ASR::is_a<ASR::ArrayPhysicalCast_t>(*mask_arg)) {
        mask_arg = ASR::down_cast<ASR::ArrayPhysicalCast_t>(mask_arg)->m_arg;
    }
    ASR::expr_t *mask_value = mask_arg ? ASRUtils::expr_value(mask_arg) : nullptr;
    if (mask_value && ASR::is_a<ASR::LogicalConstant_t>(*mask_value)) {
        std::fill(mask.begin(), mask.end(),
            ASR::down_cast<ASR::LogicalConstant_t>(mask_value)->m_value);
    } else if (mask_value && ASR::is_a<ASR::ArrayConstant_t>(*mask_value)) {
        ASR::ArrayConstant_t *mask_array = ASR::down_cast<ASR::ArrayConstant_t>(mask_value);
        int64_t mask_size = ASRUtils::get_fixed_size_of_array(mask_array->m_type);
        if (mask_size != arr_size && mask_size != 1) return nullptr;
        for (int64_t i = 0; i < arr_size; i++) {
            ASR::expr_t *e = ASRUtils::fetch_ArrayConstant_value(al, mask_array,
                mask_size == 1 ? 0 : i);
            if (!ASR::is_a<ASR::LogicalConstant_t>(*e)) return nullptr;
            mask[i] = ASR::down_cast<ASR::LogicalConstant_t>(e)->m_value;
        }
    } else if (mask_arg) {
        return nullptr;
    }
    bool is_max = intrinsic_func_id == IntrinsicArrayFunctions::MaxLoc;
    ASR::ttype_t *int_type = ASRUtils::extract_type(type);
    int64_t k = -1;
    if (!ASRUtils::is_array(type)) {
        if (rank != 1 || !maxminloc_section_index(al, arr, 0, 1, arr_size, mask,
                is_max, back, k)) {
            return nullptr;
        }
        return b.i_t(k + 1, type);
    }
    if (dim == -1) {
        if (ASRUtils::get_fixed_size_of_array(type) != rank ||
                !maxminloc_section_index(al, arr, 0, 1, arr_size, mask, is_max, back, k)) {
            return nullptr;
        }
        // Convert the column-major position to 1-based subscripts
        std::vector<ASR::expr_t*> subscripts;
        for (int64_t d = 0; d < rank; d++) {
            subscripts.push_back(b.i_t(k < 0 ? 0 : k % shape[d] + 1, int_type));
            if (k >= 0) k /= shape[d];
        }
        return b.ArrayConstant(subscripts, int_type, false);
    }
    if (dim < 1 || dim > rank || rank < 2 ||
            static_cast<int64_t>(ASRUtils::extract_n_dims_from_ttype(type)) != rank - 1) {
        return nullptr;
    }
    // `stride` is the distance between consecutive elements of a section and
    // `extent` the number of elements in it
    std::vector<int64_t> result_extents;
    int64_t stride = 1, extent = shape[dim - 1], result_size = 1;
    for (int64_t d = 0; d < rank; d++) {
        if (d + 1 < dim) stride *= shape[d];
        if (d + 1 != dim) {
            result_extents.push_back(shape[d]);
            result_size *= shape[d];
        }
    }
    std::vector<ASR::expr_t*> results;
    for (int64_t r = 0; r < result_size; r++) {
        int64_t first = r % stride + (r / stride) * stride * extent;
        if (!maxminloc_section_index(al, arr, first, stride, extent, mask, is_max, back, k)) {
            return nullptr;
        }
        results.push_back(b.i_t(k + 1, int_type));
    }
    return b.ArrayConstant(results, int_type, false, b.Array(result_extents, int_type));
}

static inline ASR::asr_t* create_MaxMinLoc(Allocator& al, const Location& loc,
        Vec<ASR::expr_t*>& args, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id,
        diag::Diagnostics& diag) {
    const int64_t array_id       = 0;
    const int64_t array_mask     = 1;
    const int64_t array_dim      = 2;
    const int64_t array_dim_mask = 3;
    const std::string intrinsic_name = get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
    ASR::expr_t*  const array = args[0];
    ASR::ttype_t* const array_type = expr_type(array);
    ASRUtils::ASRBuilder b(al, loc);
    if ( !is_array(array_type) ) {
        append_error(diag, "`array` argument of `"+ intrinsic_name +"` must be an array", loc);
        return nullptr;
    }
    if ( !is_integer(*array_type) && !is_real(*array_type) && !is_character(*array_type)) {
        append_error(diag, "`array` argument of `"+ intrinsic_name +"` must be integer, "
            "real or character", loc);
        return nullptr;
    }
    ASR::ttype_t *return_type = nullptr;
    Vec<ASR::expr_t *> m_args; m_args.reserve(al, 5);
    m_args.push_back(al, array);
    Vec<ASR::dimension_t> result_dims; result_dims.reserve(al, 1);
    ASR::dimension_t *m_dims;
    int n_dims = checked_integer_cast<int>(extract_dimensions_from_ttype(array_type, m_dims));
    int dim = 0, kind = 4; // default kind
    // Extract kind from args[3] early so we can use it for dimension bounds
    if (args[3] && expr_value(args[3])) {
        extract_value(expr_value(args[3]), kind);
    }
    ASR::ttype_t* kind_type = TYPE(ASR::make_Integer_t(al, loc, kind));
    for (int i = 1; i <= 2; i++) {
        if (args[i] && is_logical(*expr_type(args[i])) && is_array(expr_type(args[i]))) {
            if (ASR::is_a<ASR::ArrayConstructor_t>(*args[i])) {
                auto* ctor = ASR::down_cast<ASR::ArrayConstructor_t>(args[i]);
                if (ctor->n_args == 1 && !ASR::is_a<ASR::ImpliedDoLoop_t>(*ctor->m_args[0])) {
                    args.p[i] = ctor->m_args[0];
                }
            } else if (ASR::is_a<ASR::ArrayConstant_t>(*args[i])) {
                auto* arr = ASR::down_cast<ASR::ArrayConstant_t>(args[i]);
                if (get_fixed_size_of_array(arr->m_type) == 1) {
                    args.p[i] = fetch_ArrayConstant_value(al, arr, 0);
                }
            }
        }
    }
    ASR::expr_t* const mask_expr = [&args](){
        if((args[1] && is_logical(*expr_type(args[1])))) return args[1];
        else if(args[2]) return args[2];
        else return (ASR::expr_t*)nullptr;
    }();
    ASR::expr_t* const dim_expr = mask_expr == args[1] ? nullptr : args[1];
    if (dim_expr) {
        if ( !ASR::is_a<ASR::Integer_t>(*expr_type(dim_expr)) ) {
            append_error(diag, "`dim` should be a scalar integer type", loc);
            return nullptr;
        }
        bool runtime_dim = !extract_value(expr_value(dim_expr), dim);
        if ( !runtime_dim && (dim < 1 || dim > n_dims) ) {
            append_error(diag, "`dim` argument of `"+ intrinsic_name +"` is out of "
                "array index range", loc);
            return nullptr;
        }
        if ( n_dims == 1 ) {
            return_type = TYPE(ASR::make_Integer_t(al, loc, kind)); // 1D
        } else if ( runtime_dim ) {
            fill_dimensions_for_ArrIntrinsic(al, n_dims - 1, array, dim_expr,
                diag, true, result_dims);
        } else {
            for ( int i = 1; i <= n_dims; i++ ) {
                if ( i == dim ) {
                    continue;
                }
                result_dims.push_back(al, result_dim(b, m_dims[i - 1].m_length));
            }
        }
        m_args.push_back(al, dim_expr);
    } else {
        ASR::dimension_t tmp_dim;
        tmp_dim.loc = args[0]->base.loc;
        tmp_dim.m_start = b.i_t(1, kind_type);
        tmp_dim.m_length = b.i_t(n_dims, kind_type);
        result_dims.push_back(al, tmp_dim);
        m_args.push_back(al, b.i_t(-1, kind_type));
    }
    ASR::expr_t* mask_present = nullptr;
    if (mask_expr) {
        if (!is_logical(*expr_type(mask_expr))) {
            append_error(diag, "`mask` argument of `"+ intrinsic_name +"` must be logical", loc);
            return nullptr;
        }
        ASR::expr_t* mask_arg = mask_expr;
        if (is_array(expr_type(mask_arg))) {
            ASR::expr_t* array_arg = args[0];
            if (!is_same_shape(array_arg, mask_arg, intrinsic_name, diag,
                    {array->base.loc, mask_arg->base.loc})) {
                return nullptr;
            }
            mask_present = optional_arg_presence(al, mask_arg);
        } else {
            mask_arg = scalar_logical_or_default_if_absent(al, mask_arg, true);
        }
        m_args.push_back(al, mask_arg);
    } else {
        m_args.push_back(al, b.ArrayConstant({b.bool_t(1, logical)}, logical, true));
    }
    if (args[3]) {
        // kind was already extracted at the start of this function
        return_type = ASRUtils::type_with_kind(al, return_type, kind);
        m_args.push_back(al, args[3]);
    } else {
        m_args.push_back(al, b.i_t(kind, kind_type));
    }
    if (args[4]) {
        if (!ASR::is_a<ASR::Logical_t>(*expr_type(args[4]))) {
            append_error(diag, "`back` argument of `"+ intrinsic_name +"` must be a logical scalar", loc);
            return nullptr;
        }
        m_args.push_back(al, scalar_logical_or_default_if_absent(al, args[4], false));
    } else {
        m_args.push_back(al, b.bool_t(false, logical));
    }
    if (mask_present) {
        m_args.push_back(al, mask_present);
    }
    
    int64_t overload_id = array_id;
    if (dim_expr) {
        overload_id = array_dim;
    }
    if (mask_expr) {
        overload_id = array_mask;
    }
    if (dim_expr && mask_expr) {
        overload_id = array_dim_mask;
    }
    if ( !return_type ) {
        return_type = duplicate_type(al, TYPE(
            ASR::make_Integer_t(al, loc, kind)), &result_dims);
    }
    ASR::expr_t *m_value = nullptr;
    m_value = eval_MaxMinLoc(al, loc, return_type, m_args,
        intrinsic_func_id);
    return make_IntrinsicArrayFunction_t_util(al, loc,
        static_cast<int64_t>(intrinsic_func_id), m_args.p, m_args.size(), overload_id, return_type, m_value);
}

static inline ASR::expr_t *instantiate_MaxMinLoc(Allocator &al,
        const Location &loc, SymbolTable *scope, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id,
        Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& m_args, int64_t overload_id) {
    std::string intrinsic_name = get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
    declare_basic_variables("_lcompilers_" + intrinsic_name)
    /*
     * max_index = 1; min_index
     * do i = 1, size(arr))
     *  do ...
     *    if (arr[i] > arr[max_index]) then
     *      max_index = i;
     *    end if
     * ------------------------------------
     *    if (arr[i] < arr[max_index]) then
     *      min_index = i;
     *    end if
     *  end ...
     * end do
     */
    bool has_mask_present = m_args.size() == 6;
    ASR::ttype_t* array_type = ASRUtils::duplicate_type_with_empty_dims(al, arg_types[0]);
    fill_func_arg("array", array_type);
    fill_func_arg("dim", arg_types[1]);
    fill_func_arg("mask", ASRUtils::duplicate_type_with_empty_dims(
        al, arg_types[2], ASR::array_physical_typeType::DescriptorArray, true));
    ASR::expr_t *mask_present_arg = nullptr;
    if (has_mask_present) {
        fill_func_arg("__libasr_is_present_mask",
            ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)));
        mask_present_arg = args[3];
    }
    fill_func_arg("kind", arg_types[3]);
    fill_func_arg("back", arg_types[4]);
    ASR::expr_t *back_arg = args[has_mask_present ? 5 : 4];
    // `mask` and `back` may be of any logical kind
    ASR::ttype_t *mask_logical = extract_type(arg_types[2]);
    ASR::ttype_t *back_logical = extract_type(arg_types[4]);
    ASR::expr_t *result = nullptr;
    int n_dims = extract_n_dims_from_ttype(arg_types[0]);
    ASR::ttype_t *type = extract_type(return_type);
    if( !ASRUtils::is_array(return_type) ) {
        result = declare("result", return_type, ReturnVar);
    } else {
        result = declare("result", ASRUtils::duplicate_type_with_empty_dims(
            al, return_type, ASR::array_physical_typeType::DescriptorArray, true), Out);
        args.push_back(al, result);
    }
    int result_kind = extract_kind_from_ttype_t(type);
    // Determine index_kind from array dimension type (matches descriptor index type)
    // When -fdefault-integer-8 is used, dimensions are i64, otherwise i32
    ASR::dimension_t* m_dims = nullptr;
    extract_dimensions_from_ttype(arg_types[0], m_dims);
    int index_kind = 4; // default to i32
    if (m_dims && m_dims[0].m_length) {
        index_kind = extract_kind_from_ttype_t(expr_type(m_dims[0].m_length));
    } else if (m_dims && m_dims[0].m_start) {
        index_kind = extract_kind_from_ttype_t(expr_type(m_dims[0].m_start));
    }
    ASR::ttype_t *idx_type = (index_kind == 8) ? int64 : int32;
    bool is_max = (static_cast<int64_t>(IntrinsicArrayFunctions::MaxLoc)
        == static_cast<int64_t>(intrinsic_func_id));
    auto make_compare_stmt = [&](auto make_lhs, auto make_rhs, auto make_update) -> ASR::stmt_t* {
        ASR::expr_t *lhs1 = make_lhs();
        ASR::expr_t *rhs1 = make_rhs();
        ASR::expr_t *lhs2 = make_lhs();
        ASR::expr_t *rhs2 = make_rhs();
        ASR::expr_t *cmp_back = is_max ? b.GtE(lhs1, rhs1) : b.LtE(lhs1, rhs1);
        ASR::expr_t *cmp_front = is_max ? b.Gt(lhs2, rhs2) : b.Lt(lhs2, rhs2);
        return b.If(b.Eq(back_arg, b.bool_t(1, back_logical)), {
            b.If(cmp_back, make_update(), {})
        }, {
            b.If(cmp_front, make_update(), {})
        });
    };
    auto get_mask_val = [&](Vec<ASR::expr_t*> &cur_idx) -> ASR::expr_t* {
        if (!ASRUtils::is_array(arg_types[2])) {
            return args[2];
        }
        Vec<ASR::expr_t*> mask_idx;
        mask_idx.reserve(al, n_dims);
        for (int d = 0; d < n_dims; d++) {
            mask_idx.push_back(al, b.Add(
                b.Sub(cur_idx[d], b.GetLBound(args[0], d + 1, index_kind)),
                b.GetLBound(args[2], d + 1, index_kind)));
        }
        return ArrayItem_02(args[2], mask_idx);
    };
    if (overload_id < 2) {
        ASR::expr_t *found = declare("found", logical, Local);
        Vec<ASR::expr_t*> best_idx;
        best_idx.reserve(al, n_dims);
        for (int d = 0; d < n_dims; d++) {
            best_idx.push_back(al, declare("best_idx_" + std::to_string(d + 1), idx_type, Local));
        }
        auto emit_no_dim_body = [&](bool use_mask, Vec<ASR::stmt_t*> &target_body) {
            Vec<ASR::expr_t*> idx_vars;
            Vec<ASR::stmt_t*> doloop_body;
            b.generate_reduction_intrinsic_stmts_for_scalar_output(
                loc, args[0], fn_symtab, target_body, idx_vars, doloop_body,
                [&] () {
                    target_body.push_back(al, b.Assignment(result, b.i_t(0, type)));
                    target_body.push_back(al, b.Assignment(found, b.logical_false()));
                    for (int d = 0; d < n_dims; d++) {
                        target_body.push_back(al, b.Assignment(best_idx[d], b.i_t(0, idx_type)));
                    }
                }, [&] () {
                    auto make_update_best = [&]() -> std::vector<ASR::stmt_t*> {
                        std::vector<ASR::stmt_t*> stmts;
                        stmts.reserve(n_dims);
                        for (int d = 0; d < n_dims; d++) {
                            stmts.push_back(b.Assignment(best_idx[d], idx_vars[d]));
                        }
                        return stmts;
                    };
                    std::vector<ASR::stmt_t*> init_best = make_update_best();
                    init_best.push_back(b.Assignment(found, b.logical_true()));

                    auto make_array_ref_cur = [&]() -> ASR::expr_t* {
                        return ArrayItem_02(args[0], idx_vars);
                    };
                    auto make_array_ref_best = [&]() -> ASR::expr_t* {
                        return ArrayItem_02(args[0], best_idx);
                    };
                    ASR::stmt_t *step = b.If(found, {
                        make_compare_stmt(make_array_ref_cur, make_array_ref_best, make_update_best)
                    }, init_best);

                    if (use_mask) {
                        ASR::expr_t *mask_val = get_mask_val(idx_vars);
                        doloop_body.push_back(al, b.If(
                            b.Eq(mask_val, b.bool_t(1, mask_logical)), {step}, {}));
                    } else {
                        doloop_body.push_back(al, step);
                    }
                }, index_kind);

            std::vector<ASR::stmt_t*> write_result;
            write_result.reserve(n_dims);
            for (int d = 0; d < n_dims; d++) {
                ASR::expr_t *pos = b.Add(
                    b.Sub(best_idx[d], b.GetLBound(args[0], d + 1, index_kind)),
                    b.i_t(1, idx_type));
                if (result_kind != index_kind) {
                    pos = b.i2i_t(pos, type);
                }
                ASR::expr_t *res_elem = b.ArrayItem_01(result, {
                    b.Add(b.GetLBound(result, 1, index_kind), b.i_t(d, idx_type))
                });
                write_result.push_back(b.Assignment(res_elem, pos));
            }
            target_body.push_back(al, b.If(found, write_result, {}));
        };
        if (has_mask_present && overload_id == 1) {
            Vec<ASR::stmt_t*> then_body; then_body.reserve(al, 4);
            Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 4);
            emit_no_dim_body(true, then_body);
            emit_no_dim_body(false, else_body);
            body.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                mask_present_arg, then_body.p, then_body.size(), else_body.p, else_body.size())));
        } else {
            emit_no_dim_body(overload_id == 1, body);
        }
    } else {
        auto emit_with_dim_body = [&](bool use_mask, Vec<ASR::stmt_t*> &target_body) {
            Vec<ASR::expr_t*> idx_vars, target_idx_vars;
            Vec<ASR::stmt_t*> doloop_body;
            int branch_dim = 0;
            b.generate_reduction_intrinsic_stmts_for_array_output(
                loc, args[0], args[1], fn_symtab, target_body, idx_vars,
                target_idx_vars, doloop_body,
                [&] () {
                    target_body.push_back(al, b.Assignment(result, b.i_t(0, type)));
                }, [&] () {
                    int dim = branch_dim;
                    bool array_result = is_array(return_type) && n_dims > 1;
                    auto make_result_ref = [&]() -> ASR::expr_t* {
                        if (!array_result) {
                            return result;
                        }
                        Vec<ASR::expr_t*> res_idx_vars;
                        res_idx_vars.reserve(al, n_dims - 1);
                        int res_d = 0;
                        for (int d = 1; d <= n_dims; d++) {
                            if (d == dim) continue;
                            res_idx_vars.push_back(al, b.Add(
                                b.Sub(idx_vars[d - 1], b.GetLBound(args[0], d, index_kind)),
                                b.GetLBound(result, res_d + 1, index_kind)));
                            res_d++;
                        }
                        return ArrayItem_02(result, res_idx_vars);
                    };
                    auto make_res_pos = [&]() -> ASR::expr_t* {
                        ASR::expr_t *pos = b.Add(
                            b.Sub(idx_vars[dim - 1], b.GetLBound(args[0], dim, index_kind)),
                            b.i_t(1, idx_type));
                        if (result_kind != index_kind) {
                            pos = b.i2i_t(pos, type);
                        }
                        return pos;
                    };
                    auto make_array_ref_cur = [&]() -> ASR::expr_t* {
                        return ArrayItem_02(args[0], idx_vars);
                    };
                    auto make_array_ref_best = [&]() -> ASR::expr_t* {
                        ASR::expr_t *cur_res = make_result_ref();
                        ASR::expr_t *best_pos = (result_kind != index_kind)
                            ? b.i2i_t(cur_res, idx_type) : cur_res;
                        ASR::expr_t *best_dim_idx = b.Add(
                            b.Sub(best_pos, b.i_t(1, idx_type)),
                            b.GetLBound(args[0], dim, index_kind));
                        if (array_result) {
                            Vec<ASR::expr_t*> tmp_idx_vars;
                            tmp_idx_vars.from_pointer_n_copy(al, idx_vars.p, idx_vars.n);
                            tmp_idx_vars.p[dim - 1] = best_dim_idx;
                            return ArrayItem_02(args[0], tmp_idx_vars);
                        }
                        return b.ArrayItem_01(args[0], {best_dim_idx});
                    };
                    auto make_update = [&]() -> std::vector<ASR::stmt_t*> {
                        return {b.Assignment(make_result_ref(), make_res_pos())};
                    };

                    ASR::stmt_t *step = b.If(
                        b.NotEq(make_result_ref(), b.i_t(0, type)),
                        {make_compare_stmt(make_array_ref_cur, make_array_ref_best, make_update)},
                        make_update());

                    if (use_mask) {
                        ASR::expr_t *mask_val = get_mask_val(idx_vars);
                        doloop_body.push_back(al, b.If(
                            b.Eq(mask_val, b.bool_t(1, mask_logical)), {step}, {}));
                    } else {
                        doloop_body.push_back(al, step);
                    }
                }, index_kind, &branch_dim);
        };
        if (has_mask_present && overload_id == 3) {
            Vec<ASR::stmt_t*> then_body; then_body.reserve(al, 2);
            Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 2);
            emit_with_dim_body(true, then_body);
            emit_with_dim_body(false, else_body);
            body.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                mask_present_arg, then_body.p, then_body.size(), else_body.p, else_body.size())));
        } else {
            emit_with_dim_body(overload_id == 3, body);
        }
    }
    body.push_back(al, b.Return());
    ASR::symbol_t *fn_sym = nullptr;
    if( ASRUtils::expr_intent(result) == ASR::intentType::ReturnVar ) {
        fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
    } else {
        fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
    }
    scope->add_symbol(fn_name, fn_sym);
    if (has_mask_present) {
        Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 6);
        call_args.push_back(al, m_args[0]);
        call_args.push_back(al, m_args[1]);
        call_args.push_back(al, m_args[2]);
        call_args.push_back(al, m_args[5]);
        call_args.push_back(al, m_args[3]);
        call_args.push_back(al, m_args[4]);
        return b.Call(fn_sym, call_args, return_type, nullptr);
    }
    return b.Call(fn_sym, m_args, return_type, nullptr);
}

static inline ASR::ttype_t* promoted_product_element_type(Allocator &al,
        const Location &loc, ASR::ttype_t *type_a, ASR::ttype_t *type_b) {
    ASR::ttype_t *elem_a = extract_type(type_a);
    ASR::ttype_t *elem_b = extract_type(type_b);
    int kind_a = extract_kind_from_ttype_t(elem_a);
    int kind_b = extract_kind_from_ttype_t(elem_b);
    if (is_logical(*elem_a)) {
        return kind_a >= kind_b ? elem_a : elem_b;
    }
    if (is_complex(*elem_a) && is_complex(*elem_b)) {
        return kind_a >= kind_b ? elem_a : elem_b;
    }
    if (is_complex(*elem_a) && is_real(*elem_b)) {
        return kind_a >= kind_b ? elem_a : TYPE(ASR::make_Complex_t(al, loc, kind_b));
    }
    if (is_real(*elem_a) && is_complex(*elem_b)) {
        return kind_b >= kind_a ? elem_b : TYPE(ASR::make_Complex_t(al, loc, kind_a));
    }
    if (is_complex(*elem_a)) {
        return elem_a;
    }
    if (is_complex(*elem_b)) {
        return elem_b;
    }
    if (is_real(*elem_a) && is_real(*elem_b)) {
        return kind_a >= kind_b ? elem_a : elem_b;
    }
    if (is_real(*elem_a)) {
        return elem_a;
    }
    if (is_real(*elem_b)) {
        return elem_b;
    }
    return kind_a >= kind_b ? elem_a : elem_b;
}

static inline ASR::expr_t* cast_element_to_type(Allocator &al,
        const Location &loc, ASR::expr_t *elem, ASR::ttype_t *target_type) {
    ASR::ttype_t *src_type = ASRUtils::extract_type(ASRUtils::expr_type(elem));
    ASR::ttype_t *dst_type = ASRUtils::extract_type(target_type);
    int src_kind = ASRUtils::extract_kind_from_ttype_t(src_type);
    int dst_kind = ASRUtils::extract_kind_from_ttype_t(dst_type);
    if (src_type->type == dst_type->type && src_kind == dst_kind) {
        return elem;
    }
    ASR::cast_kindType cast_kind;
    if (is_complex(*dst_type)) {
        if (is_complex(*src_type)) {
            cast_kind = ASR::cast_kindType::ComplexToComplex;
        } else if (is_real(*src_type)) {
            cast_kind = ASR::cast_kindType::RealToComplex;
        } else {
            LCOMPILERS_ASSERT(is_integer(*src_type));
            cast_kind = ASR::cast_kindType::IntegerToComplex;
        }
    } else if (is_real(*dst_type)) {
        if (is_real(*src_type)) {
            cast_kind = ASR::cast_kindType::RealToReal;
        } else {
            LCOMPILERS_ASSERT(is_integer(*src_type));
            cast_kind = ASR::cast_kindType::IntegerToReal;
        }
    } else if (is_integer(*dst_type)) {
        LCOMPILERS_ASSERT(is_integer(*src_type));
        cast_kind = ASR::cast_kindType::IntegerToInteger;
    } else {
        LCOMPILERS_ASSERT(is_logical(*dst_type) && is_logical(*src_type));
        cast_kind = ASR::cast_kindType::LogicalToLogical;
    }
    return EXPR(ASR::make_Cast_t(al, loc, elem, cast_kind, dst_type, nullptr, nullptr));
}

} // namespace ArrIntrinsic

namespace Coshape {
    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics &diagnostics) {
        ASRUtils::require_impl(x.n_args >= 1 && x.n_args <= 2,
            "`coshape` intrinsic accepts 1 or 2 arguments",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[0], "`coarray` argument of `coshape` "
            "cannot be nullptr", x.base.base.loc, diagnostics);
    }

    static ASR::expr_t *eval_Coshape(Allocator &/*al*/, const Location &/*loc*/,
            ASR::ttype_t */*type*/, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        return nullptr;
    }

    static inline ASR::asr_t* create_Coshape(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASRBuilder b(al, loc);
        Vec<ASR::expr_t *>m_args; m_args.reserve(al, 2);
        m_args.push_back(al, args[0]);
        int kind = 4; // default kind
        if (args.n > 1 && args[1]) {
            if (!ASR::is_a<ASR::Integer_t>(*expr_type(args[1]))) {
                append_error(diag, "`kind` argument of `coshape` must be a scalar integer", loc);
                return nullptr;
            }
            if (!extract_value(args[1], kind)) {
                append_error(diag, "The `kind` argument must be a scalar integer constant expression", loc);
                return nullptr;
            }
            m_args.push_back(al, args[1]);
        }
        
        int64_t corank = ASRUtils::expr_corank(args[0]);
        ASR::ttype_t *return_type = b.Array({corank}, TYPE(ASR::make_Integer_t(al, loc, kind)));
        ASR::expr_t *m_value = eval_Coshape(al, loc, return_type, args, diag);
        return ASRUtils::make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Coshape),
            m_args.p, m_args.n, 0, return_type, m_value);
    }

    static inline ASR::expr_t* instantiate_Coshape(Allocator &/*al*/,
            const Location &/*loc*/, SymbolTable */*scope*/, Vec<ASR::ttype_t*>& /*arg_types*/,
            ASR::ttype_t */*return_type*/, Vec<ASR::call_arg_t>& /*new_args*/, int64_t,
            int /*index_kind*/) {
        throw LCompilersException("Coshape instantiation without coarrays is not supported yet");
    }
} // namespace Coshape

namespace ThisImageCoarray {
    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics &diagnostics) {
        ASRUtils::require_impl(x.n_args >= 1 && x.n_args <= 2,
            "`this_image` with a coarray takes the coarray and an optional team",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[0], "`coarray` argument of `this_image` "
            "cannot be nullptr", x.base.base.loc, diagnostics);
    }

    static ASR::expr_t *eval_ThisImageCoarray(Allocator &/*al*/, const Location &/*loc*/,
            ASR::ttype_t */*type*/, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        return nullptr;
    }

    static inline ASR::expr_t* instantiate_ThisImageCoarray(Allocator &/*al*/,
            const Location &/*loc*/, SymbolTable */*scope*/, Vec<ASR::ttype_t*>& /*arg_types*/,
            ASR::ttype_t */*return_type*/, Vec<ASR::call_arg_t>& /*new_args*/, int64_t,
            int /*index_kind*/) {
        throw LCompilersException("this_image(coarray) instantiation without coarrays is not supported yet");
    }
} // namespace ThisImageCoarray

namespace ImageIndex {
    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics &diagnostics) {
        ASRUtils::require_impl(x.n_args >= 2 && x.n_args <= 3,
            "`image_index` intrinsic accepts 2 or 3 arguments",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[0] && x.m_args[1],
            "`coarray` and `sub` arguments of `image_index` cannot be nullptr",
            x.base.base.loc, diagnostics);
    }

    static ASR::expr_t *eval_ImageIndex(Allocator &/*al*/, const Location &/*loc*/,
            ASR::ttype_t */*type*/, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        return nullptr;
    }

    // Whether `team` is a scalar of type `team_type` from `iso_fortran_env`
    static inline bool is_team_type_scalar(ASR::expr_t *team) {
        ASR::ttype_t *team_type = expr_type(team);
        if (!is_struct(*team_type) || is_array(team_type)) {
            return false;
        }
        ASR::symbol_t *team_decl = get_struct_sym_from_struct_expr(team);
        return team_decl != nullptr && is_iso_fortran_env_team_type_symbol(
            symbol_parent_symtab(team_decl), team_decl);
    }

    static inline ASR::asr_t* create_ImageIndex(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        // Arguments come as (COARRAY, SUB, TEAM, TEAM_NUMBER). The frontend
        // has already moved a positional integer third argument to the
        // TEAM_NUMBER slot, so each slot holds the argument it is named for.
        ASR::expr_t *team = args.n > 2 ? args[2] : nullptr;
        ASR::expr_t *team_number = args.n > 3 ? args[3] : nullptr;
        if (team && team_number) {
            append_error(diag, "`team` and `team_number` arguments of `image_index` "
                "cannot both be present", loc);
            return nullptr;
        }
        if (team && !is_team_type_scalar(team)) {
            append_error(diag, "`team` argument of `image_index` must be a "
                "scalar of type `team_type`", loc);
            return nullptr;
        }
        if (team_number) {
            ASR::ttype_t *team_number_type = expr_type(team_number);
            if (!is_integer(*team_number_type) || is_array(team_number_type)) {
                append_error(diag, "`team_number` argument of `image_index` must be "
                    "an integer scalar", loc);
                return nullptr;
            }
            // PRIF takes the team number as integer(c_int64_t)
            if (extract_kind_from_ttype_t(team_number_type) != 8) {
                team_number = EXPR(make_Cast_t_value(al, loc, team_number,
                    ASR::cast_kindType::IntegerToInteger,
                    TYPE(ASR::make_Integer_t(al, loc, 8))));
            }
        }
        int64_t corank = ASRUtils::expr_corank(args[0]);
        if (corank == 0) {
            append_error(diag, "`coarray` argument of `image_index` must be a coarray", loc);
            return nullptr;
        }
        ASR::expr_t *sub = args[1];
        ASR::ttype_t *sub_type = expr_type(sub);
        if (!is_integer(*type_get_past_array(sub_type)) || extract_n_dims_from_ttype(sub_type) != 1) {
            append_error(diag, "`sub` argument of `image_index` must be a rank-1 integer array", loc);
            return nullptr;
        }
        int64_t sub_size = ASRUtils::get_fixed_size_of_array(sub_type);
        if (sub_size >= 0 && sub_size != corank) {
            append_error(diag, "size of `sub` argument of `image_index` (" + std::to_string(sub_size)
                + ") must equal the corank of `coarray` (" + std::to_string(corank) + ")", loc);
            return nullptr;
        }
        // PRIF takes the cosubscripts as integer(c_int64_t)
        if (extract_kind_from_ttype_t(sub_type) != 8) {
            ASR::dimension_t *m_dims = nullptr;
            size_t n_dims = extract_dimensions_from_ttype(sub_type, m_dims);
            ASR::ttype_t *i64_arr = make_Array_t_util(al, loc,
                TYPE(ASR::make_Integer_t(al, loc, 8)), m_dims, n_dims);
            sub = EXPR(make_Cast_t_value(al, loc, sub,
                ASR::cast_kindType::IntegerToInteger, i64_arr));
        }
        Vec<ASR::expr_t *> m_args; m_args.reserve(al, 3);
        m_args.push_back(al, args[0]);
        m_args.push_back(al, sub);
        if (team) {
            m_args.push_back(al, team);
        } else if (team_number) {
            m_args.push_back(al, team_number);
        }
        ASR::ttype_t *return_type = TYPE(ASR::make_Integer_t(al, loc, 4));
        ASR::expr_t *m_value = eval_ImageIndex(al, loc, return_type, m_args, diag);
        return ASRUtils::make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::ImageIndex),
            m_args.p, m_args.n, 0, return_type, m_value);
    }

    static inline ASR::expr_t* instantiate_ImageIndex(Allocator &/*al*/,
            const Location &/*loc*/, SymbolTable */*scope*/, Vec<ASR::ttype_t*>& /*arg_types*/,
            ASR::ttype_t */*return_type*/, Vec<ASR::call_arg_t>& /*new_args*/, int64_t,
            int /*index_kind*/) {
        throw LCompilersException("ImageIndex instantiation without coarrays is not supported yet");
    }
} // namespace ImageIndex

namespace Shape {
    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics &diagnostics) {
        ASRUtils::require_impl(x.n_args == 1,
            "`shape` intrinsic accepts 1 argument",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[0], "`source` argument of `shape` "
            "cannot be nullptr", x.base.base.loc, diagnostics);
    }

    static ASR::expr_t *eval_Shape(Allocator &al, const Location &loc,
            ASR::ttype_t *type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::expr_t* arg_value = expr_value(args[0]);
        ASR::dimension_t *m_dims;
        size_t n_dims = extract_dimensions_from_ttype(expr_type(arg_value ? arg_value : args[0]), m_dims);
        Vec<ASR::expr_t *> m_shapes; m_shapes.reserve(al, n_dims);
        if( n_dims == 0 ){
            if (ASRUtils::is_assumed_rank_array(expr_type(args[0]))) {
                return nullptr;
            }
            return EXPR(ASRUtils::make_ArrayConstructor_t_util(al, loc, m_shapes.p, 0,
                type, ASR::arraystorageType::ColMajor));
        } else {
            // The extent of a variable is fixed when the variable is
            // declared, so a length that is not constant is not evaluated
            // again here, where a variable of its bound may have been
            // redefined: `shape(a)` is [size(a, 1), ..., size(a, n)]. The
            // shape of any other expression is taken from its value when
            // the program runs.
            ASR::expr_t* var = arg_value ? nullptr
                : ASRUtils::get_past_array_physical_cast(args[0]);
            for (size_t i = 0; i < n_dims; i++) {
                if (m_dims[i].m_length != nullptr
                        && !ASRUtils::is_value_constant(
                            ASRUtils::expr_value(m_dims[i].m_length))) {
                    if (var == nullptr || !ASR::is_a<ASR::Var_t>(*var)) {
                        return nullptr;
                    }
                    ASRUtils::ASRBuilder b(al, loc);
                    m_shapes.push_back(al, ASRUtils::EXPR(
                        ASRUtils::make_ArraySize_t_util(al, loc, var,
                            b.i32(i + 1), extract_type(type), nullptr,
                            false)));
                } else if (m_dims[i].m_length) {
                    ASR::expr_t *e = Max::create_extent(al, m_dims[i].m_length);
                    if (extract_kind_from_ttype_t(expr_type(e)) != extract_kind_from_ttype_t(type)) {
                        ASRUtils::ASRBuilder b(al, loc);
                        e = b.i2i_t(e, extract_type(type));
                    }
                    m_shapes.push_back(al, e);
                }
            }
        }
        ASR::expr_t *value = nullptr;
        bool all_args_evaluated_ = all_args_evaluated(m_shapes);
        if (m_shapes.n > 0) {
            if (all_args_evaluated_) {
                value = EXPR(ASRUtils::make_ArrayConstructor_t_util(al, loc, m_shapes.p, m_shapes.n,
                    type, ASR::arraystorageType::ColMajor));
            } else {
                value = EXPR(ASR::make_ArrayConstructor_t(al, loc, m_shapes.p, m_shapes.n,
                    type, nullptr, ASR::arraystorageType::ColMajor, nullptr));
            }
        }
        return value;
    }

    static inline ASR::asr_t* create_Shape(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASRBuilder b(al, loc);
        Vec<ASR::expr_t *>m_args; m_args.reserve(al, 1);
        m_args.push_back(al, args[0]);
        int kind = 4; // default kind
        if (args[1]) {
            if (!ASR::is_a<ASR::Integer_t>(*expr_type(args[1]))) {
                append_error(diag, "`kind` argument of `shape` must be a scalar integer", loc);
                return nullptr;
            }
            if (!extract_value(args[1], kind)) {
                append_error(diag, "Only constant value for `kind` is supported for now", loc);
                return nullptr;
            }
        }
        // TODO: throw error for assumed size array
        int n_dims = extract_n_dims_from_ttype(expr_type(args[0]));
        bool is_assumed_rank = ASRUtils::is_assumed_rank_array(expr_type(args[0]));
        ASR::ttype_t *return_type;
        if (is_assumed_rank) {
            Vec<ASR::dimension_t> deferred_dims;
            deferred_dims.reserve(al, 1);
            ASR::dimension_t d;
            d.loc = loc;
            d.m_start = nullptr;
            d.m_length = nullptr;
            deferred_dims.push_back(al, d);
            return_type = ASRUtils::make_Array_t_util(al, loc,
                TYPE(ASR::make_Integer_t(al, loc, kind)),
                deferred_dims.p, 1);
            return_type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc, return_type));
        } else {
            return_type = b.Array({n_dims}, TYPE(ASR::make_Integer_t(al, loc, kind)));
        }
        ASR::expr_t *m_value = eval_Shape(al, loc, return_type, args, diag);
        return ASRUtils::make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Shape),
            m_args.p, m_args.n, 0, return_type, m_value);
    }

    static inline ASR::expr_t* instantiate_Shape(Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args, int64_t,
            int index_kind) {
        declare_basic_variables("_lcompilers_shape");
        bool is_arg_assumed_rank = new_args[0].m_value &&
            ASR::is_a<ASR::ArrayPhysicalCast_t>(*new_args[0].m_value) &&
            ASR::down_cast<ASR::ArrayPhysicalCast_t>(new_args[0].m_value)->m_old ==
                ASR::array_physical_typeType::AssumedRankArray;
        bool is_struct_type_arg = !is_arg_assumed_rank &&
            ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(arg_types[0]));
        if (is_arg_assumed_rank) {
            ASR::expr_t* orig_var = ASR::down_cast<ASR::ArrayPhysicalCast_t>(
                new_args[0].m_value)->m_arg;
            // Strip Allocatable/Pointer wrappers: the formal parameter must be
            // the bare AssumedRankArray so that LLVM sees the descriptor directly.
            ASR::ttype_t* source_type = ASRUtils::type_get_past_allocatable(
                ASRUtils::type_get_past_pointer(ASRUtils::expr_type(orig_var)));
            if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(source_type))) {
                fill_func_arg_struct_type("source", source_type, orig_var);
            } else {
                fill_func_arg("source", source_type);
            }
        } else if (is_struct_type_arg) {
            fill_func_arg_struct_type("source",
                ASRUtils::duplicate_type_with_empty_dims(al, arg_types[0]),
                new_args[0].m_value);
        } else {
            fill_func_arg("source", ASRUtils::duplicate_type_with_empty_dims(al,
                ASRUtils::type_get_past_pointer(arg_types[0])));
        }
        ASR::expr_t* result = nullptr;
        result = declare(fn_name, return_type, Out);
        args.push_back(al, result);
        auto i = declare("i", b.int_type(index_kind), Local);
        body.push_back(al, b.Assignment(i, b.i_idx(1, index_kind)));
        if (is_arg_assumed_rank) {
            // For assumed-rank, loop from 1 to rank(source) inclusive.
            ASR::expr_t* rank_expr = ASRUtils::EXPR(ASR::make_ArrayRank_t(al, loc,
                args[0], b.int_type(index_kind), nullptr));
            if (ASRUtils::is_allocatable(return_type)) {
                Vec<ASR::dimension_t> alloc_dims; alloc_dims.reserve(al, 1);
                ASR::dimension_t alloc_dim;
                alloc_dim.loc = loc;
                alloc_dim.m_start = b.i_idx(1, index_kind);
                alloc_dim.m_length = rank_expr;
                alloc_dims.push_back(al, alloc_dim);
                Vec<ASR::expr_t*> alloc_args; alloc_args.reserve(al, 1);
                alloc_args.push_back(al, result);
                ASR::ttype_t* bool_type = logical;
                ASR::expr_t* allocated_call = ASRUtils::EXPR(
                    ASR::make_IntrinsicImpureFunction_t(al, loc,
                        static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
                        alloc_args.p, alloc_args.n, 0, bool_type, nullptr));
                ASR::expr_t* not_allocated = ASRUtils::EXPR(
                    ASR::make_LogicalNot_t(al, loc, allocated_call, bool_type, nullptr));
                body.push_back(al, b.If(not_allocated,
                    { b.Allocate(result, alloc_dims) }, {}));
            }
            body.push_back(al, b.While(b.LtE(i, rank_expr), {
                b.Assignment(b.ArrayItem_01(result, {i}),
                    b.ArraySize(args[0], i, extract_type(return_type))),
                b.Assignment(i, b.Add(i, b.i_idx(1, index_kind)))
            }));
        } else {
            int iter = extract_n_dims_from_ttype(arg_types[0]) + 1;
            body.push_back(al, b.While(b.Lt(i, b.i_idx(iter, index_kind)), {
                b.Assignment(b.ArrayItem_01(result, {i}),
                    b.ArraySize(args[0], i, extract_type(return_type))),
                b.Assignment(i, b.Add(i, b.i_idx(1, index_kind)))
            }));
        }
        body.push_back(al, b.Return());
        ASR::symbol_t *f_sym = make_Function_Without_ReturnVar_t(
            fn_name, fn_symtab, dep, args,
            body, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        if (is_arg_assumed_rank) {
            Vec<ASR::call_arg_t> ar_new_args;
            ar_new_args.reserve(al, new_args.n);
            ASR::call_arg_t arg0;
            arg0.loc = new_args[0].loc;
            arg0.m_value = ASR::down_cast<ASR::ArrayPhysicalCast_t>(
                new_args[0].m_value)->m_arg;
            ar_new_args.push_back(al, arg0);
            for (size_t j = 1; j < new_args.n; j++) {
                ar_new_args.push_back(al, new_args[j]);
            }
            return b.Call(f_sym, ar_new_args, return_type, nullptr);
        }
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Shape

// The first `n` elements of the constant array `x` in array element order,
// as constants of its element type. A scalar constant `x` gives `n` copies
// of itself.
static inline std::vector<ASR::expr_t*> constant_elements(Allocator& al,
        ASR::expr_t* x, size_t n) {
    if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*x)) {
        x = ASR::down_cast<ASR::ArrayPhysicalCast_t>(x)->m_arg;
    }
    x = ASRUtils::expr_value(x);
    LCOMPILERS_ASSERT(ASRUtils::is_value_constant(x));
    LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*x) ||
        !ASRUtils::is_array(ASRUtils::expr_type(x)));
    std::vector<ASR::expr_t*> elements(n, x);
    if (ASR::is_a<ASR::ArrayConstant_t>(*x)) {
        ASR::ArrayConstant_t* arr = ASR::down_cast<ASR::ArrayConstant_t>(x);
        for (size_t i = 0; i < n; i++) {
            elements[i] = ASRUtils::fetch_ArrayConstant_value(al, arr, i);
        }
    }
    return elements;
}

namespace Cshift {
    /*
        The statements of cshift or eoshift: `shift_along(d)` shifts along
        dimension `d`. A compile-time `dim` (or none) uses `shifting_dim`. A
        `runtime_dim` selects the dimension at run time, as in `Spread`:
        if (dim == 1) then ... else if (dim == 2) then ... else <rank> end if
    */
    template <typename ShiftAlong>
    static inline std::vector<ASR::stmt_t*> shift_along_dim(ASRBuilder &b,
            ShiftAlong shift_along, ASR::expr_t* runtime_dim, int rank,
            int shifting_dim) {
        if (!runtime_dim) {
            return shift_along(shifting_dim);
        }
        std::vector<ASR::stmt_t*> stmts = shift_along(rank);
        for (int d = rank - 1; d >= 1; d--) {
            stmts = {b.If(b.Eq(runtime_dim, b.i32(d)), shift_along(d), stmts)};
        }
        return stmts;
    }

    // An absent optional dummy passed as `dim` of cshift or eoshift means no
    // `dim`, so it becomes `present(dim) ? dim : 1`.
    static inline ASR::expr_t* dim_or_one_if_absent(Allocator &al,
            ASR::expr_t* dim) {
        return ArrIntrinsic::scalar_or_default_if_absent(al, dim, 1);
    }

    static inline int get_cshift_actual_dim(int rank, int curr_idx,
            int shifting_dim) {
        int actual_dim = -1;
        int count = 0;
        for (int i = 1; i <= rank; i++) {
            if (i == shifting_dim) continue;
            if (count == curr_idx) {
                actual_dim = i;
                break;
            }
            count++;
        }
        return actual_dim;
    }

    // Reduces `raw_shift` modulo `extent` (assumed > 0) into `shift_val` in
    // `[0, extent - 1]`. Performs the division in `max(shift_kind, index_kind)`
    // so large shifts of a wider integer kind are not truncated before modulo.
    static inline std::vector<ASR::stmt_t*> normalize_shift_stmts(
            ASRBuilder &b, ASR::expr_t* raw_shift, ASR::expr_t* extent,
            ASR::expr_t* shift_val, ASR::expr_t* shift_rem,
            int shift_kind, int index_kind) {
        int cmp_kind = std::max(shift_kind, index_kind);
        ASR::ttype_t* cmp_type = b.int_type(cmp_kind);
        ASR::expr_t* raw_cmp = (shift_kind == cmp_kind)
            ? raw_shift : b.i2i_t(raw_shift, cmp_type);
        ASR::expr_t* ext_cmp = (index_kind == cmp_kind)
            ? extent : b.i2i_t(extent, cmp_type);
        ASR::expr_t* rem = (cmp_kind == index_kind) ? shift_val : shift_rem;
        std::vector<ASR::stmt_t*> stmts = {
            b.Assignment(rem, raw_cmp),
            b.Assignment(rem, b.Sub(rem, b.Mul(ext_cmp, b.Div(rem, ext_cmp)))),
            b.If(b.Lt(rem, b.i_idx(0, cmp_kind)), {
                b.Assignment(rem, b.Add(rem, ext_cmp))
            }, {})
        };
        if (cmp_kind != index_kind) {
            stmts.push_back(b.Assignment(shift_val,
                b.i2i_t(rem, b.int_type(index_kind))));
        }
        return stmts;
    }

    static inline ASR::stmt_t* create_do_loop_helper_cshift_array_shift(
            Allocator &al, const Location &loc,
            std::vector<ASR::expr_t*> do_loop_variables, ASR::expr_t* j,
            ASR::expr_t* i, ASR::expr_t* shift_val, ASR::expr_t* shift_rem,
            ASR::expr_t* extent, ASR::expr_t* shift,
            ASR::expr_t* array, ASR::expr_t* res, int curr_idx,
            int shifting_dim, int shift_kind, int index_kind) {
        ASRBuilder b(al, loc);
        int rank = (int)do_loop_variables.size() + 1;
        int actual_dim = get_cshift_actual_dim(rank, curr_idx, shifting_dim);
        if (curr_idx == (int)do_loop_variables.size() - 1) {
            std::vector<ASR::expr_t*> array_vars(rank);
            std::vector<ASR::expr_t*> res_vars(rank);
            std::vector<ASR::expr_t*> shift_vars(rank - 1);

            array_vars[shifting_dim - 1] = j;
            res_vars[shifting_dim - 1] = i;

            int k = 0;
            for (int idim = 0; idim < rank; idim++) {
                if (idim == shifting_dim - 1) continue;
                array_vars[idim] = do_loop_variables[k];
                res_vars[idim] = do_loop_variables[k];
                // `shift` need not have the lower bounds of `array`
                shift_vars[k] = b.Add(do_loop_variables[k], b.Sub(
                    b.GetLBound(shift, k + 1, index_kind),
                    b.GetLBound(array, idim + 1, index_kind)));
                k++;
            }

            ASR::stmt_t* copy_current_element = b.Assignment(
                b.ArrayItem_01(res, res_vars), b.ArrayItem_01(array, array_vars));
            ASR::expr_t* lbound = b.GetLBound(array, shifting_dim, index_kind);
            ASR::expr_t* shift_start = b.Add(lbound, shift_val);
            std::vector<ASR::stmt_t*> loop_body = normalize_shift_stmts(
                b, b.ArrayItem_01(shift, shift_vars), extent, shift_val,
                shift_rem, shift_kind, index_kind);
            loop_body.push_back(b.Assignment(i, lbound));
            loop_body.push_back(b.DoLoop(j, shift_start,
                b.GetUBound(array, shifting_dim, index_kind), {
                    copy_current_element,
                    b.Assignment(i, b.Add(i, b.i_idx(1, index_kind)))
                }, nullptr));
            loop_body.push_back(b.DoLoop(j, lbound,
                b.Sub(shift_start, b.i_idx(1, index_kind)), {
                    copy_current_element,
                    b.Assignment(i, b.Add(i, b.i_idx(1, index_kind)))
                }, nullptr));
            return b.DoLoop(do_loop_variables[curr_idx],
                b.GetLBound(array, actual_dim, index_kind),
                b.GetUBound(array, actual_dim, index_kind),
                loop_body, nullptr);
        }
        return b.DoLoop(do_loop_variables[curr_idx],
            b.GetLBound(array, actual_dim, index_kind),
            b.GetUBound(array, actual_dim, index_kind), {
                create_do_loop_helper_cshift_array_shift(al, loc,
                    do_loop_variables, j, i, shift_val, shift_rem, extent,
                    shift, array, res, curr_idx + 1, shifting_dim,
                    shift_kind, index_kind)
            }, nullptr);
    }

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics &diagnostics) {
        ASRUtils::require_impl(x.n_args == 2 || x.n_args == 3,
            "`cshift` intrinsic accepts 2 or 3 arguments",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[0], "`array` argument of `cshift` "
            "cannot be nullptr", x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[1], "`shift` argument of `cshift` "
            "cannot be nullptr", x.base.base.loc, diagnostics);
    }

    // The shape of a constant array seen along the dimension it is shifted
    // along
    struct FoldShiftLayout {
        std::vector<int64_t> extents;
        int64_t size = 1;    // number of elements
        int64_t n = 1;       // extent of the shifted dimension
        int64_t stride = 1;  // column-major stride of the shifted dimension
        int64_t n_lines = 1; // number of 1-D sections along it
    };

    // The layout of the constant `array` shifted along `dim` (1 when `dim` is
    // absent). Returns false when the shape or `dim` is not known at compile
    // time or `dim` is out of range.
    static inline bool fold_shift_layout(ASR::expr_t *array, ASR::expr_t *dim,
            FoldShiftLayout &layout) {
        ASR::dimension_t *dims = nullptr;
        int64_t rank = (int64_t) ASRUtils::extract_dimensions_from_ttype(
            ASRUtils::expr_type(array), dims);
        int64_t dim_val = 1;
        if (dim && !extract_value(ASRUtils::expr_value(dim), dim_val)) {
            return false;
        }
        if (dim_val < 1 || dim_val > rank) {
            return false;
        }
        layout = FoldShiftLayout();
        for (int64_t i = 0; i < rank; i++) {
            int64_t extent = 0;
            if (!dims[i].m_length || !extract_value(
                    ASRUtils::expr_value(dims[i].m_length), extent)) {
                return false;
            }
            extent = std::max<int64_t>(extent, 0);
            layout.extents.push_back(extent);
            layout.size *= extent;
            if (i < dim_val - 1) {
                layout.stride *= extent;
            }
            if (i == dim_val - 1) {
                layout.n = extent;
            } else {
                layout.n_lines *= extent;
            }
        }
        return true;
    }

    // The constant values of `x` for each 1-D section along the shifted
    // dimension: `x` is a scalar, or an array with one element per section
    // in array element order. Returns false when `x` has the wrong size.
    static inline bool fold_line_values(Allocator &al, ASR::expr_t *x,
            const FoldShiftLayout &layout, std::vector<ASR::expr_t*> &values) {
        ASR::ttype_t *x_type = ASRUtils::expr_type(x);
        if (ASRUtils::is_array(x_type) &&
                ASRUtils::get_fixed_size_of_array(x_type) != layout.n_lines) {
            return false;
        }
        values = constant_elements(al, x, layout.n_lines);
        return true;
    }

    // The integer `shift` for each 1-D section along the shifted dimension
    static inline bool fold_line_shifts(Allocator &al, ASR::expr_t *shift,
            const FoldShiftLayout &layout, std::vector<int64_t> &shifts) {
        std::vector<ASR::expr_t*> values;
        if (!fold_line_values(al, shift, layout, values)) {
            return false;
        }
        shifts.resize(values.size());
        for (size_t i = 0; i < values.size(); i++) {
            if (!extract_value(values[i], shifts[i])) {
                return false;
            }
        }
        return true;
    }

    // Splits the column-major index `i` of an element of a non-empty array
    // into its 0-based index `k` along the shifted dimension and the index
    // `line` of the 1-D section along it that contains the element. The
    // element `d` places further along that section has index
    // `i + d * layout.stride`.
    static inline void fold_split_index(const FoldShiftLayout &layout,
            int64_t i, int64_t &k, int64_t &line) {
        k = (i / layout.stride) % layout.n;
        line = i % layout.stride + layout.stride * (i / (layout.stride * layout.n));
    }

    static ASR::expr_t *eval_Cshift(Allocator &al, const Location &loc,
            ASR::ttype_t *type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASRBuilder b(al, loc);
        FoldShiftLayout layout;
        if (!all_args_evaluated(args, false, true, true) ||
                !fold_shift_layout(args[0], args.size() == 3 ? args[2] : nullptr, layout)) {
            return nullptr;
        }
        int64_t size = layout.size;
        ASR::ArrayConstant_t *arr = ASR::down_cast<ASR::ArrayConstant_t>(ASRUtils::expr_value(args[0]));
        ASR::ttype_t* arr_type = expr_type(args[0]);
        std::vector<ASR::expr_t *> m_eles;
        if (is_integer(*arr_type)) {
            for (int64_t i = 0; i < size; i++) {
                int64_t ele = 0;
                if(extract_value(ASRUtils::fetch_ArrayConstant_value(al, arr, i), ele)) {
                    m_eles.push_back(b.i_t(ele, arr_type));
                }
            }
        } else if (is_real(*arr_type) || is_complex(*arr_type)) {
            // Copying the element constants keeps real(16) and complex(16)
            // elements exact
            m_eles = constant_elements(al, args[0], size);
        } else if (is_logical(*arr_type)) {
            for (int64_t i = 0; i < size; i++) {
                bool ele = false;
                if(extract_value(ASRUtils::fetch_ArrayConstant_value(al, arr, i), ele)) {
                    m_eles.push_back(b.bool_t(ele, arr_type));
                }
            }
        } else if (is_character(*arr_type)) {
            for (int64_t i = 0; i < size; i++) {
                std::string str = "";
                str = string_value(ASR::down_cast<ASR::StringConstant_t>(ASRUtils::fetch_ArrayConstant_value(al, arr, i)));
                m_eles.push_back(b.StringConstant(str, arr_type));
            }
        } else if (ASR::is_a<ASR::StructType_t>(*extract_type(arr_type))) {
            m_eles = constant_elements(al, args[0],
                ASRUtils::get_fixed_size_of_array(arr->m_type));
        } else {
            return nullptr;
        }
        std::vector<int64_t> shifts;
        if ((int64_t) m_eles.size() != size ||
                (size > 0 && !fold_line_shifts(al, args[1], layout, shifts))) {
            return nullptr;
        }
        int64_t n = layout.n;
        std::vector<ASR::expr_t *> res((size_t) size);
        for (int64_t i = 0; i < size; i++) {
            int64_t k = 0, line = 0;
            fold_split_index(layout, i, k, line);
            int64_t src = ((k + shifts[line] % n) % n + n) % n;
            res[i] = m_eles[i + (src - k) * layout.stride];
        }
        ASR::ttype_t *ele_type = extract_type(type);
        return b.ArrayConstant(res, ele_type, false, b.Array(layout.extents, ele_type));
    }

    static inline ASR::asr_t* create_Cshift(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::expr_t *array = args[0], *shift = args[1];
        bool is_type_allocatable = false;
        if (ASRUtils::is_allocatable(array)) {
            is_type_allocatable = true;
        }

        ASR::ttype_t *type_array = ASRUtils::type_get_past_allocatable_pointer(expr_type(array));
        ASR::ttype_t *type_shift = ASRUtils::type_get_past_allocatable_pointer(expr_type(shift));
        ASR::ttype_t *ret_type = ASRUtils::type_get_past_allocatable_pointer(expr_type(array));
        if ( !is_array(type_array) ) {
            append_error(diag, "The argument `array` in `cshift` must be of type Array", array->base.loc);
            return nullptr;
        }
        if( !is_integer(*type_shift) ) {
            append_error(diag, "The argument `shift` in `cshift` must be of type Integer", shift->base.loc);
            return nullptr;
        }
        ASR::dimension_t* array_dims = nullptr;
        int array_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_array, array_dims));
        int array_dim = -1;
        extract_value(array_dims[0].m_length, array_dim);
        ASRUtils::require_impl(array_rank > 0, "The argument `array` in `cshift` must be of rank > 0", array->base.loc, diag);
        int shift_rank = extract_n_dims_from_ttype(type_shift);
        if (shift_rank != 0 && shift_rank != array_rank - 1) {
            append_error(diag, "The argument `shift` in `cshift` must be scalar or have rank one less than `array`", shift->base.loc);
            return nullptr;
        }
        ASRBuilder b(al, loc);
        Vec<ASR::dimension_t> result_dims; result_dims.reserve(al, array_rank);
        int overload_id = 2;
        for(int i=0; i<array_rank; i++){
            result_dims.push_back(al, ArrIntrinsic::result_dim(b, array_dims[i].m_length));
        }
        ret_type = ASRUtils::duplicate_type(al, ret_type, &result_dims);
        if (is_type_allocatable) {
            ret_type = TYPE(ASRUtils::make_Allocatable_t_util(al, loc, ret_type));
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 3);
        m_args.push_back(al, array); m_args.push_back(al, shift);
        if (args.size() == 3 && args[2] != nullptr) {
            ASR::expr_t *dim = args[2];
            if( !is_integer(*ASRUtils::type_get_past_allocatable_pointer(expr_type(dim))) ) {
                append_error(diag, "The argument `dim` in `cshift` must be of type Integer", dim->base.loc);
                return nullptr;
            }
            m_args.push_back(al, dim_or_one_if_absent(al, dim));
        }

        ASR::expr_t *value = nullptr;
        if (all_args_evaluated(m_args, false, true, true)) {
            value = eval_Cshift(al, loc, ret_type, m_args, diag);
        }
        return make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::Cshift),
            m_args.p, m_args.n, overload_id, ret_type, value);
    }

    static inline ASR::expr_t* instantiate_Cshift(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &m_args, int64_t /*overload_id*/,
            int index_kind) {
        int shifting_dim = 1;
        // A `dim` that is not a compile-time constant selects the shifted
        // dimension at run time; for rank 1 it can only be 1.
        bool is_dim_runtime = false;
        if (m_args.size() == 3) {
            int64_t dim_val = -1;
            if (ASRUtils::extract_value(m_args[2].m_value, dim_val)) {
                shifting_dim = (int)dim_val;
            } else {
                is_dim_runtime = ASRUtils::extract_n_dims_from_ttype(return_type) > 1;
            }
        }
        bool is_shift_array = ASRUtils::is_array(arg_types[1]);
        std::string cshift_fn_name = "_lcompilers_cshift";
        if (is_shift_array) {
            cshift_fn_name += "_array_shift";
        }
        if (shifting_dim != 1) {
            cshift_fn_name += "_dim" + std::to_string(shifting_dim);
        }
        declare_basic_variables(cshift_fn_name);
        // The derived type of the elements of `array` and `result`
        ASR::symbol_t* struct_decl = ASR::is_a<ASR::StructType_t>(
                *ASRUtils::extract_type(arg_types[0]))
            ? ASRUtils::get_struct_sym_from_struct_expr(m_args[0].m_value)
            : nullptr;
        args.push_back(al, b.Variable(fn_symtab, "array",
            duplicate_type_with_empty_dims(al, arg_types[0]),
            ASR::intentType::In, struct_decl));
        ASR::ttype_t* shift_type = arg_types[1];
        if (is_shift_array) {
            ASR::dimension_t* m_dims = nullptr;
            size_t n_dims = extract_dimensions_from_ttype(shift_type, m_dims);
            Vec<ASR::dimension_t> shift_dims; shift_dims.reserve(al, n_dims);
            for (size_t idim = 0; idim < n_dims; idim++) {
                shift_dims.push_back(al, b.set_dim(
                    m_dims[idim].m_start ? ASRUtils::expr_value(m_dims[idim].m_start) : nullptr,
                    m_dims[idim].m_length ? ASRUtils::expr_value(m_dims[idim].m_length) : nullptr));
            }
            shift_type = ASRUtils::duplicate_type(al, shift_type, &shift_dims,
                ASRUtils::extract_physical_type(shift_type),
                !ASRUtils::is_dimension_empty(shift_dims.p, shift_dims.n));
        }
        fill_func_arg("shift", shift_type);
        if (is_dim_runtime) {
            fill_func_arg("dim", ASRUtils::type_get_past_allocatable_pointer(arg_types[2]));
        }
        ASR::ttype_t* return_type_ = return_type;
        /*
            cshift(array, shift, dim)
            for array of rank 2, the following code is generated:
            i = 1
            do j = shift + 1, ubound(array, 1)
                do k = 1, ubound(array, 2)
                    result(i, k) = array(j, k)
                end do
                i = i + 1
            end do
            do j = 1, shift
                do k = 1, ubound(array, 2)
                    result(i, k) = array(j, k)
                end do
                i = i + 1
            end do
            A `dim` known only at run time selects one such loop nest per
            dimension: if (dim == 1) then ... else if (dim == 2) then ...
        */
        if( !ASRUtils::is_fixed_size_array(return_type) ) {
            int64_t n_dims_return_type = ASRUtils::extract_n_dims_from_ttype(return_type);
            Vec<ASR::dimension_t> empty_dims;
            empty_dims.reserve(al, 2);
            for( int idim = 0; idim < n_dims_return_type; idim++ ) {
                ASR::dimension_t empty_dim;
                empty_dim.loc = loc;
                empty_dim.m_start = nullptr;
                empty_dim.m_length = nullptr;
                empty_dims.push_back(al, empty_dim);
            }
            // Not allocatable, so `result` is indexed from 1 like `array`
            return_type_ = ASRUtils::make_Array_t_util(al, loc,
                ASRUtils::extract_type(return_type_), empty_dims.p, empty_dims.size());
        }
        return_type_ = ArrIntrinsic::result_dummy_type(al, return_type_);
        ASR::expr_t *result = b.Variable(fn_symtab, "result", return_type_,
            ASR::intentType::Out, struct_decl);
        args.push_back(al, result);
        ASR::ttype_t* idx_type = b.int_type(index_kind);
        int shift_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[1]);
        int cmp_kind = std::max(shift_kind, index_kind);
        ASR::expr_t *i = declare("i", idx_type, Local);
        ASR::expr_t *j = declare("j", idx_type, Local);
        ASR::expr_t *extent = declare("extent", idx_type, Local);
        int n_dims = extract_n_dims_from_ttype(return_type);
        ASR::expr_t* shift_val = declare("shift_val", idx_type, Local);
        ASR::expr_t* shift_rem = (cmp_kind == index_kind)
            ? nullptr : declare("shift_rem", b.int_type(cmp_kind), Local);
        std::vector<ASR::expr_t*> do_loop_variables;
        for(int i=0; i<n_dims-1; i++) {
            ASR::expr_t* var = declare("i_" + std::to_string(i), idx_type, Local);
            do_loop_variables.push_back(var);
        }
        // The statements that shift `array` along dimension `sdim`.
        auto shift_along = [&](int sdim) -> std::vector<ASR::stmt_t*> {
            std::vector<ASR::stmt_t*> inner_stmts;
            if (is_shift_array) {
                inner_stmts.push_back(create_do_loop_helper_cshift_array_shift(al, loc,
                    do_loop_variables, j, i, shift_val, shift_rem, extent,
                    args[1], args[0], result, 0, sdim, shift_kind, index_kind));
            } else {
                inner_stmts = normalize_shift_stmts(b, args[1], extent,
                    shift_val, shift_rem, shift_kind, index_kind);
                ASR::expr_t* lbound = b.GetLBound(args[0], sdim, index_kind);
                ASR::expr_t* shift_start = b.Add(lbound, shift_val);
                inner_stmts.push_back(b.Assignment(i, lbound));
                ASR::stmt_t *do_loop = PassUtils::create_do_loop_helper_cshift(
                    al, loc, do_loop_variables, j, i, args[0], result, 0, sdim);
                inner_stmts.push_back(b.DoLoop(j, shift_start,
                    b.GetUBound(args[0], sdim, index_kind),
                    {do_loop, b.Assignment(i, b.Add(i, b.i_idx(1, index_kind)))},
                    nullptr));
                inner_stmts.push_back(b.DoLoop(j, lbound,
                    b.Sub(shift_start, b.i_idx(1, index_kind)),
                    {do_loop, b.Assignment(i, b.Add(i, b.i_idx(1, index_kind)))},
                    nullptr));
            }
            return {
                b.Assignment(extent, b.ArraySize(args[0], b.i_idx(sdim, index_kind), idx_type)),
                b.If(b.Gt(extent, b.i_idx(0, index_kind)), inner_stmts, {})
            };
        };
        for (ASR::stmt_t* stmt : shift_along_dim(b, shift_along,
                is_dim_runtime ? args[2] : nullptr, n_dims, shifting_dim)) {
            body.push_back(al, stmt);
        }
        body.push_back(al, b.Return());
        ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, fn_sym);
        Vec<ASR::call_arg_t> new_args; new_args.reserve(al, 3);
        new_args.push_back(al, m_args[0]);
        new_args.push_back(al, m_args[1]);
        if (is_dim_runtime) {
            new_args.push_back(al, m_args[2]);
        }
        return b.Call(fn_sym, new_args, return_type, nullptr);
    }

} // namespace Cshift

namespace Spread {
    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics &diagnostics) {
        ASRUtils::require_impl(x.n_args == 3,
            "`spread` intrinsic accepts 3 arguments",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[0], "`source` argument of `spread` "
            "cannot be nullptr", x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[1], "`dim` argument of `spread` "
            "cannot be nullptr", x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[2], "`ncopies` argument of `spread` "
            "cannot be nullptr", x.base.base.loc, diagnostics);
        if (x.m_overload_id == -1) {
            // `create_Spread` stores a scalar `source` as the one element
            // array `[source]` and marks it with `overload_id` -1, so that
            // the scalar can be recovered (the Fortran printer does). Passes
            // may move the array constructor into a temporary, possibly of
            // deferred shape, so only its shape is checked: rank 1, and
            // extent 1 when the extent is a constant.
            ASR::dimension_t* source_dims = nullptr;
            size_t source_rank = ASRUtils::extract_dimensions_from_ttype(
                ASRUtils::expr_type(x.m_args[0]), source_dims);
            int64_t source_extent = 1;
            if (source_rank == 1 && source_dims[0].m_length &&
                    ASRUtils::expr_value(source_dims[0].m_length)) {
                ASRUtils::extract_value(ASRUtils::expr_value(
                    source_dims[0].m_length), source_extent);
            }
            ASRUtils::require_impl(source_rank == 1 && source_extent == 1,
                "asr.verify.spread.scalar_source",
                "`spread` with `overload_id` -1 (a scalar `source`) must have "
                "a rank 1 array with one element as `source`",
                x.base.base.loc, diagnostics);
            ASRUtils::require_impl(
                ASRUtils::extract_n_dims_from_ttype(x.m_type) == 1,
                "asr.verify.spread.scalar_source_rank",
                "`spread` of a scalar `source` must return a rank 1 array",
                x.base.base.loc, diagnostics);
        }
    }

    // Folds `spread` of a constant `source` of any rank. In column-major
    // order the result repeats `ncopies` times each block of `source` made of
    // the elements that differ only in the dimensions before `dim`. The
    // element constants are copied, so every element type and kind is kept
    // exactly.
    static ASR::expr_t *eval_Spread(Allocator &al, const Location &loc,
            ASR::ttype_t *type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASRBuilder b(al, loc);
        if (!all_args_evaluated(args, false, false, true)) {
            return nullptr;
        }
        ASR::expr_t *source_value = ASRUtils::expr_value(args[0]);
        int64_t dim = 0, ncopies = 0;
        if (!source_value || !ASR::is_a<ASR::ArrayConstant_t>(*source_value) ||
                !ASRUtils::extract_value(ASRUtils::expr_value(args[1]), dim) ||
                !ASRUtils::extract_value(ASRUtils::expr_value(args[2]), ncopies)) {
            return nullptr;
        }
        int64_t size = ASRUtils::get_fixed_size_of_array(
            ASR::down_cast<ASR::ArrayConstant_t>(source_value)->m_type);
        // The value of a multi-dimensional array may be flattened to a
        // rank-1 ArrayConstant, so the extents come from the type of `source`
        ASR::dimension_t *dims = nullptr;
        int64_t rank = ASRUtils::extract_dimensions_from_ttype(
            ASRUtils::expr_type(args[0]), dims);
        if (dim < 1 || dim > rank + 1) {
            return nullptr;
        }
        // The result type is still built from the raw negative `ncopies`
        // (#15392), so a rank >= 2 `source` with a negative `ncopies` is
        // left unfolded, as before; rank-1 sources keep their old folding
        if (ncopies < 0 && rank > 1) {
            return nullptr;
        }
        int64_t block = 1, total = 1;
        for (int64_t i = 0; i < rank; i++) {
            int64_t length = -1;
            if (!dims[i].m_length || !ASRUtils::extract_value(
                    ASRUtils::expr_value(dims[i].m_length), length) || length < 0) {
                return nullptr;
            }
            if (i < dim - 1) block *= length;
            total *= length;
        }
        if (total != size) {
            return nullptr;
        }
        // Every rank is bounded by `array_fold_size_limit` result elements so
        // large spreads stay run-time calls instead of bloating the binary
        // with static constant data.
        if (size > 0 && ncopies > 0 && ncopies > array_fold_size_limit / size) {
            return nullptr;
        }
        ASR::ArrayConstant_t *source_const =
            ASR::down_cast<ASR::ArrayConstant_t>(source_value);
        if (size == 0 || ncopies <= 0) {
            return ASRUtils::EXPR(ASR::make_ArrayConstant_t(
                al, loc, 0, nullptr, type, source_const->m_storage_format));
        }
        ASR::ttype_t *elem_type = ASRUtils::type_get_past_array(source_const->m_type);
        if (ASRUtils::is_character(*elem_type)) {
            int64_t str_len = -1;
            ASR::expr_t *m_len = ASR::down_cast<ASR::String_t>(elem_type)->m_len;
            if (!m_len || !ASRUtils::extract_value(ASRUtils::expr_value(m_len), str_len) || str_len < 0) {
                return nullptr;
            }
        }
        int64_t elem_bytes = ASRUtils::get_ArrayConstant_data_size(1, elem_type);
        if (source_const->m_n_data != size * elem_bytes) {
            return nullptr;
        }
        int64_t result_size = size * ncopies;
        int64_t total_bytes = result_size * elem_bytes;
        void *res_data = nullptr;
        bool is_str = ASRUtils::is_character(*elem_type);
        if (total_bytes > 0) {
            uint8_t *dst = new uint8_t[total_bytes + (is_str ? 1 : 0)];
            const uint8_t *src = static_cast<const uint8_t*>(source_const->m_data);
            int64_t block_bytes = block * elem_bytes;
            int64_t out_offset = 0;
            for (int64_t first = 0; first < size; first += block) {
                const uint8_t *src_block = src + first * elem_bytes;
                for (int64_t j = 0; j < ncopies; j++) {
                    std::memcpy(dst + out_offset, src_block, block_bytes);
                    out_offset += block_bytes;
                }
            }
            if (is_str) {
                dst[total_bytes] = '\0';
            }
            res_data = dst;
        } else if (is_str) {
            char *dst = new char[1];
            dst[0] = '\0';
            res_data = dst;
        }
        return ASRUtils::EXPR(ASR::make_ArrayConstant_t(
            al, loc, total_bytes, res_data, type, source_const->m_storage_format));
    }

    // The extent of dimension `i_ + 1` of `spread(array, dim, ncopies)`,
    // where `ncopies` is the extent of the new dimension and `array_size(j)`
    // gives the extent of dimension `j` of `array`, with the type of
    // `ncopies`. `j` is always an integer constant.
    //
    // `ArraySize` is a template rather than `std::function`. GCC 11 at -O3
    // puts the `std::_Function_handler` of the lambda in `get_result_dimension`
    // into the COMDAT group of `get_function_by_name_db`, and the release
    // link then discards that group while a relocation in the same object
    // still names it (Exhaustive `build-and-push-image`).
    template <typename ArraySize>
    static inline ASR::expr_t* result_extent(Allocator& al, const Location& loc,
        ASR::expr_t* array, ASR::expr_t* ncopies, int64_t i_, ASR::expr_t* dim,
        bool is_dim_const, const ArraySize& array_size,
        diag::Diagnostics& diag) {
        int64_t i = i_ + 1;
        ASRUtils::ASRBuilder b(al, loc);
        if( is_dim_const ) {
            int64_t dim_ = -1;
            ASRUtils::is_value_constant(dim, dim_);
            if( i == dim_ ) {
                return ncopies;
            }
            return array_size(b.i32(i < dim_ ? i : i - 1));
        }
        // merge(ncopies, merge(original_shape[i], original_shape[i - 1], i < dim), i == dim)
        Vec<ASR::expr_t*> args_merge2; args_merge2.reserve(al, 3);
        Vec<ASR::expr_t*> args_merge3; args_merge3.reserve(al, 3);

        // `i` runs over the result's dimensions, one more than the array
        // has. Only `dim` is a run-time value, so the two candidate
        // dimensions of the array are constants. The first is only
        // selected when `i < dim`, so it is never the appended dimension,
        // and the second only when `i > dim`, so it is never dimension 0,
        // but each index still has to name a dimension the array actually
        // has for the expression to be well formed.
        int64_t array_rank = ASRUtils::extract_n_dims_from_ttype(
            ASRUtils::expr_type(array));
        args_merge2.push_back(al, array_size(b.i32(std::min(i, array_rank))));
        args_merge2.push_back(al, array_size(b.i32(std::max<int64_t>(i - 1, 1))));
        args_merge2.push_back(al, b.Lt(b.i32(i), dim));
        ASR::expr_t* merge_for_i_ne_dim = EXPR(Merge::create_Merge(al, loc, args_merge2, diag));

        args_merge3.push_back(al, ncopies);
        args_merge3.push_back(al, merge_for_i_ne_dim);
        args_merge3.push_back(al, b.Eq(b.i32(i), dim));
        return EXPR(Merge::create_Merge(al, loc, args_merge3, diag));
    }

    static inline ASR::expr_t* get_result_dimension(Allocator& al, const Location& loc,
        ASR::expr_t* array, ASR::expr_t* ncopies, int64_t i_, ASR::expr_t* dim,
        bool is_dim_const, diag::Diagnostics& diag) {
        ASRUtils::ASRBuilder b(al, loc);
        bool is_fixed_size_array = ASRUtils::is_fixed_size_array(ASRUtils::expr_type(array));
        ASR::dimension_t* array_dims = nullptr;
        ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(array), array_dims);
        return result_extent(al, loc, array, ncopies, i_, dim, is_dim_const,
            [&](ASR::expr_t* j) -> ASR::expr_t* {
                int64_t j_ = -1;
                if( is_dim_const && is_fixed_size_array &&
                        ASRUtils::extract_value(j, j_) ) {
                    return array_dims[j_ - 1].m_length;
                }
                return b.ArraySize(array, j, int32);
            }, diag);
    }

    static inline ASR::asr_t* create_Spread(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::expr_t *source = args[0], *dim = args[1], *ncopies = args[2];
        bool is_scalar = false;
        ASR::ttype_t *type_source = ASRUtils::type_get_past_allocatable_pointer(expr_type(source));
        ASR::ttype_t *type_dim = ASRUtils::type_get_past_allocatable_pointer(expr_type(dim));
        ASR::ttype_t *type_ncopies = ASRUtils::type_get_past_allocatable_pointer(expr_type(ncopies));
        ASR::ttype_t *ret_type = ASRUtils::type_get_past_allocatable_pointer(expr_type(source));

        // If the source is an assumed-length string (character(*)), the return
        // type must not carry AssumedLength — that's only valid for dummy
        // arguments and is invalid in ASR for a function return.  Convert to
        // ExpressionLength with len = StringLen(source).
        ASR::ttype_t* ret_elem = ASRUtils::extract_type(ret_type);
        if( ASR::is_a<ASR::String_t>(*ret_elem) ) {
            ASR::String_t* str_t = ASR::down_cast<ASR::String_t>(ret_elem);
            if( str_t->m_len_kind == ASR::string_length_kindType::AssumedLength ) {
                ASR::expr_t* source_for_len = args[0];
                ASR::expr_t* len_expr = ASRUtils::EXPR(
                    ASR::make_StringLen_t(al, loc, source_for_len,
                        ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr));
                ASR::ttype_t* new_str = ASRUtils::TYPE(ASR::make_String_t(
                    al, loc, str_t->m_kind, len_expr,
                    ASR::string_length_kindType::ExpressionLength,
                    str_t->m_physical_type));
                // Rebuild ret_type with the corrected element type
                ASR::dimension_t* rdims = nullptr;
                size_t rn = ASRUtils::extract_dimensions_from_ttype(ret_type, rdims);
                if( rn > 0 ) {
                    ret_type = ASRUtils::make_Array_t_util(al, loc, new_str,
                        rdims, rn);
                } else {
                    ret_type = new_str;
                }
            }
        }

        ASRBuilder b(al, loc);
        int overload_id = 2;
        if(ASR::is_a<ASR::Integer_t>(*type_source) || ASR::is_a<ASR::Real_t>(*type_source) ||
            ASR::is_a<ASR::String_t>(*type_source) || ASR::is_a<ASR::Logical_t>(*type_source) ||
            ASR::is_a<ASR::Complex_t>(*type_source) ||
            (ASR::is_a<ASR::StructType_t>(*type_source) && !ASRUtils::is_class_type(type_source)) ){
            // Case : When Scalar is passed as source in Spread()
            is_scalar = true;
            Vec<ASR::expr_t *> m_eles; m_eles.reserve(al, 1);
            m_eles.push_back(al, source);
            if (ASR::is_a<ASR::String_t>(*type_source)) {
                // A constant source gets the constant's length, so that the
                // `[source]` wrapper and the folded result have a fixed
                // element length (the source's own length can be a run-time
                // expression, e.g. for `trim("ab ")`).
                ASR::expr_t* source_value = ASRUtils::expr_value(source);
                if (source_value && ASR::is_a<ASR::StringConstant_t>(*source_value)) {
                    ASR::String_t* source_string = ASR::down_cast<ASR::String_t>(type_source);
                    int64_t len = string_value_characters(
                        ASR::down_cast<ASR::StringConstant_t>(source_value)).size();
                    type_source = ASRUtils::TYPE(ASR::make_String_t(al, loc,
                        source_string->m_kind, b.i32(len),
                        ASR::string_length_kindType::ExpressionLength,
                        source_string->m_physical_type));
                    ret_type = type_source;
                }
            }
            ASR::ttype_t *fixed_size_type = b.Array({(int64_t) 1}, type_source);
            source = EXPR(ASRUtils::make_ArrayConstructor_t_util(al, loc,m_eles.p,
                          m_eles.n, fixed_size_type, ASR::arraystorageType::ColMajor));
            type_source = ASRUtils::type_get_past_allocatable_pointer(expr_type(source));
            overload_id = -1;
        }

        if ( !is_array(type_source) ) {
            append_error(diag, "The argument `source` in `spread` must be of type Array", source->base.loc);
            return nullptr;
        }
        if( !is_integer(*type_dim) ) {
            append_error(diag, "The argument `dim` in `spread` must be of type Integer", dim->base.loc);
            return nullptr;
        }
        if( !is_integer(*type_ncopies) ) {
            append_error(diag, "The argument `ncopies` in `spread` must be of type Integer", ncopies->base.loc);
            return nullptr;
        }
        ASR::dimension_t* source_dims = nullptr;
        int source_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_source, source_dims));
        ASRUtils::require_impl(source_rank > 0, "The argument `source` in `spread` must be of rank > 0", source->base.loc, diag);
        // `dim` must satisfy 1 <= dim <= source_rank + 1 (spread adds a new
        // dimension). For a scalar source the original rank is 0, so only
        // dim == 1 is valid, even though the scalar is wrapped into a rank-1
        // array internally above. A compile-time-constant dim outside this
        // range used to crash later (out-of-bounds dimension access); reject
        // it up front, matching gfortran's "is not a valid dimension index"
        // error. A runtime dim cannot be validated here.
        if (ASRUtils::is_value_constant(dim)) {
            int max_dim = (is_scalar ? 1 : source_rank + 1);
            int64_t dim_value = 0;
            if (ASRUtils::extract_value(dim, dim_value)
                    && (dim_value < 1 || dim_value > max_dim)) {
                append_error(diag, "Dimension index " + std::to_string(dim_value) +
                    " is out of range for `spread`; expected 1 <= dim <= " +
                    std::to_string(max_dim), dim->base.loc);
                return nullptr;
            }
        }
        // A constant `ncopies` gives the extent by value: a scope that uses the
        // result need not reach the named constant.
        ASR::expr_t *extent = ASRUtils::expr_value(ncopies);
        if( extent == nullptr ) {
            extent = ncopies;
        }
        if( is_scalar ){
            Vec<ASR::dimension_t> result_dims; result_dims.reserve(al, 1);
            result_dims.push_back(al, ArrIntrinsic::result_dim(b, extent));
            ret_type = ASRUtils::duplicate_type(al, ret_type, &result_dims);
        } else {
            bool is_dim_compile_time_constant = ASRUtils::is_value_constant(dim);
            Vec<ASR::dimension_t> result_dims;
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(type_source);
            result_dims.reserve(al, (int) n_dims + 1);
            Vec<ASR::expr_t*> args_merge; args_merge.reserve(al, 3);
            ASRUtils::ASRBuilder b(al, loc);
            for( int it = 0; it < (int) n_dims + 1; it++ ) {
                ASR::dimension_t rdim;
                rdim.loc = source->base.loc;
                rdim.m_start = b.i32(1);
                rdim.m_length = Spread::get_result_dimension(
                    al, loc, source, extent, it, dim,
                    is_dim_compile_time_constant, diag);
                result_dims.push_back(al, rdim);
            }
            ret_type = ASRUtils::duplicate_type(al, ret_type, &result_dims);
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 3);
        m_args.push_back(al, source); m_args.push_back(al, dim);
        m_args.push_back(al, ncopies);
        ASR::expr_t *value = nullptr;
        if (all_args_evaluated(m_args, false, false, true)) {
            value = eval_Spread(al, loc, ret_type, m_args, diag);
        }
        return make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::Spread),
            m_args.p, m_args.n, overload_id, ret_type, value);
    }

    static inline ASR::stmt_t* generate_loop(Allocator& al, const Location& loc,
        int64_t n_dims_return_type, int64_t d, ASR::expr_t* i, ASR::expr_t* result,
        ASR::expr_t* source, ASR::expr_t* ncopies, ASR::ttype_t* return_type) {
        ASRBuilder b(al, loc);
        Vec<ASR::array_index_t> result_indices; result_indices.reserve(al, n_dims_return_type);
        for( int64_t ri = 0; ri < n_dims_return_type; ri++ ) {
            ASR::array_index_t rindex;
            rindex.loc = loc;
            if( ri + 1 == d ) {
                rindex.m_left = nullptr;
                rindex.m_right = i;
                rindex.m_step = nullptr;
                result_indices.push_back(al, rindex);
                continue;
            }
            rindex.m_left = b.ArrayLBound(result, ri + 1);
            rindex.m_right = b.ArrayUBound(result, ri + 1);
            rindex.m_step = b.i32(1);
            result_indices.push_back(al, rindex);
        }

        ASR::expr_t* result_section = nullptr;
        if( n_dims_return_type == 1 ) {
            result_section = EXPR(ASR::make_ArrayItem_t(al, loc, result,
                    result_indices.p, result_indices.size(), ASRUtils::extract_type(return_type),
                    ASR::arraystorageType::ColMajor, nullptr, false));
            source = b.ArrayItem_01(source, {b.i32(1)});
        } else {
            ASR::ttype_t* result_section_type = ASRUtils::create_array_type_with_empty_dims(
                al, n_dims_return_type - 1, ASRUtils::extract_type(return_type));
            result_section = EXPR(ASR::make_ArraySection_t(al, loc, result,
                    result_indices.p, result_indices.size(), result_section_type, nullptr));
        }
        return b.DoLoop(i, b.i32(1), ncopies, {
            b.Assignment(result_section, source)
        }, nullptr);
    }

    static inline ASR::expr_t* instantiate_Spread(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &m_args, int64_t /*overload_id*/,
            int index_kind) {
        declare_basic_variables("_lcompilers_spread");
        bool is_struct_type_arg = ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(arg_types[0]));
        if (is_struct_type_arg) {
            fill_func_arg_struct_type("source", duplicate_type_with_empty_dims(al, arg_types[0]), m_args[0].m_value);
        } else {
            fill_func_arg("source", duplicate_type_with_empty_dims(al, arg_types[0]));
        }
        fill_func_arg("dim", arg_types[1]);
        fill_func_arg("ncopies", arg_types[2]);

        // Save the original return type for the FunctionCall node (caller's scope).
        ASR::ttype_t* caller_return_type = return_type;

        int64_t n_dims_return_type = ASRUtils::extract_n_dims_from_ttype(return_type);
        bool is_allocatable = ASRUtils::is_allocatable(return_type);
        Vec<ASR::dimension_t> empty_dims;
        empty_dims.reserve(al, n_dims_return_type);
        for( int idim = 0; idim < n_dims_return_type; idim++ ) {
            ASR::dimension_t empty_dim;
            empty_dim.loc = loc;
            empty_dim.m_start = nullptr;
            empty_dim.m_length = nullptr;
            empty_dims.push_back(al, empty_dim);
        }

        // For string element types with ExpressionLength, the length expression
        // references the caller's variable (e.g. StringLen(deferred_text)).
        // Inside this generated function, we must use StringLen(source_param)
        // where source_param is the function's own source argument.
        ASR::ttype_t* elem_type = ASRUtils::extract_type(return_type);
        if( ASR::is_a<ASR::String_t>(*elem_type) ) {
            ASR::String_t* str = ASR::down_cast<ASR::String_t>(elem_type);
            if( str->m_len_kind == ASR::string_length_kindType::ExpressionLength ) {
                ASR::expr_t* source_param = args[0]; // function's own source arg
                ASR::expr_t* new_len = ASRUtils::EXPR(
                    ASR::make_StringLen_t(al, loc, source_param,
                        ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr));
                elem_type = ASRUtils::TYPE(ASR::make_String_t(
                    al, loc, str->m_kind, new_len,
                    ASR::string_length_kindType::ExpressionLength,
                    str->m_physical_type));
            }
        }

        return_type = ASRUtils::make_Array_t_util(al, loc,
            elem_type, empty_dims.p, empty_dims.size());
        if( is_allocatable ) {
            return_type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc, return_type));
        }

        // Also rebuild caller_return_type with empty dims for the FunctionCall node.
        ASR::ttype_t* caller_elem = ASRUtils::extract_type(caller_return_type);
        caller_return_type = ASRUtils::make_Array_t_util(al, loc,
            caller_elem, empty_dims.p, empty_dims.size());
        if( is_allocatable ) {
            caller_return_type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc, caller_return_type));
        }

        diag::Diagnostics diag;

        ASR::expr_t *result;
        if (is_struct_type_arg) {
            result = declare_struct_type("result", return_type, Out, m_args[0].m_value);
        } else {
            result = declare("result",
                ArrIntrinsic::result_dummy_type(al, return_type), Out);
        }
        args.push_back(al, result);
        ASR::expr_t *i = declare("i", b.int_type(index_kind), Local);
        ASR::expr_t *source = args[0], *dim = args[1], *ncopies = args[2];
        ASR::stmt_t* current_else = generate_loop(al, loc, n_dims_return_type,
            n_dims_return_type, i, result, source, ncopies, return_type);
        for( int64_t d = n_dims_return_type - 2; d >= 0; d-- ) {
            ASR::stmt_t* if_stmt = generate_loop(al, loc, n_dims_return_type,
                d + 1, i, result, source, ncopies, return_type);
            current_else = b.If(b.Eq(dim, b.i_t(d + 1, ASRUtils::expr_type(dim))), {if_stmt}, {current_else});
        }
        body.push_back(al, current_else);
        body.push_back(al, b.Return());
        ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, fn_sym);
        return b.Call(fn_sym, m_args, caller_return_type, nullptr);
    }

} // namespace Spread

namespace Eoshift {
    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics &diagnostics) {
        ASRUtils::require_impl(x.n_args == 2 || x.n_args == 3 || x.n_args == 4,
            "`eoshift` intrinsic accepts atleast 2 and atmost 4 arguments",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[0], "`array` argument of `eoshift` "
            "cannot be nullptr", x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[1], "`shift` argument of `eoshift` "
            "cannot be nullptr", x.base.base.loc, diagnostics);
        int array_rank = ASRUtils::extract_n_dims_from_ttype(
            ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(x.m_args[0])));
        int shift_rank = ASRUtils::extract_n_dims_from_ttype(
            ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(x.m_args[1])));
        ASRUtils::require_impl(shift_rank == 0 || shift_rank == array_rank - 1,
            "`shift` argument of `eoshift` must be scalar or have rank one less than `array`",
            x.base.base.loc, diagnostics);
        if (x.n_args >= 3 && x.m_args[2]) {
            int boundary_rank = ASRUtils::extract_n_dims_from_ttype(
                ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(x.m_args[2])));
            ASRUtils::require_impl(boundary_rank == 0 || boundary_rank == array_rank - 1,
                "`boundary` argument of `eoshift` must be scalar or have rank one less than `array`",
                x.base.base.loc, diagnostics);
        }
    }

    static ASR::expr_t *eval_Eoshift(Allocator &al, const Location &loc,
            ASR::ttype_t *type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASRBuilder b(al, loc);
        Cshift::FoldShiftLayout layout;
        // `boundary` is missing for types without a default boundary
        if (args.size() < 3 || !args[2] ||
                !all_args_evaluated(args, false, true, true) ||
                !Cshift::fold_shift_layout(args[0], args.size() == 4 ? args[3] : nullptr, layout)) {
            return nullptr;
        }
        int64_t size = layout.size;
        ASR::ArrayConstant_t *arr = ASR::down_cast<ASR::ArrayConstant_t>(ASRUtils::expr_value(args[0]));
        ASR::ttype_t* arr_type = expr_type(args[0]);
        ASR::expr_t *final_boundary = args[2];
        ASR::ttype_t* boundary_type = expr_type(args[2]);
        std::vector<ASR::expr_t *> m_eles;
        if (is_integer(*arr_type)) {
            for (int64_t i = 0; i < size; i++) {
                int64_t ele = 0;
                if(extract_value(ASRUtils::fetch_ArrayConstant_value(al, arr, i), ele)) {
                    m_eles.push_back(b.i_t(ele, arr_type));
                }
            }
        } else if (is_real(*arr_type) || is_complex(*arr_type)) {
            // Copying the element constants keeps real(16) and complex(16)
            // elements exact
            m_eles = constant_elements(al, args[0], size);
        } else if (is_logical(*arr_type)) {
            for (int64_t i = 0; i < size; i++) {
                bool ele = false;
                if(extract_value(ASRUtils::fetch_ArrayConstant_value(al, arr, i), ele)) {
                    m_eles.push_back(b.bool_t(ele, arr_type));
                }
            }
        } else if (is_character(*arr_type)) {
            std::string str = "";
            for (int64_t i = 0; i < size; i++) {
                str = string_value(ASR::down_cast<ASR::StringConstant_t>(ASRUtils::fetch_ArrayConstant_value(al, arr, i)));
                m_eles.push_back(b.StringConstant(str, arr_type));
            }
            str = std::string(str.length(), ' ');
            if(is_logical(*boundary_type)){
                final_boundary = b.StringConstant(str, arr_type);
            }
        } else if (ASR::is_a<ASR::StructType_t>(*extract_type(arr_type))) {
            // A derived-type `array` always has a `boundary` (there is no
            // default one); use its `StructConstant` value
            m_eles = constant_elements(al, args[0],
                ASRUtils::get_fixed_size_of_array(arr->m_type));
            final_boundary = ASRUtils::expr_value(args[2]);
        } else {
            return nullptr;
        }
        std::vector<int64_t> shifts;
        std::vector<ASR::expr_t *> boundaries;
        if ((int64_t) m_eles.size() != size || (size > 0 &&
                (!Cshift::fold_line_shifts(al, args[1], layout, shifts) ||
                 !Cshift::fold_line_values(al, final_boundary, layout, boundaries)))) {
            return nullptr;
        }
        std::vector<ASR::expr_t *> res((size_t) size);
        for (int64_t i = 0; i < size; i++) {
            int64_t k = 0, line = 0;
            Cshift::fold_split_index(layout, i, k, line);
            int64_t shift = shifts[line];
            if (shift >= -k && shift < layout.n - k) {
                res[i] = m_eles[i + shift * layout.stride];
            } else {
                res[i] = boundaries[line];
            }
        }
        ASR::ttype_t *ele_type = extract_type(type);
        return b.ArrayConstant(res, ele_type, false, b.Array(layout.extents, ele_type));
    }

    static inline ASR::stmt_t* build_eoshift_array_shift_loop(
            Allocator &al, const Location &loc,
            std::vector<ASR::expr_t*> &do_loop_variables,
            std::vector<ASR::stmt_t*> &inner_body,
            ASR::expr_t* array, int shifting_dim, int index_kind, int curr_idx) {
        ASRUtils::ASRBuilder b(al, loc);
        int rank = (int)do_loop_variables.size() + 1;
        int actual_dim = -1;
        int count = 0;
        for(int i=1; i<=rank; i++) {
            if(i == shifting_dim) continue;
            if(count == curr_idx) {
                actual_dim = i;
                break;
            }
            count++;
        }
        if (curr_idx == (int)do_loop_variables.size() - 1) {
            return b.DoLoop(do_loop_variables[curr_idx],
                b.GetLBound(array, actual_dim, index_kind),
                b.GetUBound(array, actual_dim, index_kind),
                inner_body, nullptr);
        }
        return b.DoLoop(do_loop_variables[curr_idx],
            b.GetLBound(array, actual_dim, index_kind),
            b.GetUBound(array, actual_dim, index_kind), {
                build_eoshift_array_shift_loop(al, loc, do_loop_variables,
                    inner_body, array, shifting_dim, index_kind, curr_idx + 1)
            }, nullptr);
    }

    static inline ASR::asr_t* create_Eoshift(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::expr_t *array = args[0], *shift = args[1], *boundary = args[2], *dim = args[3];
        bool is_type_allocatable = false;
        bool is_boundary_present = false;
        bool is_dim_present = false;
        if (ASRUtils::is_allocatable(array)) {
            is_type_allocatable = true;
        }
        if (boundary) {
            is_boundary_present = true;
        }
        if (dim) {
            is_dim_present = true;
        }
        ASR::ttype_t *type_array = ASRUtils::type_get_past_allocatable_pointer(expr_type(array));
        ASR::ttype_t *type_shift = ASRUtils::type_get_past_allocatable_pointer(expr_type(shift));
        ASR::ttype_t *type_boundary = nullptr;
        if(is_boundary_present){
            type_boundary = ASRUtils::type_get_past_allocatable_pointer(expr_type(boundary));
        }
        ASR::ttype_t *ret_type = type_array;
        if ( !is_array(type_array) ) {
            append_error(diag, "The argument `array` in `eoshift` must be of type Array", array->base.loc);
            return nullptr;
        }
        if( !is_integer(*type_shift) ) {
            append_error(diag, "The argument `shift` in `eoshift` must be of type Integer", shift->base.loc);
            return nullptr;
        }
        if( is_boundary_present && (!ASRUtils::check_equal_type(type_boundary, type_array, boundary, array))) {
            append_error(diag, "'boundary' argument of 'eoshift' intrinsic must have the same type as 'array'", boundary->base.loc);
            return nullptr;
        }
        if (!is_boundary_present && ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(type_array))) {
            append_error(diag, "Missing 'boundary' argument to 'eoshift' intrinsic", array->base.loc);
            return nullptr;
        }
        ASR::dimension_t* array_dims = nullptr;
        int array_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_array, array_dims));
        int array_dim = -1;
        extract_value(array_dims[0].m_length, array_dim);
        ASRUtils::require_impl(array_rank > 0, "The argument `array` in `eoshift` must be of rank > 0", array->base.loc, diag);
        int shift_rank = extract_n_dims_from_ttype(type_shift);
        if (shift_rank > 0 && shift_rank != array_rank - 1) {
            append_error(diag, "The argument `shift` in `eoshift` must be scalar or have rank one less than `array`", shift->base.loc);
            return nullptr;
        }
        if (is_boundary_present) {
            int boundary_rank = extract_n_dims_from_ttype(type_boundary);
            if (boundary_rank > 0 && boundary_rank != array_rank - 1) {
                append_error(diag, "The argument `boundary` in `eoshift` must be scalar or have rank one less than `array`", boundary->base.loc);
                return nullptr;
            }
        }
        ASRBuilder b(al, loc);
        Vec<ASR::dimension_t> result_dims; result_dims.reserve(al, array_rank);
        int overload_id = 2;
        for (int i = 0; i < array_rank; i++) {
            result_dims.push_back(al, ArrIntrinsic::result_dim(b, array_dims[i].m_length));
        }
        ret_type = ASRUtils::duplicate_type(al, ret_type, &result_dims);
        if (is_type_allocatable) {
            ret_type = TYPE(ASRUtils::make_Allocatable_t_util(al, loc, ret_type));
        }
        ASR::expr_t *final_boundary = nullptr;
        if(is_boundary_present){
            final_boundary = boundary;
        }
        else{
            // The zero of the element type and kind (blanks for character)
            ASR::ttype_t *element_type = ASRUtils::extract_type(type_array);
            if (is_character(*element_type)
                    && ASRUtils::get_fixed_string_len(element_type) < 0) {
                // A length that is not constant gets a single blank, which
                // blank-pads to the length of every element it is assigned to
                final_boundary = b.StringBlank(
                    ASRUtils::get_string_type(element_type)->m_kind);
            } else {
                // Blanks of the constant length for character, which
                // `eval_Eoshift` can fold into the result
                final_boundary = ASRUtils::get_constant_zero_with_given_type(
                    al, element_type);
            }
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 4);
        m_args.push_back(al, array); m_args.push_back(al, shift); m_args.push_back(al, final_boundary);
        if (is_dim_present) {
            m_args.push_back(al, Cshift::dim_or_one_if_absent(al, dim));
        }
        ASR::expr_t *value = nullptr;
        if (all_args_evaluated(m_args, false, true, true)) {
            value = eval_Eoshift(al, loc, ret_type, m_args, diag);
        }
        return make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::Eoshift),
            m_args.p, m_args.n, overload_id, ret_type, value);
    }

    static inline ASR::expr_t* instantiate_Eoshift(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &m_args, int64_t /*overload_id*/,
            int index_kind) {
        int shifting_dim = 1;
        // A `dim` that is not a compile-time constant selects the shifted
        // dimension at run time; for rank 1 it can only be 1.
        bool is_dim_runtime = false;
        if (m_args.size() == 4) {
            int64_t dim_val = -1;
            if (ASRUtils::extract_value(m_args[3].m_value, dim_val)) {
                shifting_dim = (int)dim_val;
            } else {
                is_dim_runtime = ASRUtils::extract_n_dims_from_ttype(return_type) > 1;
            }
        }
        bool is_shift_array = ASRUtils::is_array(arg_types[1]);
        bool is_boundary_array = ASRUtils::is_array(arg_types[2]);
        std::string eoshift_fn_name = "_lcompilers_eoshift";
        if (is_shift_array) {
            eoshift_fn_name += "_array_shift";
        }
        if (is_boundary_array) {
            eoshift_fn_name += "_array_boundary";
        }
        if (shifting_dim != 1) {
            eoshift_fn_name += "_dim" + std::to_string(shifting_dim);
        }
        declare_basic_variables(eoshift_fn_name);
        // The derived type of the elements of `array`, `boundary` and `result`
        ASR::symbol_t* struct_decl = ASR::is_a<ASR::StructType_t>(
                *ASRUtils::extract_type(arg_types[0]))
            ? ASRUtils::get_struct_sym_from_struct_expr(m_args[0].m_value)
            : nullptr;
        args.push_back(al, b.Variable(fn_symtab, "array",
            duplicate_type_with_empty_dims(al, arg_types[0]),
            ASR::intentType::In, struct_decl));
        ASR::ttype_t* shift_type = is_shift_array
            ? duplicate_type_with_empty_dims(al, arg_types[1])
            : ASRUtils::type_get_past_allocatable_pointer(arg_types[1]);
        fill_func_arg("shift", shift_type);
        ASR::ttype_t* boundary_type = is_boundary_array
            ? duplicate_type_with_empty_dims(al, arg_types[2])
            : ArrIntrinsic::assumed_length_if_not_constant(al,
                ASRUtils::type_get_past_allocatable_pointer(arg_types[2]));
        args.push_back(al, b.Variable(fn_symtab, "boundary", boundary_type,
            ASR::intentType::In, struct_decl));
        if (is_dim_runtime) {
            fill_func_arg("dim", ASRUtils::type_get_past_allocatable_pointer(arg_types[3]));
        }
        ASR::ttype_t* return_type_ = return_type;
        if( !ASRUtils::is_fixed_size_array(return_type) ) {
            int n_dims = ASRUtils::extract_n_dims_from_ttype(return_type_);
            if (n_dims < 1) n_dims = 1;
            Vec<ASR::dimension_t> empty_dims;
            empty_dims.reserve(al, n_dims);
            for( int idim = 0; idim < n_dims; idim++ ) {
                ASR::dimension_t empty_dim;
                empty_dim.loc = loc;
                empty_dim.m_start = nullptr;
                empty_dim.m_length = nullptr;
                empty_dims.push_back(al, empty_dim);
            }
            // Not allocatable, so `result` is indexed from 1 like `array`
            return_type_ = ASRUtils::make_Array_t_util(al, loc,
                ASRUtils::extract_type(return_type_), empty_dims.p, empty_dims.size());
        }
        return_type_ = ArrIntrinsic::result_dummy_type(al, return_type_);
        ASR::expr_t *result = b.Variable(fn_symtab, "result", return_type_,
            ASR::intentType::Out, struct_decl);
        args.push_back(al, result);
        int shift_kind = ASRUtils::extract_kind_from_ttype_t(shift_type);
        int cmp_kind = std::max(shift_kind, index_kind);
        ASR::ttype_t* idx_type = b.int_type(index_kind);
        ASR::ttype_t* cmp_type = b.int_type(cmp_kind);
        ASR::expr_t *i = declare("i", idx_type, Local);
        ASR::expr_t *j = declare("j", idx_type, Local);
        ASR::expr_t *clamped = declare("clamped", idx_type, Local);
        ASR::expr_t *extent = declare("extent", idx_type, Local);
        ASR::expr_t *shift_val = declare("shift_val", cmp_type, Local);
        ASR::expr_t *boundary = args[2];

        int n_dims = extract_n_dims_from_ttype(return_type);
        std::vector<ASR::expr_t*> do_loop_variables;
        for (int idx = 0; idx < n_dims - 1; idx++) {
            ASR::expr_t* var = declare("i_" + std::to_string(idx), idx_type, Local);
            do_loop_variables.push_back(var);
        }

        auto to_cmp_int = [&](ASR::expr_t* e, int src_kind) -> ASR::expr_t* {
            return src_kind == cmp_kind ? e : b.i2i_t(e, cmp_type);
        };
        auto to_idx_int = [&](ASR::expr_t* e) -> ASR::expr_t* {
            return cmp_kind == index_kind ? e : b.i2i_t(e, idx_type);
        };

        // The statements that shift `array` along dimension `sdim`.
        auto shift_along = [&](int sdim) -> std::vector<ASR::stmt_t*> {
            int rank = n_dims;
            auto make_res_vars = [&]() -> std::vector<ASR::expr_t*> {
                std::vector<ASR::expr_t*> res_vars(rank);
                res_vars[sdim - 1] = i;
                int kk = 0;
                for (int idim = 0; idim < rank; idim++) {
                    if (idim == sdim - 1) continue;
                    res_vars[idim] = b.Add(do_loop_variables[kk], b.Sub(
                        b.GetLBound(result, idim + 1, index_kind),
                        b.GetLBound(args[0], idim + 1, index_kind)));
                    kk++;
                }
                return res_vars;
            };
            auto make_array_vars = [&]() -> std::vector<ASR::expr_t*> {
                std::vector<ASR::expr_t*> array_vars(rank);
                array_vars[sdim - 1] = j;
                int kk = 0;
                for (int idim = 0; idim < rank; idim++) {
                    if (idim == sdim - 1) continue;
                    array_vars[idim] = do_loop_variables[kk];
                    kk++;
                }
                return array_vars;
            };
            auto make_reduced_vars = [&](ASR::expr_t* arr) -> std::vector<ASR::expr_t*> {
                std::vector<ASR::expr_t*> vars(rank - 1);
                int kk = 0;
                for (int idim = 0; idim < rank; idim++) {
                    if (idim == sdim - 1) continue;
                    vars[kk] = b.Add(do_loop_variables[kk], b.Sub(
                        b.GetLBound(arr, kk + 1, index_kind),
                        b.GetLBound(args[0], idim + 1, index_kind)));
                    kk++;
                }
                return vars;
            };
            auto make_copy_element = [&]() -> ASR::stmt_t* {
                return b.Assignment(
                    b.ArrayItem_01(result, make_res_vars()),
                    b.ArrayItem_01(args[0], make_array_vars()));
            };
            auto make_fill_element = [&]() -> ASR::stmt_t* {
                ASR::expr_t* boundary_elem = is_boundary_array
                    ? b.ArrayItem_01(boundary, make_reduced_vars(boundary))
                    : boundary;
                return b.Assignment(
                    b.ArrayItem_01(result, make_res_vars()), boundary_elem);
            };
            auto arr_lb = [&]() { return b.GetLBound(args[0], sdim, index_kind); };
            auto arr_ub = [&]() { return b.GetUBound(args[0], sdim, index_kind); };
            auto res_lb = [&]() { return b.GetLBound(result, sdim, index_kind); };
            auto res_ub = [&]() { return b.GetUBound(result, sdim, index_kind); };

            ASR::expr_t* shift_elem = is_shift_array
                ? b.ArrayItem_01(args[1], make_reduced_vars(args[1]))
                : args[1];

            std::vector<ASR::stmt_t*> inner_body;
            inner_body.push_back(b.Assignment(extent,
                b.ArraySize(args[0], b.i_idx(sdim, index_kind), idx_type)));
            inner_body.push_back(b.Assignment(shift_val,
                to_cmp_int(shift_elem, shift_kind)));
            inner_body.push_back(b.If(b.GtE(shift_val, b.i_idx(0, cmp_kind)), {
                b.If(b.Gt(shift_val, to_cmp_int(extent, index_kind)), {
                    b.Assignment(clamped, extent)
                }, {
                    b.Assignment(clamped, to_idx_int(shift_val))
                }),
                b.Assignment(i, res_lb()),
                b.DoLoop(j, b.Add(arr_lb(), clamped), arr_ub(), {
                    make_copy_element(),
                    b.Assignment(i, b.Add(i, b.i_idx(1, index_kind)))
                }, nullptr),
                b.DoLoop(i, b.Add(b.Sub(res_ub(), clamped), b.i_idx(1, index_kind)),
                    res_ub(), {
                        make_fill_element()
                    }, nullptr)
            }, {
                b.If(b.Lt(shift_val, b.Sub(b.i_idx(0, cmp_kind),
                        to_cmp_int(extent, index_kind))), {
                    b.Assignment(clamped, extent)
                }, {
                    b.Assignment(clamped, to_idx_int(b.Sub(b.i_idx(0, cmp_kind), shift_val)))
                }),
                b.DoLoop(i, res_lb(),
                    b.Sub(b.Add(res_lb(), clamped), b.i_idx(1, index_kind)), {
                        make_fill_element()
                    }, nullptr),
                b.Assignment(i, b.Add(res_lb(), clamped)),
                b.DoLoop(j, arr_lb(), b.Sub(arr_ub(), clamped), {
                    make_copy_element(),
                    b.Assignment(i, b.Add(i, b.i_idx(1, index_kind)))
                }, nullptr)
            }));
            if (do_loop_variables.empty()) {
                return inner_body;
            }
            return {build_eoshift_array_shift_loop(al, loc,
                do_loop_variables, inner_body, args[0], sdim, index_kind, 0)};
        };
        for (ASR::stmt_t* stmt : Cshift::shift_along_dim(b, shift_along,
                is_dim_runtime ? args[3] : nullptr, n_dims, shifting_dim)) {
            body.push_back(al, stmt);
        }
        body.push_back(al, b.Return());
        ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, fn_sym);
        Vec<ASR::call_arg_t> new_args; new_args.reserve(al, 4);
        new_args.push_back(al, m_args[0]);
        new_args.push_back(al, m_args[1]);
        new_args.push_back(al, m_args[2]);
        if (is_dim_runtime) {
            new_args.push_back(al, m_args[3]);
        }
        return b.Call(fn_sym, new_args, return_type, nullptr);
    }

} // namespace Eoshift


namespace IanyIall {

    static inline ASR::asr_t* create_IanyIall(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag,
            ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
        ASR::ttype_t* array_type = expr_type(args[0]);
        if (!is_integer(*array_type)) {
            std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(
                static_cast<int64_t>(intrinsic_func_id));
            diag.add(diag::Diagnostic("Input to `" + intrinsic_func_name +
                "` is expected to be an integer, but got " +
                type_to_str_fortran_expr(array_type, args[0]),
                diag::Level::Error,
                diag::Stage::Semantic,
                {diag::Label("must be of integer type", { args[0]->base.loc })}));
            return nullptr;
        }
        return ArrIntrinsic::create_ArrIntrinsic(al, loc, args, diag, intrinsic_func_id);
    }

} // namespace IanyIall

namespace Iany {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x,
            diag::Diagnostics& diagnostics) {
        ArrIntrinsic::verify_args(x, diagnostics, IntrinsicArrayFunctions::Iany,
            &ArrIntrinsic::verify_array_int_real_cmplx);
    }

    static inline ASR::expr_t *eval_Iany(Allocator & al,
        const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& diag) {
        return ArrIntrinsic::eval_ArrIntrinsic(al, loc, t, args, diag,
            IntrinsicArrayFunctions::Iany);
    }

    static inline ASR::asr_t* create_Iany(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        return IanyIall::create_IanyIall(al, loc, args, diag,
            IntrinsicArrayFunctions::Iany);
    }

    static inline ASR::expr_t* instantiate_Iany(Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args,
            int64_t overload_id, int index_kind) {
        return ArrIntrinsic::instantiate_ArrIntrinsic(al, loc, scope, arg_types,
            return_type, new_args, overload_id, index_kind, IntrinsicArrayFunctions::Iany,
            &get_constant_zero_with_given_type, &ASRBuilder::Or);
    }

} // namespace Iany

namespace Iall {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x,
            diag::Diagnostics& diagnostics) {
        ArrIntrinsic::verify_args(x, diagnostics, IntrinsicArrayFunctions::Iall,
            &ArrIntrinsic::verify_array_int_real_cmplx);
    }

    static inline ASR::expr_t *eval_Iall(Allocator & al,
        const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& diag) {
        return ArrIntrinsic::eval_ArrIntrinsic(al, loc, t, args, diag,
            IntrinsicArrayFunctions::Iall);
    }

    static inline ASR::asr_t* create_Iall(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        return IanyIall::create_IanyIall(al, loc, args, diag,
            IntrinsicArrayFunctions::Iall);
    }

    // The identity of the bitwise AND reduction: an integer with all bits set
    static inline ASR::expr_t* get_all_bits_set_with_given_type(Allocator& al,
            ASR::ttype_t* asr_type) {
        asr_type = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(asr_type));
        return ASRUtils::make_IntegerConstant_util(al, asr_type->base.loc,
            -1, asr_type);
    }

    static inline ASR::expr_t* instantiate_Iall(Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args,
            int64_t overload_id, int index_kind) {
        return ArrIntrinsic::instantiate_ArrIntrinsic(al, loc, scope, arg_types,
            return_type, new_args, overload_id, index_kind, IntrinsicArrayFunctions::Iall,
            &get_all_bits_set_with_given_type, &ASRBuilder::And);
    }

} // namespace Iall

namespace AnyAll {

    static inline void verify_array(ASR::expr_t* array, ASR::ttype_t* return_type,
        const Location& loc, diag::Diagnostics& diagnostics, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
        std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
        ASR::ttype_t* array_type = ASRUtils::expr_type(array);
        ASRUtils::require_impl(ASRUtils::is_logical(*array_type) && ASRUtils::extract_n_dims_from_ttype(array_type) > 0,
            "`mask` argument of `" + intrinsic_func_name + "` intrinsic must be a logical array, found: " + ASRUtils::get_type_code(array_type),
            loc, diagnostics);

        ASRUtils::require_impl(ASRUtils::is_logical(*return_type) && ASRUtils::extract_n_dims_from_ttype(return_type) == 0,
            "`" + intrinsic_func_name + "` intrinsic must return a scalar logical output", loc, diagnostics);
    }

    static inline void verify_array_dim(ASR::expr_t* array, ASR::expr_t* dim,
        ASR::ttype_t* return_type, const Location& loc, diag::Diagnostics& diagnostics, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
        std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
        ASR::ttype_t* array_type = ASRUtils::expr_type(array);
        ASRUtils::require_impl(ASRUtils::is_logical(*ASRUtils::type_get_past_pointer(array_type)) && ASRUtils::extract_n_dims_from_ttype(array_type) > 0,
            "`mask` argument of `" + intrinsic_func_name + "` intrinsic must be a logical array, found: " + ASRUtils::get_type_code(array_type),
            loc, diagnostics);

        ASRUtils::require_impl(ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_pointer(ASRUtils::expr_type(dim))),
            "`dim` argument of `" + intrinsic_func_name + "` intrinsic must be an integer", loc, diagnostics);

        ASRUtils::require_impl(ASRUtils::is_logical(*return_type) && ASRUtils::extract_n_dims_from_ttype(array_type) == ASRUtils::extract_n_dims_from_ttype(return_type) + 1,
            "`" + intrinsic_func_name + "` intrinsic must return a logical output with dimension "
            "only 1 less than that of input array", loc, diagnostics);
    }

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x, diag::Diagnostics& diagnostics, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id) {
        std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
        ASRUtils::require_impl(x.m_args[0] != nullptr, "`mask` argument to `" + intrinsic_func_name + "` intrinsic cannot be nullptr",
            x.base.base.loc, diagnostics);
        switch( x.m_overload_id ) {
            case 0: {
                verify_array(x.m_args[0], x.m_type, x.base.base.loc, diagnostics, intrinsic_func_id);
                break;
            }
            case 1: {
                ASRUtils::require_impl(x.n_args == 2 && x.m_args[1] != nullptr,
                    "`dim` argument to `" + intrinsic_func_name + "` intrinsic cannot be nullptr",
                    x.base.base.loc, diagnostics);
                verify_array_dim(x.m_args[0], x.m_args[1], x.m_type, x.base.base.loc, diagnostics, intrinsic_func_id);
                break;
            }
            default: {
                require_impl(false, "Unrecognised overload id in `" + intrinsic_func_name + "` intrinsic",
                            x.base.base.loc, diagnostics);
            }
        }
    }

    static inline ASR::expr_t *eval_AnyAll(Allocator & al,
        const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
        bool init_logical_val, std::function<bool(bool,bool)> logical_operation) {
        return ArrIntrinsic::eval_mask_reduction(al, loc, t, args,
            [&](const std::vector<bool> &mask, ASR::ttype_t *type) {
                bool result = init_logical_val;
                for (bool m: mask) {
                    result = logical_operation(result, m);
                }
                return ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc,
                    result, type));
            });
    }

    static inline ASR::asr_t* create_AnyAll(Allocator& al, const Location& loc,
        Vec<ASR::expr_t*>& args, diag::Diagnostics& diag, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id,
        bool init_logical_val, std::function<bool(bool,bool)> logical_operation) {
        std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
        int64_t overload_id = 0;
        Vec<ASR::expr_t*> any_all_args; any_all_args.reserve(al, 2);

        ASR::expr_t* mask = args[0];
        ASR::expr_t* dim = nullptr;
        if( args.size() == 2 ) {
            dim = args[1];
        }
        if( ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(mask)) == 0 ) {
            append_error(diag, "`mask` argument of `" + intrinsic_func_name + "` intrinsic must be a logical array",
                mask->base.loc);
            return nullptr;
        }

        if (!ArrIntrinsic::check_mask_dim(
                mask,
                dim,
                intrinsic_func_id == ASRUtils::IntrinsicArrayFunctions::Any ? "any" : "all",
                diag)) {
            return nullptr;
        }

        ASR::expr_t *value = nullptr;
        Vec<ASR::expr_t*> arg_values; arg_values.reserve(al, 2);
        arg_values.push_back(al, ASRUtils::expr_value(mask));
        if( dim ) arg_values.push_back(al,  ASRUtils::expr_value(dim));

        int mask_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(mask));
        ASR::ttype_t* mask_logical = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, mask_kind));
        ASR::ttype_t* logical_return_type = mask_logical;
        if( dim ) {
            overload_id = 1;
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(mask));
            Vec<ASR::dimension_t> dims; dims.reserve(al, (int) n_dims - 1);
            for( int i = 0; i < (int) n_dims - 1; i++ ) {
                ASR::dimension_t d;
                d.loc = mask->base.loc;
                d.m_length = nullptr;
                d.m_start = nullptr;
                dims.push_back(al, d);
            }
            if( dims.size() > 0 ) {
                logical_return_type = ASRUtils::make_Array_t_util(al, loc,
                    mask_logical, dims.p, dims.size());
            }
        }

        value = eval_AnyAll(al, loc, logical_return_type, arg_values, init_logical_val, logical_operation);
        if (value && ASRUtils::is_array(logical_return_type)) {
            // The folded value has the extents of the result, which are
            // deferred in `logical_return_type`
            logical_return_type = ASRUtils::duplicate_type(al, ASRUtils::expr_type(value));
        }
        any_all_args.push_back(al, mask);
        if( dim ) any_all_args.push_back(al, dim);

        return ASRUtils::make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(intrinsic_func_id),
            any_all_args.p, any_all_args.n, overload_id, logical_return_type, value);
    }

    static inline void generate_body_for_scalar_output(Allocator& al, const Location& loc,
        ASR::expr_t* array, ASR::expr_t* return_var, SymbolTable* fn_scope,
        Vec<ASR::stmt_t*>& fn_body, ASR::expr_t* init_logical_val, elemental_operation_func elemental_operation) {
        ASRBuilder builder(al, loc);
        Vec<ASR::expr_t*> idx_vars;
        Vec<ASR::stmt_t*> doloop_body;

        builder.generate_reduction_intrinsic_stmts_for_scalar_output(loc,
            array, fn_scope, fn_body, idx_vars, doloop_body,
            [=, &al, &fn_body, &builder] () {
                ASR::stmt_t* return_var_init = builder.Assignment(return_var, init_logical_val);
                fn_body.push_back(al, return_var_init);
            },
            [=, &al, &idx_vars, &doloop_body, &builder] () {
                ASR::expr_t* array_ref = PassUtils::create_array_ref(array, idx_vars, al);
                ASR::expr_t* logical_op = (builder.*elemental_operation)(return_var, array_ref);
                ASR::stmt_t* loop_invariant = builder.Assignment(return_var, logical_op);
                doloop_body.push_back(al, loop_invariant);
            }
        );
    }

    static inline void generate_body_for_array_output(Allocator& al, const Location& loc,
        ASR::expr_t* array, ASR::expr_t* dim, ASR::expr_t* result,
        SymbolTable* fn_scope, Vec<ASR::stmt_t*>& fn_body,
        ASR::expr_t* init_logical_val, elemental_operation_func elemental_operation) {
        ASRBuilder builder(al, loc);
        Vec<ASR::expr_t*> idx_vars, target_idx_vars;
        Vec<ASR::stmt_t*> doloop_body;
        builder.generate_reduction_intrinsic_stmts_for_array_output(
            loc, array, dim, fn_scope, fn_body,
            idx_vars, target_idx_vars, doloop_body,
            [=, &al, &fn_body, &builder] {
                ASR::stmt_t* result_init = builder.Assignment(result, init_logical_val);
                fn_body.push_back(al, result_init);
            },
            [=, &al, &idx_vars, &target_idx_vars, &doloop_body, &result, &builder] () {
                ASR::expr_t* result_ref = PassUtils::create_array_ref(result, target_idx_vars, al);
                ASR::expr_t* array_ref = PassUtils::create_array_ref(array, idx_vars, al);
                 ASR::expr_t* logical_op = (builder.*elemental_operation)(result_ref, array_ref);
                ASR::stmt_t* loop_invariant = builder.Assignment(result_ref, logical_op);
                doloop_body.push_back(al, loop_invariant);
            }
        );
    }

    static inline ASR::expr_t* instantiate_AnyAll(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *logical_return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t overload_id, ASRUtils::IntrinsicArrayFunctions intrinsic_func_id,
        ASR::expr_t* initial_value, elemental_operation_func elemental_operation) {
        std::string intrinsic_func_name = "_lcompilers_" + ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(intrinsic_func_id));
        ASRBuilder builder(al, loc);
        ASRBuilder& b = builder;
        ASR::ttype_t* arg_type = arg_types[0];
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
        int rank = ASRUtils::extract_n_dims_from_ttype(arg_type);
        std::string new_name = intrinsic_func_name + "_" + std::to_string(kind) +
                                "_" + std::to_string(rank) +
                                "_" + std::to_string(overload_id);
        // Check if Function is already defined.
        {
            std::string new_func_name = new_name;
            int i = 1;
            while (scope->get_symbol(new_func_name) != nullptr) {
                ASR::symbol_t *s = scope->get_symbol(new_func_name);
                ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
                int orig_array_rank = ASRUtils::extract_n_dims_from_ttype(
                                        ASRUtils::expr_type(f->m_args[0]));
                bool same_allocatable_type = (ASRUtils::is_allocatable(arg_type) ==
                                        ASRUtils::is_allocatable(ASRUtils::expr_type(f->m_args[0])));
                bool same_pointer_type = (ASRUtils::is_pointer(arg_type) ==
                                        ASRUtils::is_pointer(ASRUtils::expr_type(f->m_args[0])));
                bool same_dim_kind = overload_id != 1 ||
                    ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(f->m_args[1])) ==
                    ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(new_args[1].m_value));
                if (same_allocatable_type && same_pointer_type && same_dim_kind && ASRUtils::types_equal(ASRUtils::expr_type(f->m_args[0]),
                        ASRUtils::expr_type(new_args[0].m_value), f->m_args[0], new_args[0].m_value, true) && orig_array_rank == rank) {
                    return builder.Call(s, new_args, logical_return_type, nullptr);
                } else {
                    new_func_name += std::to_string(i);
                    i++;
                }
            }
        }

        new_name = scope->get_unique_name(new_name, false);
        SymbolTable *fn_symtab = al.make_new<SymbolTable>(scope);

        Vec<ASR::expr_t*> args;
        int result_dims = 0;
        {
            args.reserve(al, 1);
            ASR::ttype_t* mask_type = ASRUtils::duplicate_type_with_empty_dims(al, arg_type);
            fill_func_arg("mask", mask_type);
            if( overload_id == 1 ) {
                ASR::ttype_t* dim_type = ASRUtils::expr_type(new_args[1].m_value);
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Integer_t>(*dim_type));
                [[maybe_unused]] int kind = ASRUtils::extract_kind_from_ttype_t(dim_type);
                LCOMPILERS_ASSERT(kind == 1 || kind == 2 || kind == 4 || kind == 8 || kind == 16);
                fill_func_arg("dim", dim_type);

                Vec<ASR::dimension_t> dims;
                size_t n_dims = ASRUtils::extract_n_dims_from_ttype(arg_type);
                dims.reserve(al, (int) n_dims - 1);
                for( int i = 0; i < (int) n_dims - 1; i++ ) {
                    ASR::dimension_t dim;
                    dim.loc = new_args[0].m_value->base.loc;
                    dim.m_length = nullptr;
                    dim.m_start = nullptr;
                    dims.push_back(al, dim);
                }
                result_dims = checked_integer_cast<int>(dims.size());
                if( result_dims > 0 ) {
                    ASR::ttype_t* result_type = ASRUtils::make_Array_t_util(al, loc,
                        ASRUtils::extract_type(logical_return_type), dims.p, dims.size());
                    fill_func_arg_sub("result", result_type, Out);
                }
            }
        }

        ASR::expr_t* return_var = nullptr;
        if( result_dims == 0 ) {
            return_var = declare(new_name, logical_return_type, ReturnVar);
        }

        Vec<ASR::stmt_t*> body;
        body.reserve(al, 1);
        if( overload_id == 0 || return_var ) {
            generate_body_for_scalar_output(al, loc, args[0], return_var, fn_symtab, body,
            initial_value, elemental_operation);
        } else if( overload_id == 1 ) {
            generate_body_for_array_output(al, loc, args[0], args[1], args[2], fn_symtab, body,
            initial_value, elemental_operation);
        } else {
            LCOMPILERS_ASSERT(false);
        }

        Vec<char *> dep;
        dep.reserve(al, 1);

        ASR::symbol_t *new_symbol = nullptr;
        if( return_var ) {
            new_symbol = make_ASR_Function_t(new_name, fn_symtab, dep, args,
                body, return_var, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        } else {
            new_symbol = make_Function_Without_ReturnVar_t(
                new_name, fn_symtab, dep, args,
                body, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        }
        scope->add_symbol(new_name, new_symbol);
        return builder.Call(new_symbol, new_args, logical_return_type, nullptr);
    }

} // namespace AnyAll

namespace Any {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x, diag::Diagnostics& diagnostics) {
        AnyAll::verify_args(x, diagnostics, ASRUtils::IntrinsicArrayFunctions::Any);
    }

    static inline ASR::expr_t *eval_Any(Allocator & al,
        const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& /*diag*/) {
        return AnyAll::eval_AnyAll(al, loc, t, args, false, std::logical_or<bool>());
    }

    static inline ASR::asr_t* create_Any(Allocator& al, const Location& loc,
        Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        return AnyAll::create_AnyAll(al, loc, args, diag, ASRUtils::IntrinsicArrayFunctions::Any, false, std::logical_or<bool>());
    }

    static inline ASR::expr_t* instantiate_Any(Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args,
            int64_t overload_id, int /*index_kind*/) {
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        return AnyAll::instantiate_AnyAll(al, loc, scope, arg_types, return_type,
        new_args, overload_id, ASRUtils::IntrinsicArrayFunctions::Any,
        make_ConstantWithKind(make_LogicalConstant_t, make_Logical_t, false, kind, loc), &ASRBuilder::Or);
    }

} // namespace Any

namespace All {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x, diag::Diagnostics& diagnostics) {
        AnyAll::verify_args(x, diagnostics, ASRUtils::IntrinsicArrayFunctions::All);
    }

    static inline ASR::expr_t *eval_All(Allocator & al,
        const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& /*diag*/) {
        return AnyAll::eval_AnyAll(al, loc, t, args, true, std::logical_and<bool>());
    }

    static inline ASR::asr_t* create_All(Allocator& al, const Location& loc,
        Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        return AnyAll::create_AnyAll(al, loc, args, diag, ASRUtils::IntrinsicArrayFunctions::All, true, std::logical_and<bool>());
    }

    static inline ASR::expr_t* instantiate_All(Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args,
            int64_t overload_id, int /*index_kind*/) {
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        return AnyAll::instantiate_AnyAll(al, loc, scope, arg_types, return_type,
        new_args, overload_id, ASRUtils::IntrinsicArrayFunctions::All,
        make_ConstantWithKind(make_LogicalConstant_t, make_Logical_t, true, kind, loc), &ASRBuilder::And);
    }

} // namespace All

namespace Sum {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x,
            diag::Diagnostics& diagnostics) {
        ArrIntrinsic::verify_args(x, diagnostics, IntrinsicArrayFunctions::Sum,
            &ArrIntrinsic::verify_array_int_real_cmplx);
    }

    static inline ASR::expr_t *eval_Sum(Allocator & al,
        const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& diag) {
        return ArrIntrinsic::eval_ArrIntrinsic(al, loc, t, args, diag,
            IntrinsicArrayFunctions::Sum);
    }

    static inline ASR::asr_t* create_Sum(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::ttype_t* array_type = expr_type(args[0]);
        if (!is_integer(*array_type) && !is_real(*array_type) && !is_complex(*array_type)) {
            diag.add(diag::Diagnostic("Input to `Sum` is expected to be numeric, but got " +
                type_to_str_fortran_expr(array_type, args[0]),
                diag::Level::Error,
                diag::Stage::Semantic,
                {diag::Label("must be integer, real or complex type", { args[0]->base.loc })}));
            return nullptr;
        }
        return ArrIntrinsic::create_ArrIntrinsic(al, loc, args, diag,
            IntrinsicArrayFunctions::Sum);
    }

    static inline ASR::expr_t* instantiate_Sum(Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args,
            int64_t overload_id, int index_kind) {
        return ArrIntrinsic::instantiate_ArrIntrinsic(al, loc, scope, arg_types,
            return_type, new_args, overload_id, index_kind, IntrinsicArrayFunctions::Sum,
            &get_constant_zero_with_given_type, &ASRBuilder::Add);
    }

} // namespace Sum

namespace Reduce {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x,
            diag::Diagnostics& diagnostics) {
        std::string intrinsic_func_name = "reduce";
        ASRUtils::require_impl(x.n_args >= 2,
            "`" + intrinsic_func_name + "` intrinsic must accept at least two arguments",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[0] != nullptr,
            "`array` argument to `" + intrinsic_func_name + "` cannot be nullptr",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_args[1] != nullptr,
            "`operation` argument to `" + intrinsic_func_name + "` cannot be nullptr",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(ASRUtils::is_array(ASRUtils::expr_type(x.m_args[0])),
            "first argument of `" + intrinsic_func_name + "` must be an array",
            x.base.base.loc, diagnostics);
        const int64_t id_array = 0, id_array_dim = 1, id_array_mask = 2, id_array_dim_mask = 3;
        switch( x.m_overload_id ) {
            case id_array: {
                ArrIntrinsic::verify_reduce_array(x.m_args[0], x.m_type, x.base.base.loc, diagnostics,
                    IntrinsicArrayFunctions::Reduce);
                break;
            }
            case id_array_mask: {
                ASRUtils::require_impl((x.n_args == 3 || x.n_args == 4) && x.m_args[2] != nullptr,
                    "`mask` argument cannot be nullptr", x.base.base.loc, diagnostics);
                if (x.n_args == 4) {
                    ASRUtils::require_impl(x.m_args[3] != nullptr &&
                        ASRUtils::is_logical(*ASRUtils::expr_type(x.m_args[3])) &&
                        !ASRUtils::is_array(ASRUtils::expr_type(x.m_args[3])),
                        "`mask` presence guard must be a scalar logical", x.base.base.loc, diagnostics);
                }
                ArrIntrinsic::verify_reduce_array(x.m_args[0], x.m_type, x.base.base.loc, diagnostics,
                    IntrinsicArrayFunctions::Reduce);
                break;
            }
            case id_array_dim: {
                ASRUtils::require_impl(x.n_args == 3 && x.m_args[2] != nullptr,
                    "`dim` argument to `reduce` cannot be nullptr",
                    x.base.base.loc, diagnostics);
                ArrIntrinsic::verify_reduce_array_dim(x.m_args[0], x.m_args[2], x.m_type, x.base.base.loc, diagnostics,
                    IntrinsicArrayFunctions::Reduce);
                break;
            }
            case id_array_dim_mask: {
                ASRUtils::require_impl((x.n_args == 4 || x.n_args == 5) && x.m_args[3] != nullptr,
                    "`mask` argument cannot be nullptr", x.base.base.loc, diagnostics);
                ASRUtils::require_impl(x.n_args >= 3 && x.m_args[2] != nullptr,
                    "`dim` argument to `reduce` cannot be nullptr",
                    x.base.base.loc, diagnostics);
                if (x.n_args == 5) {
                    ASRUtils::require_impl(x.m_args[4] != nullptr &&
                        ASRUtils::is_logical(*ASRUtils::expr_type(x.m_args[4])) &&
                        !ASRUtils::is_array(ASRUtils::expr_type(x.m_args[4])),
                        "`mask` presence guard must be a scalar logical", x.base.base.loc, diagnostics);
                }
                ArrIntrinsic::verify_reduce_array_dim(x.m_args[0], x.m_args[2], x.m_type, x.base.base.loc, diagnostics,
                    IntrinsicArrayFunctions::Reduce);
                break;
            }
            default: {
                require_impl(false, "Unrecognised overload id in " + intrinsic_func_name + " intrinsic",
                             x.base.base.loc, diagnostics);
            }
        }
        if( x.m_overload_id == id_array_mask || x.m_overload_id == id_array_dim_mask ) {
            ASR::expr_t* mask = nullptr;
            if( x.m_overload_id == id_array_mask ) {
                mask = x.m_args[2];
            } else if( x.m_overload_id == id_array_dim_mask ) {
                mask = x.m_args[3];
            }
            ASR::dimension_t *array_dims, *mask_dims;
            ASR::ttype_t* array_type = ASRUtils::expr_type(x.m_args[0]);
            ASR::ttype_t* mask_type = ASRUtils::expr_type(mask);
            size_t array_n_dims = ASRUtils::extract_dimensions_from_ttype(array_type, array_dims);
            size_t mask_n_dims = ASRUtils::extract_dimensions_from_ttype(mask_type, mask_dims);
            if (mask_n_dims != 0) {
                ASRUtils::require_impl(ASRUtils::dimensions_compatible(array_dims, array_n_dims, mask_dims, mask_n_dims),
                    "The dimensions of `array` and `mask` arguments of `" + intrinsic_func_name + "` intrinsic must be same",
                    x.base.base.loc, diagnostics);
            }
        }
    }

    static inline ASR::expr_t *eval_Reduce(Allocator & al,
        const Location & loc, ASR::ttype_t *, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& /*diag*/) {
        (void)al; (void)loc; (void)args;
        return nullptr;
    }

    static inline ASR::asr_t* create_Reduce(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        std::string intrinsic_func_name = "reduce";
        int64_t id_array = 0, id_array_dim = 1, id_array_mask = 2, id_array_dim_mask = 3;
        int64_t overload_id = id_array;

        if (args.size() < 2) {
            append_error(diag, "`" + intrinsic_func_name + "` intrinsic must have at least two arguments", loc);
            return nullptr;
        }
        ASR::expr_t* array = args[0];
        ASR::expr_t* operation = args[1];
        ASR::expr_t *dim = nullptr;
        ASR::expr_t *mask = nullptr;
        ASR::ttype_t* array_type = ASRUtils::expr_type(array);
        if (!is_array(array_type)){
            append_error(diag, "Argument to intrinsic `" + intrinsic_func_name + "` is expected to be an array, found: " + type_to_str_fortran_expr(array_type, array), loc);
            return nullptr;
        }
        {
            ASR::ttype_t* elem = ArrIntrinsic::reduce_array_element_base_type(array_type);
            if (!is_integer(*elem) && !is_real(*elem) && !is_complex(*elem) &&
                    !ASR::is_a<ASR::StructType_t>(*elem)) {
                diag.add(diag::Diagnostic("Input to `reduce` is expected to be numeric or derived type, but got " +
                    type_to_str_fortran_expr(array_type, array),
                    diag::Level::Error,
                    diag::Stage::Semantic,
                    {diag::Label("must be integer, real, complex, or derived type", { array->base.loc })}));
                return nullptr;
            }
        }
        if (args.size() > 2 && args[2]) {
            if (is_integer(*ASRUtils::expr_type(args[2]))) {
                dim = args[2];
                if ( ASRUtils::is_value_constant(dim) ) {
                    int64_t dim_val = extract_dim_value_int(dim);
                    int n_dims = ASRUtils::extract_n_dims_from_ttype(array_type);
                    if (dim_val <= 0 || dim_val > n_dims) {
                        diag.add(diag::Diagnostic("`dim` argument of the `" + intrinsic_func_name + "` intrinsic is out of bounds",
                        diag::Level::Error,
                        diag::Stage::Semantic,
                        {diag::Label("Must have 0 < dim <= " + std::to_string(n_dims) + " for array of rank " + std::to_string(n_dims), { args[2]->base.loc })}));
                        return nullptr;
                    }
                }
                if (args.size() > 3 && args[3] && is_logical(*ASRUtils::expr_type(args[3]))) {
                    mask = args[3];
                    if (!ASRUtils::is_value_constant(mask) && ASRUtils::is_array(ASRUtils::expr_type(mask))) {
                        if (!ArrIntrinsic::is_same_shape(array, mask, intrinsic_func_name, diag, {args[0]->base.loc, args[3]->base.loc})) {
                            return nullptr;
                        }
                    }
                } else if (args.size() > 3 && args[3]) {
                    append_error(diag, "`mask` argument to `" + intrinsic_func_name + "` must be a scalar or array of logical type",
                        args[3]->base.loc);
                    return nullptr;
                }
            } else if (is_logical(*ASRUtils::expr_type(args[2]))) {
                if (args.size() > 3 && args[3]) {
                    append_error(diag, "unexpected extra argument after `mask` in `" + intrinsic_func_name + "`",
                        args[3]->base.loc);
                    return nullptr;
                }
                mask = args[2];
                if (!ASRUtils::is_value_constant(mask) && ASRUtils::is_array(ASRUtils::expr_type(mask))) {
                    if (!ArrIntrinsic::is_same_shape(array, mask, intrinsic_func_name, diag, {args[0]->base.loc, args[2]->base.loc})) {
                        return nullptr;
                    }
                }
            } else {
                append_error(diag, "Third argument of `" + intrinsic_func_name + "` must be INTEGER (`dim`) or LOGICAL (`mask`)",
                    args[2]->base.loc);
                return nullptr;
            }
        }
        if (dim) {
            size_t dim_rank = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(dim));
            if( dim_rank != 0 || !is_integer(*ASRUtils::expr_type(dim))) {
                append_error(diag, "`dim` argument to `" + intrinsic_func_name + "` must be a scalar and of integer type",
                    dim->base.loc);
                return nullptr;
            }
            overload_id = id_array_dim;
        }
        ASR::expr_t* mask_present = nullptr;
        if (mask) {
            if(!is_logical(*ASRUtils::expr_type(mask))) {
                append_error(diag, "`mask` argument to `" + intrinsic_func_name + "` must be a scalar or array of logical type",
                    mask->base.loc);
                return nullptr;
            }
            if (!ASRUtils::is_array(ASRUtils::expr_type(mask))) {
                mask = ArrIntrinsic::scalar_logical_or_default_if_absent(al, mask, true);
                ASR::expr_t* mask_val = ASRUtils::expr_value(mask);
                if (mask_val && ASR::is_a<ASR::LogicalConstant_t>(*mask_val)) {
                    bool mask_bool = ASR::down_cast<ASR::LogicalConstant_t>(mask_val)->m_value;
                    if (mask_bool) {
                        mask = nullptr;
                    }
                }
            } else {
                mask_present = ArrIntrinsic::optional_arg_presence(al, mask);
            }
            if (mask) {
                overload_id = id_array_mask;
            }
        }
        if (dim && mask) {
            overload_id = id_array_dim_mask;
        }

        bool runtime_dim = false;
        if( dim ) {
            ASR::expr_t *dim_value = ASRUtils::expr_value(dim);
            runtime_dim = dim_value == nullptr;
        }

        ASR::ttype_t* return_type = nullptr;
        if( overload_id == id_array || overload_id == id_array_mask ) {
            ASR::ttype_t* type = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(array_type));
            return_type = ASRUtils::duplicate_type_without_dims(al, type, loc);
        } else if( overload_id == id_array_dim || overload_id == id_array_dim_mask ) {
            Vec<ASR::dimension_t> dims;
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(array_type);
            ArrIntrinsic::fill_dimensions_for_ArrIntrinsic(al, (int64_t) n_dims - 1,
                args[0], dim, diag, runtime_dim, dims);
            ASR::ttype_t* base_array_type = ASRUtils::type_get_past_allocatable_pointer(array_type);
            return_type = ASRUtils::duplicate_type(al, base_array_type, &dims, ASR::array_physical_typeType::DescriptorArray, true);
            if ( (int64_t) n_dims == 1 ) {
                return_type = ASRUtils::type_get_past_pointer(
                    ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_array(return_type)));
            }
        }

        Vec<ASR::expr_t*> arr_intrinsic_args;
        arr_intrinsic_args.reserve(al, 5);
        arr_intrinsic_args.push_back(al, array);
        arr_intrinsic_args.push_back(al, operation);
        if( dim ) {
            arr_intrinsic_args.push_back(al, dim);
        }
        if( mask ) {
            arr_intrinsic_args.push_back(al, mask);
            if( mask_present ) {
                arr_intrinsic_args.push_back(al, mask_present);
            }
        }
        return ASRUtils::make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::Reduce),
            arr_intrinsic_args.p, arr_intrinsic_args.n, overload_id, return_type, nullptr);
    }

    // An interface for the procedure `reduce` is given, built from the
    // dummy's own FunctionType so that it stands for any procedure with that
    // interface rather than for one particular procedure.
    static inline ASR::symbol_t* create_operation_interface(Allocator& al,
            const Location& loc, SymbolTable* scope,
            ASR::ttype_t* operation_type, ASR::Function_t* shape) {
        ASR::ttype_t* stripped = ASRUtils::type_get_past_pointer(
            ASRUtils::type_get_past_allocatable(operation_type));
        if (!ASR::is_a<ASR::FunctionType_t>(*stripped)) return nullptr;
        ASR::FunctionType_t* ft = ASR::down_cast<ASR::FunctionType_t>(stripped);
        std::string iface_name = scope->get_unique_name(
            "~reduce_operation_interface");
        SymbolTable* iface_symtab = al.make_new<SymbolTable>(scope);
        Vec<ASR::expr_t*> iface_args;
        iface_args.reserve(al, ft->n_arg_types);
        for (size_t i = 0; i < ft->n_arg_types; i++) {
            std::string arg_name = "arg_" + std::to_string(i);
            // A derived type argument still has to say which type it is;
            // take that from the procedure whose interface this describes.
            ASR::symbol_t* arg_type_decl = nullptr;
            if (shape != nullptr && i < shape->n_args &&
                    ASR::is_a<ASR::Var_t>(*shape->m_args[i])) {
                ASR::symbol_t* shape_arg = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(shape->m_args[i])->m_v);
                if (shape_arg != nullptr &&
                        ASR::is_a<ASR::Variable_t>(*shape_arg)) {
                    arg_type_decl = ASR::down_cast<ASR::Variable_t>(
                        shape_arg)->m_type_declaration;
                }
            }
            ASR::symbol_t* arg = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(al, loc, iface_symtab,
                    s2c(al, arg_name), nullptr, 0, ASRUtils::intent_in,
                    nullptr, nullptr, ASR::storage_typeType::Default,
                    ft->m_arg_types[i], arg_type_decl, ASR::abiType::Source,
                    ASR::accessType::Public, ASR::presenceType::Required,
                    false));
            iface_symtab->add_symbol(arg_name, arg);
            iface_args.push_back(al, ASRUtils::EXPR(
                ASR::make_Var_t(al, loc, arg)));
        }
        ASR::expr_t* iface_return = nullptr;
        if (ft->m_return_var_type != nullptr) {
            std::string ret_name = "result";
            ASR::symbol_t* ret_type_decl = nullptr;
            if (shape != nullptr && shape->m_return_var != nullptr &&
                    ASR::is_a<ASR::Var_t>(*shape->m_return_var)) {
                ASR::symbol_t* shape_ret = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(shape->m_return_var)->m_v);
                if (shape_ret != nullptr &&
                        ASR::is_a<ASR::Variable_t>(*shape_ret)) {
                    ret_type_decl = ASR::down_cast<ASR::Variable_t>(
                        shape_ret)->m_type_declaration;
                }
            }
            ASR::symbol_t* ret = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(al, loc, iface_symtab,
                    s2c(al, ret_name), nullptr, 0,
                    ASRUtils::intent_return_var, nullptr, nullptr,
                    ASR::storage_typeType::Default, ft->m_return_var_type,
                    ret_type_decl, ASR::abiType::Source,
                    ASR::accessType::Public,
                    ASR::presenceType::Required, false));
            iface_symtab->add_symbol(ret_name, ret);
            iface_return = ASRUtils::EXPR(ASR::make_Var_t(al, loc, ret));
        }
        ASR::asr_t* iface = ASRUtils::make_Function_t_util(al, loc,
            iface_symtab, s2c(al, iface_name), nullptr, 0,
            iface_args.p, iface_args.size(), nullptr, 0, iface_return,
            ASR::abiType::Source, ASR::accessType::Public,
            ASR::deftypeType::Interface, nullptr, false, false, false, false,
            false, nullptr, 0, false, false, false);
        ASR::symbol_t* iface_sym = ASR::down_cast<ASR::symbol_t>(iface);
        scope->add_symbol(iface_name, iface_sym);
        return iface_sym;
    }

    static inline ASR::expr_t* instantiate_Reduce(Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args,
            int64_t overload_id, int index_kind) {
        std::string intrinsic_func_name = "_lcompilers_" + ASRUtils::get_array_intrinsic_name(
            static_cast<int64_t>(IntrinsicArrayFunctions::Reduce));
        ASRBuilder builder(al, loc);
        ASRBuilder& b = builder;
        int64_t id_array = 0, id_array_dim = 1, id_array_mask = 2, id_array_dim_mask = 3;

        bool has_mask_present =
            (overload_id == id_array_mask && new_args.size() == 4) ||
            (overload_id == id_array_dim_mask && new_args.size() == 5);
        ASR::ttype_t* arg_type = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(arg_types[0]));
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
        int rank = ASRUtils::extract_n_dims_from_ttype(arg_type);
        std::string new_name = intrinsic_func_name + "_" + std::to_string(kind) +
                                "_" + std::to_string(rank) +
                                "_" + std::to_string(overload_id) +
                                "_idx" + std::to_string(index_kind) +
                                "_op_" + type_to_str_python_expr(arg_types[1], new_args[1].m_value);
        if (has_mask_present) {
            new_name += "_optmask";
        }
        {
            std::string new_func_name = new_name;
            int i = 1;
            size_t expected_n_args = new_args.size() +
                (extract_n_dims_from_ttype(return_type) > 0 ? 1 : 0);
            while (scope->get_symbol(new_func_name) != nullptr) {
                ASR::symbol_t *s = scope->get_symbol(new_func_name);
                ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
                int orig_array_rank = ASRUtils::extract_n_dims_from_ttype(
                                        ASRUtils::expr_type(f->m_args[0]));
                bool same_allocatable_type = (ASRUtils::is_allocatable(arg_type) ==
                                        ASRUtils::is_allocatable(ASRUtils::expr_type(f->m_args[0])));
                int mask_arg_idx = overload_id == id_array_mask ? 2 :
                    (overload_id == id_array_dim_mask ? 3 : -1);
                bool same_mask_rank = mask_arg_idx == -1 ||
                    ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(f->m_args[mask_arg_idx])) ==
                    ASRUtils::extract_n_dims_from_ttype(arg_types[mask_arg_idx]);
                if (f->n_args == expected_n_args && same_mask_rank && same_allocatable_type &&
                    ASRUtils::types_equal(ASRUtils::expr_type(f->m_args[0]),
                        arg_type, f->m_args[0], new_args[0].m_value) && orig_array_rank == rank &&
                    ASRUtils::types_equal(ASRUtils::expr_type(f->m_args[1]),
                        arg_types[1], f->m_args[1], new_args[1].m_value, true)) {
                    return builder.Call(s, new_args, return_type, nullptr);
                } else {
                    new_func_name += std::to_string(i);
                    i++;
                }
            }
        }

        new_name = scope->get_unique_name(new_name, false);
        SymbolTable *fn_symtab = al.make_new<SymbolTable>(scope);

        Vec<ASR::expr_t*> args;
        args.reserve(al, 1);

        ASR::ttype_t* array_type = ASRUtils::duplicate_type_with_empty_dims(al, arg_type);
        ASR::symbol_t* array_type_decl = nullptr;
        ASR::symbol_t* caller_array_struct_sym = nullptr;
        {
            ASR::expr_t* array_arg = new_args[0].m_value;
            while (array_arg != nullptr && ASR::is_a<ASR::ArrayPhysicalCast_t>(*array_arg)) {
                array_arg = ASR::down_cast<ASR::ArrayPhysicalCast_t>(array_arg)->m_arg;
            }
            while (array_arg != nullptr && ASR::is_a<ASR::Cast_t>(*array_arg)) {
                array_arg = ASR::down_cast<ASR::Cast_t>(array_arg)->m_arg;
            }
            if (array_arg != nullptr && ASR::is_a<ASR::Var_t>(*array_arg)) {
                ASR::symbol_t* arr_sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(array_arg)->m_v);
                if (ASR::is_a<ASR::Variable_t>(*arr_sym)) {
                    ASR::Variable_t* av = ASR::down_cast<ASR::Variable_t>(arr_sym);
                    if (av->m_type_declaration != nullptr) {
                        array_type_decl = av->m_type_declaration;
                        caller_array_struct_sym = ASRUtils::symbol_get_past_external(array_type_decl);
                    }
                }
            }
        }
        {
            ASR::expr_t* arr_arg = b.Variable(fn_symtab, "array", array_type, ASR::intentType::In, array_type_decl);
            args.push_back(al, arr_arg);
        }
        ASR::ttype_t* operation_type = ASRUtils::duplicate_type_with_empty_dims(al, arg_types[1]);
        // The dummy needs a type declaration so that get_function() and
        // Call_t_body can align arguments. It describes the interface the
        // dummy accepts, not the one procedure a call site happens to pass:
        // this helper is shared between call sites, and the caller's
        // procedure may be contained in a program, where nothing in the
        // scope holding the helper could name it.
        ASR::Function_t* operation_shape = nullptr;
        if (new_args[1].m_value != nullptr &&
                ASR::is_a<ASR::Var_t>(*new_args[1].m_value)) {
            ASR::symbol_t* op_sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(new_args[1].m_value)->m_v);
            if (op_sym != nullptr && ASR::is_a<ASR::Function_t>(*op_sym)) {
                operation_shape = ASR::down_cast<ASR::Function_t>(op_sym);
            }
        }
        ASR::symbol_t* operation_type_decl = create_operation_interface(
            al, loc, scope, operation_type, operation_shape);
        {
            ASR::expr_t* op_arg = b.Variable(fn_symtab, "operation", operation_type,
                ASR::intentType::In, operation_type_decl);
            args.push_back(al, op_arg);
        }
        int dim_index_kind = index_kind;
        if( overload_id == id_array_dim || overload_id == id_array_dim_mask ) {
            dim_index_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[2]);
            ASR::ttype_t* dim_type = ASRUtils::TYPE(ASR::make_Integer_t(
                al, arg_type->base.loc, dim_index_kind));
            fill_func_arg("dim", dim_type);
        }
        if( overload_id == id_array_mask || overload_id == id_array_dim_mask ) {
            ASR::ttype_t* mask_arg_type = arg_types[overload_id == id_array_dim_mask ? 3 : 2];
            int mask_rank = ASRUtils::extract_n_dims_from_ttype(mask_arg_type);
            Vec<ASR::dimension_t> mask_dims;
            mask_dims.reserve(al, mask_rank);
            for( int j = 0; j < mask_rank; j++ ) {
                ASR::dimension_t mask_dim;
                mask_dim.loc = arg_type->base.loc;
                mask_dim.m_start = nullptr;
                mask_dim.m_length = nullptr;
                mask_dims.push_back(al, mask_dim);
            }
            ASR::ttype_t* mask_type = ASRUtils::TYPE(ASR::make_Logical_t(
                al, arg_type->base.loc, ASRUtils::extract_kind_from_ttype_t(mask_arg_type)));
            if( mask_dims.size() > 0 ) {
                mask_type = ASRUtils::make_Array_t_util(al, arg_type->base.loc,
                    mask_type, mask_dims.p, mask_dims.size());
            }
            fill_func_arg("mask", mask_type);
            if (has_mask_present) {
                fill_func_arg("__libasr_is_present_mask",
                    ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)));
            }
        }

        int result_dims = extract_n_dims_from_ttype(return_type);
        ASR::expr_t* return_var = nullptr;
        if( result_dims > 0 ) {
            ASR::ttype_t* return_type_ = return_type;
            if( !ASRUtils::is_fixed_size_array(return_type) ) {
                bool is_allocatable = ASRUtils::is_allocatable(return_type);
                Vec<ASR::dimension_t> empty_dims;
                empty_dims.reserve(al, result_dims);
                for( int idim = 0; idim < result_dims; idim++ ) {
                    ASR::dimension_t empty_dim;
                    empty_dim.loc = loc;
                    empty_dim.m_start = nullptr;
                    empty_dim.m_length = nullptr;
                    empty_dims.push_back(al, empty_dim);
                }
                return_type_ = ASRUtils::make_Array_t_util(al, loc,
                    ASRUtils::extract_type(return_type_), empty_dims.p, empty_dims.size());
                if( is_allocatable ) {
                    return_type_ = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc, return_type_));
                }
            }
            ASR::symbol_t* result_type_decl = nullptr;
            if (caller_array_struct_sym != nullptr) {
                ASR::ttype_t* el = ASRUtils::extract_type(
                    ASRUtils::type_get_past_allocatable_pointer(return_type_));
                if (ASR::is_a<ASR::StructType_t>(*el)) {
                    result_type_decl = caller_array_struct_sym;
                }
            }
            ASR::expr_t *result = b.Variable(fn_symtab, "result", return_type_, ASR::intentType::Out, result_type_decl);
            args.push_back(al, result);
        } else if( result_dims == 0 ) {
            ASR::symbol_t* rv_type_decl = nullptr;
            if (caller_array_struct_sym != nullptr &&
                    ASR::is_a<ASR::StructType_t>(*ASRUtils::type_get_past_allocatable_pointer(return_type))) {
                rv_type_decl = caller_array_struct_sym;
            }
            return_var = b.Variable(fn_symtab, "result", return_type, ASR::intentType::ReturnVar, rv_type_decl);
        }

        Vec<ASR::stmt_t*> body;
        body.reserve(al, 1);
        ASR::expr_t* output_var = nullptr;
        if( return_var ) {
            output_var = return_var;
        } else {
            output_var = args[(int) args.size() - 1];
        }
        if( overload_id == id_array ) {
            ArrIntrinsic::generate_body_for_reduce_array_input(al, loc, args[0], args[1], output_var,
                fn_symtab, body, caller_array_struct_sym, index_kind);
        } else if( overload_id == id_array_dim ) {
            ArrIntrinsic::generate_body_for_reduce_array_dim_input(al, loc, args[0], args[2], args[1], output_var,
                fn_symtab, body, caller_array_struct_sym, dim_index_kind);
        } else if( overload_id == id_array_dim_mask ) {
            if (has_mask_present) {
                Vec<ASR::stmt_t*> then_body; then_body.reserve(al, 1);
                Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 1);
                ArrIntrinsic::generate_body_for_reduce_array_dim_mask_input(al, loc, args[0], args[2], args[3], args[1],
                    output_var, fn_symtab, then_body, caller_array_struct_sym, dim_index_kind);
                ArrIntrinsic::generate_body_for_reduce_array_dim_input(al, loc, args[0], args[2], args[1],
                    output_var, fn_symtab, else_body, caller_array_struct_sym, dim_index_kind);
                body.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                    args[4], then_body.p, then_body.size(), else_body.p, else_body.size())));
            } else {
                ArrIntrinsic::generate_body_for_reduce_array_dim_mask_input(al, loc, args[0], args[2], args[3], args[1],
                    output_var, fn_symtab, body, caller_array_struct_sym, dim_index_kind);
            }
        } else if( overload_id == id_array_mask ) {
            if (has_mask_present) {
                Vec<ASR::stmt_t*> then_body; then_body.reserve(al, 1);
                Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 1);
                ArrIntrinsic::generate_body_for_reduce_array_mask_input(al, loc, args[0], args[2], args[1], output_var,
                    fn_symtab, then_body, caller_array_struct_sym, index_kind);
                ArrIntrinsic::generate_body_for_reduce_array_input(al, loc, args[0], args[1], output_var,
                    fn_symtab, else_body, caller_array_struct_sym, index_kind);
                body.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                    args[3], then_body.p, then_body.size(), else_body.p, else_body.size())));
            } else {
                ArrIntrinsic::generate_body_for_reduce_array_mask_input(al, loc, args[0], args[2], args[1], output_var,
                    fn_symtab, body, caller_array_struct_sym, index_kind);
            }
        }

        Vec<char *> dep;
        dep.reserve(al, 1);

        ASR::symbol_t *new_symbol = nullptr;
        if( return_var ) {
            new_symbol = make_ASR_Function_t(new_name, fn_symtab, dep, args,
                body, return_var, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        } else {
            new_symbol = make_Function_Without_ReturnVar_t(
                new_name, fn_symtab, dep, args,
                body, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        }
        scope->add_symbol(new_name, new_symbol);
        return builder.Call(new_symbol, new_args, return_type, nullptr);
    }

} // namespace Reduce

namespace Product {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x,
            diag::Diagnostics& diagnostics) {
        ArrIntrinsic::verify_args(x, diagnostics, IntrinsicArrayFunctions::Product,
            &ArrIntrinsic::verify_array_int_real_cmplx);
    }

    static inline ASR::expr_t *eval_Product(Allocator & al,
        const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& diag) {
        return ArrIntrinsic::eval_ArrIntrinsic(al, loc, t, args, diag,
            IntrinsicArrayFunctions::Product);
    }

    static inline ASR::asr_t* create_Product(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::ttype_t* array_type = expr_type(args[0]);
        if (!is_integer(*array_type) && !is_real(*array_type) && !is_complex(*array_type)) {
            diag.add(diag::Diagnostic("Input to `Product` is expected to be numeric, but got " +
                type_to_str_fortran_expr(array_type, args[0]),
                diag::Level::Error,
                diag::Stage::Semantic,
                {diag::Label("must be integer, real or complex type", { args[0]->base.loc })}));
            return nullptr;
        }
        return ArrIntrinsic::create_ArrIntrinsic(al, loc, args, diag,
            IntrinsicArrayFunctions::Product);
    }

    static inline ASR::expr_t* instantiate_Product(Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args,
            int64_t overload_id, int index_kind) {
        return ArrIntrinsic::instantiate_ArrIntrinsic(al, loc, scope, arg_types,
            return_type, new_args, overload_id, index_kind, IntrinsicArrayFunctions::Product,
            &get_constant_one_with_given_type, &ASRBuilder::Mul);
    }

} // namespace Product

namespace Iparity {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x,
            diag::Diagnostics& diagnostics) {
        ArrIntrinsic::verify_args(x, diagnostics, IntrinsicArrayFunctions::Iparity,
            &ArrIntrinsic::verify_array_int_real_cmplx);
    }

    static inline ASR::expr_t *eval_Iparity(Allocator & al,
        const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& diag) {
        return ArrIntrinsic::eval_ArrIntrinsic(al, loc, t, args, diag,
            IntrinsicArrayFunctions::Iparity);
    }

    static inline ASR::asr_t* create_Iparity(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::ttype_t* array_type = expr_type(args[0]);
        if (!is_integer(*array_type)) {
            diag.add(diag::Diagnostic("Input to `Iparity` is expected to be an integer, but got " +
                type_to_str_fortran_expr(array_type, args[0]),
                diag::Level::Error,
                diag::Stage::Semantic,
                {diag::Label("must be of integer type", { args[0]->base.loc })}));
        return nullptr;
    }
        return ArrIntrinsic::create_ArrIntrinsic(al, loc, args, diag,
            IntrinsicArrayFunctions::Iparity);
    }

    static inline ASR::expr_t* instantiate_Iparity(Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args,
            int64_t overload_id, int index_kind) {
        return ArrIntrinsic::instantiate_ArrIntrinsic(al, loc, scope, arg_types,
            return_type, new_args, overload_id, index_kind, IntrinsicArrayFunctions::Iparity,
            &get_constant_zero_with_given_type, &ASRBuilder::Xor);
    }

} // namespace Iparity

namespace MaxVal {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x,
            diag::Diagnostics& diagnostics) {
        ArrIntrinsic::verify_args(x, diagnostics, IntrinsicArrayFunctions::MaxVal,
            &ArrIntrinsic::verify_array_int_real);
    }

    static inline ASR::expr_t *eval_MaxVal(Allocator & al,
        const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& diag) {
        return ArrIntrinsic::eval_ArrIntrinsic(al, loc, t, args, diag,
            IntrinsicArrayFunctions::MaxVal);
    }

    static inline ASR::asr_t* create_MaxVal(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args,
            diag::Diagnostics& diag) {
        ASR::ttype_t* array_type = expr_type(args[0]);
        if (!is_integer(*array_type) && !is_real(*array_type) && !is_character(*array_type)) {
            diag.add(diag::Diagnostic("Input to `MaxVal` is expected to be of integer, real or character type, but got " +
                type_to_str_fortran_expr(array_type, args[0]),
                diag::Level::Error,
                diag::Stage::Semantic,
                {diag::Label("must be integer, real or character type", { args[0]->base.loc })}));
            return nullptr;
        }
        return ArrIntrinsic::create_ArrIntrinsic(al, loc, args, diag,
            IntrinsicArrayFunctions::MaxVal);
    }

    static inline ASR::expr_t* instantiate_MaxVal(Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args,
            int64_t overload_id, int index_kind) {
        return ArrIntrinsic::instantiate_ArrIntrinsic(al, loc, scope, arg_types,
            return_type, new_args, overload_id, index_kind, IntrinsicArrayFunctions::MaxVal,
            &get_minimum_value_with_given_type, &ASRBuilder::Max);
    }

} // namespace MaxVal

namespace MaxLoc {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x,
            diag::Diagnostics& diagnostics) {
        ArrIntrinsic::verify_MaxMinLoc_args(x, diagnostics);
    }

    static inline ASR::asr_t* create_MaxLoc(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        return ArrIntrinsic::create_MaxMinLoc(al, loc, args,
            IntrinsicArrayFunctions::MaxLoc, diag);
    }

    static inline ASR::expr_t *instantiate_MaxLoc(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& m_args, int64_t overload_id,
            int /*index_kind*/) {
        return ArrIntrinsic::instantiate_MaxMinLoc(al, loc, scope,
            IntrinsicArrayFunctions::MaxLoc, arg_types, return_type,
            m_args, overload_id);
    }

} // namespace MaxLoc

namespace MinLoc {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x,
            diag::Diagnostics& diagnostics) {
        ArrIntrinsic::verify_MaxMinLoc_args(x, diagnostics);
    }

    static inline ASR::asr_t* create_MinLoc(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        return ArrIntrinsic::create_MaxMinLoc(al, loc, args,
            IntrinsicArrayFunctions::MinLoc, diag);
    }

    static inline ASR::expr_t *instantiate_MinLoc(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& m_args, int64_t overload_id,
            int /*index_kind*/) {
        return ArrIntrinsic::instantiate_MaxMinLoc(al, loc, scope,
            IntrinsicArrayFunctions::MinLoc, arg_types, return_type,
            m_args, overload_id);
    }

} // namespace MinLoc

namespace FindLoc {

    /*
     * The type and kind in which `findloc` compares the elements of `array`
     * with `value`: those of `array_elem == value` (F2018 16.9.82,
     * 10.1.5.5.1 and Table 10.2), i.e. the type and kind of
     * `array_elem + value`. Logical operands compare in the larger kind.
     * Returns false unless both element types are numeric or both logical.
     */
    static inline bool comparison_type(ASR::ttype_t* array_elt_type,
            ASR::ttype_t* value_elt_type, ASR::ttypeType& type, int& kind) {
        auto is_numeric = [](ASR::ttype_t* t) {
            return ASR::is_a<ASR::Integer_t>(*t) || ASR::is_a<ASR::Real_t>(*t) ||
                ASR::is_a<ASR::Complex_t>(*t);
        };
        int array_kind = extract_kind_from_ttype_t(array_elt_type);
        int value_kind = extract_kind_from_ttype_t(value_elt_type);
        if (array_elt_type->type == value_elt_type->type &&
                (is_numeric(array_elt_type) ||
                 ASR::is_a<ASR::Logical_t>(*array_elt_type))) {
            type = array_elt_type->type;
            kind = std::max(array_kind, value_kind);
            return true;
        }
        if (!is_numeric(array_elt_type) || !is_numeric(value_elt_type)) {
            return false;
        }
        if (ASR::is_a<ASR::Integer_t>(*array_elt_type)) {
            type = value_elt_type->type;
            kind = value_kind;
        } else if (ASR::is_a<ASR::Integer_t>(*value_elt_type)) {
            type = array_elt_type->type;
            kind = array_kind;
        } else {
            // real and complex: complex, with the kind of the operand of
            // greater precision
            type = ASR::ttypeType::Complex;
            kind = std::max(array_kind, value_kind);
        }
        return true;
    }

    // The intrinsic type `type` of kind `kind`, as `comparison_type` gives it
    static inline ASR::ttype_t* make_comparison_type(Allocator& al,
            const Location& loc, ASR::ttypeType type, int kind) {
        switch (type) {
            case ASR::ttypeType::Integer:
                return TYPE(ASR::make_Integer_t(al, loc, kind));
            case ASR::ttypeType::Real:
                return TYPE(ASR::make_Real_t(al, loc, kind));
            case ASR::ttypeType::Complex:
                return TYPE(ASR::make_Complex_t(al, loc, kind));
            case ASR::ttypeType::Logical:
                return TYPE(ASR::make_Logical_t(al, loc, kind));
            default:
                LCOMPILERS_ASSERT(false);
                return nullptr;
        }
    }

    // Converts the scalar `value` to the type `type` that `comparison_type`
    // gives with an explicit Cast. CastingUtil::perform_casting leaves an
    // allocatable or pointer scalar unconverted, so such a `value` is cast
    // here from its type
    static inline ASR::expr_t* convert_value(Allocator& al, const Location& loc,
            ASR::expr_t* value, ASR::ttype_t* type) {
        ASR::ttype_t* value_type = expr_type(value);
        if (!is_allocatable_or_pointer(value_type)) {
            return CastingUtil::perform_casting(value, type, al, loc);
        }
        value_type = type_get_past_allocatable_pointer(value_type);
        int value_kind = extract_kind_from_ttype_t(value_type);
        int kind = extract_kind_from_ttype_t(type);
        if (value_type->type == type->type && value_kind == kind) {
            return value;
        }
        ASR::cast_kindType cast_kind;
        switch (type->type) {
            case ASR::ttypeType::Integer:
                cast_kind = ASR::cast_kindType::IntegerToInteger;
                break;
            case ASR::ttypeType::Real:
                cast_kind = is_integer(*value_type) ?
                    ASR::cast_kindType::IntegerToReal :
                    ASR::cast_kindType::RealToReal;
                break;
            case ASR::ttypeType::Complex:
                if (is_integer(*value_type)) {
                    cast_kind = ASR::cast_kindType::IntegerToComplex;
                } else if (is_real(*value_type)) {
                    if (value_kind != kind) {
                        // Convert to the kind of the complex parts first
                        value = convert_value(al, loc, value,
                            TYPE(ASR::make_Real_t(al, loc, kind)));
                    }
                    cast_kind = ASR::cast_kindType::RealToComplex;
                } else {
                    cast_kind = ASR::cast_kindType::ComplexToComplex;
                }
                break;
            case ASR::ttypeType::Logical:
                cast_kind = ASR::cast_kindType::LogicalToLogical;
                break;
            default:
                LCOMPILERS_ASSERT(false);
                return value;
        }
        return EXPR(ASRUtils::make_Cast_t_value(al, loc, value, cast_kind, type));
    }

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args >= 2 && x.n_args <= 7, "`findloc` intrinsic "
            "takes at least two arguments", x.base.base.loc, diagnostics);
        require_impl(x.m_args[0] != nullptr, "`array` argument of `findloc` "
            "intrinsic cannot be nullptr", x.base.base.loc, diagnostics);
        require_impl(x.m_args[1] != nullptr, "`value` argument of `findloc` "
            "intrinsic cannot be nullptr", x.base.base.loc, diagnostics);
        if (x.n_args == 7) {
            require_impl(x.m_args[6] != nullptr &&
                ASRUtils::is_logical(*ASRUtils::expr_type(x.m_args[6])) &&
                !ASRUtils::is_array(ASRUtils::expr_type(x.m_args[6])),
                "`mask` presence guard of `findloc` must be a scalar logical",
                x.base.base.loc, diagnostics);
        }
        if (x.m_args[0] && x.m_args[1]) {
            ASR::ttype_t* value_elt_type = ASRUtils::extract_type(
                expr_type(x.m_args[1]));
            ASR::ttypeType type;
            int kind;
            if (comparison_type(ASRUtils::extract_type(expr_type(x.m_args[0])),
                    value_elt_type, type, kind)) {
                require_impl(value_elt_type->type == type &&
                    extract_kind_from_ttype_t(value_elt_type) == kind,
                    "`value` argument of `findloc` must be converted to the "
                    "type and kind in which it is compared with `array`",
                    x.base.base.loc, diagnostics);
            }
        }
    }

    // The constant element `e` of an integer, real(4/8) or complex(4/8)
    // array converted to complex(kind), for kind 4 or 8
    static inline bool complex_element(ASR::expr_t* e, int kind,
            double& re, double& im) {
        std::complex<double> c;
        if (extract_value(e, c)) {
            re = c.real();
            im = c.imag();
        } else if (extract_value(e, re)) {
            im = 0;
        } else {
            return false;
        }
        if (kind == 4) {
            re = static_cast<float>(re);
            im = static_cast<float>(im);
        }
        return true;
    }

    // The constant element `e` of an integer or real array converted to
    // real(kind), for kind 4, 8 or 10
    static inline bool real_element(ASR::expr_t* e, int kind, long double& value) {
        e = ASRUtils::expr_value(e);
        if (!e) {
            return false;
        }
        if (ASR::is_a<ASR::IntegerConstant_t>(*e)) {
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(e)) == 16) {
                value = lf_i128_to_ld(ASRUtils::extract_int128_value(e));
            } else {
                value = static_cast<long double>(
                    ASR::down_cast<ASR::IntegerConstant_t>(e)->m_n);
            }
        } else if (ASR::is_a<ASR::RealConstant_t>(*e)) {
            ASR::RealConstant_t* r = ASR::down_cast<ASR::RealConstant_t>(e);
            int r_kind = extract_kind_from_ttype_t(r->m_type);
            if (r_kind == 10) {
                value = ASRUtils::real_constant_get_r10(r);
            } else if (r_kind == 4 || r_kind == 8) {
                value = r->m_r;
            } else {
                return false;
            }
        } else {
            return false;
        }
        if (kind == 4) {
            value = static_cast<float>(value);
        } else if (kind == 8) {
            value = static_cast<double>(value);
        } else if (kind != 10) {
            return false;
        }
        return true;
    }

    // The constant element `e` of an integer or real array converted to
    // real(16)
    static inline bool real16_element(ASR::expr_t* e, lf_float128& value) {
        e = ASRUtils::expr_value(e);
        if (!e) {
            return false;
        }
        if (ASR::is_a<ASR::IntegerConstant_t>(*e)) {
            value = lf_i128_to_f128(ASRUtils::extract_int128_value(e));
            return true;
        }
        if (!ASR::is_a<ASR::RealConstant_t>(*e)) {
            return false;
        }
        int kind = extract_kind_from_ttype_t(expr_type(e));
        if (kind == 16) {
            value = ASRUtils::real_expr_get_r16(e);
        } else if (kind == 4 || kind == 8) {
            value = _lfortran_f128_from_double(ASR::down_cast<ASR::RealConstant_t>(e)->m_r);
        } else {
            return false;
        }
        return true;
    }

    static inline ASR::expr_t *eval_FindLoc(Allocator &al, const Location &loc,
        ASR::ttype_t *type, Vec<ASR::expr_t*> &args) {
        if (args.size() > 6) return nullptr;
        ASRBuilder b(al, loc);
        ASR::expr_t* array = args[0];
        ASR::expr_t* value = args[1];
        ASR::expr_t* dim = args[2];
        ASR::expr_t* mask = args[3];
        ASR::expr_t* back = args[5];
        if (!array) return nullptr;
        if (!value) return nullptr;
        if (!ASRUtils::expr_value(dim)) return nullptr;
        // complex(16) elements are compared as doubles
        if (ASRUtils::is_kind16_array_constant(ASRUtils::expr_value(array)) &&
                is_complex(*expr_type(array))) return nullptr;
        if (extract_n_dims_from_ttype(expr_type(array)) == 1) {
            int arr_size = 0;
            ASR::expr_t* array_value = ASRUtils::expr_value(array);
            ASR::expr_t* value_value = ASRUtils::expr_value(value);
            ASR::ArrayConstant_t *array_value_constant = nullptr;
            if (array_value && value_value &&
                ASR::is_a<ASR::ArrayConstant_t>(*array_value)
            ) {
                array_value_constant = ASR::down_cast<ASR::ArrayConstant_t>(array_value);
                arr_size = checked_integer_cast<int>(ASRUtils::get_fixed_size_of_array(array_value_constant->m_type));
            } else {
                return nullptr;
            }
            ASR::expr_t* mask_value = ASRUtils::expr_value(mask);
            ASR::ArrayConstant_t *mask_value_constant = nullptr;
            if (mask_value && ASR::is_a<ASR::ArrayConstant_t>(*mask_value)) {
                mask_value_constant = ASR::down_cast<ASR::ArrayConstant_t>(mask_value);
            } else {
                if (mask_value && ASR::is_a<ASR::LogicalConstant_t>(*mask_value) &&
                        !ASR::down_cast<ASR::LogicalConstant_t>(mask_value)->m_value) {
                    return b.i_t(0, type);
                }
                std::vector<ASR::expr_t*> mask_data;
                for (int i = 0; i < arr_size; i++) {
                    mask_data.push_back(b.bool_t(true, logical));
                }
                mask_value_constant = ASR::down_cast<ASR::ArrayConstant_t>(b.ArrayConstant(mask_data, logical, false));
            }
            ASR::expr_t* back_value = ASRUtils::expr_value(back);
            // a BACK without a value leaves the call for the run time
            if (!back_value) return nullptr;
            ASR::LogicalConstant_t *back_value_constant = ASR::down_cast<ASR::LogicalConstant_t>(back_value);
            // index "-1" indicates that the element is not found
            int element_idx = -1;
            if (is_character(*expr_type(array))) {
                ASR::StringConstant_t *ele = ASR::down_cast<ASR::StringConstant_t>(value_value);
                for (int i = 0; i < arr_size; i++) {
                    if (((bool*)mask_value_constant->m_data)[i] != 0) {
                        ASR::StringConstant_t *ele2 = ASR::down_cast<ASR::StringConstant_t>(
                            ASRUtils::fetch_ArrayConstant_value(al, array_value_constant, i));
                        if (compare_string_values(ele, ele2) == 0) {
                            element_idx = i;
                            if (!(back_value_constant && back_value_constant->m_value)) break;
                        }
                    }
                }
            } else if (is_real(*expr_type(value)) &&
                    extract_kind_from_ttype_t(expr_type(value)) == 16) {
                // real(16) comparisons are done exactly, in binary128
                if (!ASR::is_a<ASR::RealConstant_t>(*value_value) ||
                        extract_kind_from_ttype_t(expr_type(value_value)) != 16) {
                    return nullptr;
                }
                lf_float128 ele = ASRUtils::real_expr_get_r16(value_value);
                for (int i = 0; i < arr_size; i++) {
                    if (((bool*)mask_value_constant->m_data)[i] != 0) {
                        lf_float128 ele2;
                        if (!real16_element(ASRUtils::fetch_ArrayConstant_value(
                                al, array_value_constant, i), ele2)) {
                            return nullptr;
                        }
                        if (_lfortran_f128_eq(ele, ele2)) {
                            element_idx = i;
                            if (!(back_value_constant && back_value_constant->m_value)) break;
                        }
                    }
                }
            } else if (is_complex(*expr_type(value))) {
                // `value` has the comparison type (see create_FindLoc), to
                // which each element is converted
                int cmp_kind = extract_kind_from_ttype_t(expr_type(value));
                double re, im;
                if ((cmp_kind != 4 && cmp_kind != 8) ||
                        !complex_element(value_value, cmp_kind, re, im)) {
                    return nullptr;
                }
                for (int i = 0; i < arr_size; i++) {
                    if (((bool*)mask_value_constant->m_data)[i] != 0) {
                        double re2, im2;
                        if (!complex_element(ASRUtils::fetch_ArrayConstant_value(
                                al, array_value_constant, i), cmp_kind, re2, im2)) {
                            return nullptr;
                        }
                        if (re == re2 && im == im2) {
                            element_idx = i;
                            if (!(back_value_constant && back_value_constant->m_value)) break;
                        }
                    }
                }
            } else if (is_real(*expr_type(value))) {
                // `value` has the comparison type (see create_FindLoc), to
                // which each element is converted
                int cmp_kind = extract_kind_from_ttype_t(expr_type(value));
                long double ele;
                if (!real_element(value_value, cmp_kind, ele)) {
                    return nullptr;
                }
                for (int i = 0; i < arr_size; i++) {
                    if (((bool*)mask_value_constant->m_data)[i] != 0) {
                        long double ele2;
                        if (!real_element(ASRUtils::fetch_ArrayConstant_value(
                                al, array_value_constant, i), cmp_kind, ele2)) {
                            return nullptr;
                        }
                        if (ele == ele2) {
                            element_idx = i;
                            if (!(back_value_constant && back_value_constant->m_value)) break;
                        }
                    }
                }
            } else if (is_integer(*expr_type(value))) {
                // Compared as int64_t: a double cannot tell integer(8) values
                // apart beyond 2**53
                int64_t ele;
                if (!extract_value(value_value, ele)) {
                    return nullptr;
                }
                for (int i = 0; i < arr_size; i++) {
                    if (((bool*)mask_value_constant->m_data)[i] != 0) {
                        int64_t ele2;
                        if (!extract_value(ASRUtils::fetch_ArrayConstant_value(
                                al, array_value_constant, i), ele2)) {
                            return nullptr;
                        }
                        if (ele == ele2) {
                            element_idx = i;
                            if (!(back_value_constant && back_value_constant->m_value)) break;
                        }
                    }
                }
            } else if (ASR::is_a<ASR::LogicalConstant_t>(*value_value)) {
                bool ele = ASR::down_cast<ASR::LogicalConstant_t>(value_value)->m_value;
                for (int i = 0; i < arr_size; i++) {
                    if (((bool*)mask_value_constant->m_data)[i] != 0) {
                        ASR::expr_t *ele2 = ASRUtils::fetch_ArrayConstant_value(
                            al, array_value_constant, i);
                        if (!ASR::is_a<ASR::LogicalConstant_t>(*ele2)) return nullptr;
                        if (ele == ASR::down_cast<ASR::LogicalConstant_t>(ele2)->m_value) {
                            element_idx = i;
                            if (!(back_value_constant && back_value_constant->m_value)) break;
                        }
                    }
                }
            } else {
                return nullptr;
            }
            int64_t dim_val = -1;
            if (ASRUtils::extract_int64_from_constant(ASRUtils::expr_value(dim), dim_val) && dim_val != -1) {
                return b.i_t(element_idx + 1, type);
            }
            return b.ArrayConstant({b.i_t(element_idx + 1, extract_type(type))}, extract_type(type), false);
        } else {
            return nullptr;
        }
    }

    static inline ASR::asr_t* create_FindLoc(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        int64_t array_value_id = 0, array_value_mask = 1, array_value_dim = 2, array_value_dim_mask = 3;
        int64_t overload_id = array_value_id;
        ASRUtils::ASRBuilder b(al, loc);
        ASR::expr_t* array = args[0];
        ASR::expr_t* value = args[1];
        ASR::ttype_t *array_elt_type = ASRUtils::extract_type(expr_type(array));
        ASR::ttype_t *value_elt_type = ASRUtils::extract_type(expr_type(value));
        bool array_is_char = ASR::is_a<ASR::String_t>(*array_elt_type);
        bool value_is_char = ASR::is_a<ASR::String_t>(*value_elt_type);
        auto is_intrinsic_type = [](ASR::ttype_t* t) {
            return ASR::is_a<ASR::Integer_t>(*t) || ASR::is_a<ASR::Real_t>(*t) ||
                ASR::is_a<ASR::Complex_t>(*t) || ASR::is_a<ASR::Logical_t>(*t) ||
                ASR::is_a<ASR::String_t>(*t);
        };
        if (!is_intrinsic_type(array_elt_type)) {
            std::string array_str = type_to_str_fortran_expr(array_elt_type, array);
            if (ASR::is_a<ASR::StructType_t>(*array_elt_type) &&
                    !ASR::down_cast<ASR::StructType_t>(array_elt_type)->m_is_unlimited_polymorphic) {
                array_str = (ASR::down_cast<ASR::StructType_t>(array_elt_type)->m_is_cstruct ?
                    "type(" : "class(") + array_str + ")";
            }
            append_error(diag, "`array` argument of `findloc` must be of intrinsic "
                "type, but got " + array_str, loc);
            return nullptr;
        }
        ASR::ttypeType cmp_type;
        int cmp_kind;
        if (array_is_char || value_is_char) {
            // Character kinds cannot be promoted like integer/real kinds:
            // characters of different kinds (or a character vs a non-character
            // argument) are genuinely incompatible and must be reported as a
            // type-conformance error (matching gfortran) instead of proceeding
            // with mismatched kinds (which ICEs later).
            if (!array_is_char || !value_is_char ||
                    extract_kind_from_ttype_t(array_elt_type) !=
                    extract_kind_from_ttype_t(value_elt_type)) {
                std::string array_str = type_to_str_fortran_symbol(array_elt_type, nullptr, true);
                std::string value_str = type_to_str_fortran_symbol(value_elt_type, nullptr, true);
                if (array_is_char) {
                    int array_kind = extract_kind_from_ttype_t(expr_type(args[0]));
                    array_str = "character(len=" + std::to_string(ASRUtils::get_fixed_string_len(array_elt_type)) +
                        ", kind=" + std::to_string(array_kind) + ")";
                }
                if (value_is_char) {
                    int value_kind = extract_kind_from_ttype_t(expr_type(args[1]));
                    value_str = "character(len=" + std::to_string(ASRUtils::get_fixed_string_len(value_elt_type)) +
                        ", kind=" + std::to_string(value_kind) + ")";
                }
                append_error(diag, "`array` and `value` arguments of `findloc` "
                    "must have the same type and kind, but got " +
                    array_str + " and " + value_str, loc);
                return nullptr;
            }
        } else if (is_intrinsic_type(value_elt_type) &&
                !comparison_type(array_elt_type, value_elt_type, cmp_type, cmp_kind)) {
            // `array_elem == value` (or `.eqv.` for logical) must be valid:
            // both numeric or both logical (F2018 16.9.82, Table 10.2)
            append_error(diag, "`array` and `value` arguments of `findloc` "
                "must be in type conformance, but got " +
                type_to_str_fortran_symbol(array_elt_type, nullptr, true) + " and " +
                type_to_str_fortran_symbol(value_elt_type, nullptr, true), loc);
            return nullptr;
        } else if (!is_array(expr_type(value)) &&
                comparison_type(array_elt_type, value_elt_type, cmp_type, cmp_kind)) {
            // Compare in the type and kind of `array_elem == value`: convert
            // `value` here, and each element when the array is instantiated
            value = convert_value(al, loc, value,
                make_comparison_type(al, loc, cmp_type, cmp_kind));
        }
        ASR::ttype_t *array_type = expr_type(array);
        ASR::ttype_t *value_type = expr_type(value);
        if (is_array(expr_type(args[1])) || ( !is_integer(*value_type) && !is_real(*value_type) && !is_character(*value_type) && !is_logical(*value_type) && !is_complex(*value_type))) {
            append_error(diag, "`value` argument of `findloc` must be a scalar of integer, "
                "real, logical, character or complex type", loc);
            return nullptr;
        }
        ASR::ttype_t *return_type = nullptr;
        Vec<ASR::expr_t *> m_args; m_args.reserve(al, 6);
        m_args.push_back(al, array);
        m_args.push_back(al, value);
        Vec<ASR::dimension_t> result_dims; result_dims.reserve(al, 1);
        ASR::dimension_t *m_dims;
        int n_dims = checked_integer_cast<int>(extract_dimensions_from_ttype(array_type, m_dims));
        int dim = 0, kind = 4; // default kind
        ASR::expr_t *dim_expr = nullptr;
        ASR::expr_t *mask_expr = nullptr;

        for (int i = 2; i <= 3; i++) {
            if (args[i] && is_logical(*expr_type(args[i])) && is_array(expr_type(args[i]))) {
                if (ASR::is_a<ASR::ArrayConstructor_t>(*args[i])) {
                    auto* ctor = ASR::down_cast<ASR::ArrayConstructor_t>(args[i]);
                    if (ctor->n_args == 1 && !ASR::is_a<ASR::ImpliedDoLoop_t>(*ctor->m_args[0])) {
                        args.p[i] = ctor->m_args[0];
                    }
                } else if (ASR::is_a<ASR::ArrayConstant_t>(*args[i])) {
                    auto* arr = ASR::down_cast<ASR::ArrayConstant_t>(args[i]);
                    if (get_fixed_size_of_array(arr->m_type) == 1) {
                        args.p[i] = fetch_ArrayConstant_value(al, arr, 0);
                    }
                }
            }
        }

        // Checking for type findLoc(Array, value, mask)
        if( args[2] && !args[3] && is_logical(*expr_type(args[2])) ){
            dim_expr = nullptr;
            mask_expr = args[2];
        }
        else {
            dim_expr = args[2];
            mask_expr = args[3];
        }

        if (dim_expr) {
            if ( !ASR::is_a<ASR::Integer_t>(*expr_type(dim_expr)) ) {
                append_error(diag, "`dim` should be a scalar integer type", dim_expr->base.loc);
                return nullptr;
            }
            bool runtime_dim = !extract_value(expr_value(dim_expr), dim);
            if ( !runtime_dim && (dim < 1 || dim > n_dims) ) {
                append_error(diag, "`dim` argument of `findloc` is out of "
                    "array index range", dim_expr->base.loc);
                return nullptr;
            }
            if ( n_dims == 1 ) {
                return_type = TYPE(ASR::make_Integer_t(al, loc, kind)); // 1D
            } else if ( runtime_dim ) {
                ArrIntrinsic::fill_dimensions_for_ArrIntrinsic(al, n_dims - 1, array,
                    dim_expr, diag, true, result_dims);
            } else {
                for ( int i = 1; i <= n_dims; i++ ) {
                    if ( i == dim ) {
                        continue;
                    }
                    result_dims.push_back(al, ArrIntrinsic::result_dim(b, m_dims[i - 1].m_length));
                }
            }
            m_args.push_back(al, dim_expr);
        } else {
            ASR::dimension_t tmp_dim;
            tmp_dim.loc = args[0]->base.loc;
            tmp_dim.m_start = b.i32(1);
            tmp_dim.m_length = b.i32(n_dims);
            result_dims.push_back(al, tmp_dim);
            m_args.push_back(al, b.i32(-1));
        }
        ASR::expr_t* mask_present = nullptr;
        if (mask_expr) {
            if (!is_logical(*expr_type(mask_expr))) {
                append_error(diag, "`mask` argument of `findloc` must be logical", mask_expr->base.loc);
                return nullptr;
            }
            if (is_array(expr_type(mask_expr))) {
                if (!ArrIntrinsic::is_same_shape(array, mask_expr, std::string("findloc"), diag,
                        {array->base.loc, mask_expr->base.loc})) {
                    return nullptr;
                }
                mask_present = ArrIntrinsic::optional_arg_presence(al, mask_expr);
            } else {
                mask_expr = ArrIntrinsic::scalar_logical_or_default_if_absent(al, mask_expr, true);
            }
            m_args.push_back(al, mask_expr);
        } else {
            m_args.push_back(al, b.ArrayConstant({b.bool_t(1, logical)}, logical, true));
        }
        if (args[4]) {
            if (!extract_value(expr_value(args[4]), kind)) {
                append_error(diag, "Runtime value for `kind` argument is not supported yet", args[4]->base.loc);
                return nullptr;
            }
            return_type = ASRUtils::type_with_kind(al, return_type, kind);
            m_args.push_back(al, args[4]);
        } else {
            m_args.push_back(al, b.i32(4));
        }
        if (args[5]) {
            if (!ASR::is_a<ASR::Logical_t>(*expr_type(args[5]))) {
                append_error(diag, "`back` argument of `findloc` must be a logical scalar", args[5]->base.loc);
                return nullptr;
            }
            m_args.push_back(al, ArrIntrinsic::scalar_logical_or_default_if_absent(al, args[5], false));
        } else {
            m_args.push_back(al, b.bool_t(false, logical));
        }
        if (mask_present) {
            m_args.push_back(al, mask_present);
        }

        if (dim_expr) {
            overload_id = array_value_dim;
        }
        if (mask_expr) {
            overload_id = array_value_mask;
        }
        if (dim_expr && mask_expr) {
            overload_id = array_value_dim_mask;
        }
        if ( !return_type ) {
            return_type = duplicate_type(al, TYPE(
                ASR::make_Integer_t(al, loc, kind)), &result_dims);
        }
        ASR::expr_t *m_value = nullptr;
        // a MASK without a value leaves the call for the run time
        if (!mask_expr || ASRUtils::expr_value(mask_expr)) {
            m_value = eval_FindLoc(al, loc, return_type, m_args);
        }
        return make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::FindLoc),
            m_args.p, m_args.n, overload_id, return_type, m_value);
    }

    static inline ASR::expr_t *instantiate_FindLoc(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& m_args, int64_t overload_id,
            int index_kind) {
    declare_basic_variables("_lcompilers_findloc")
    /*
     *findloc(array, value, dim, mask, kind, back)
     * index = 0;
     * do i = 1, size(arr))
     *    if (arr[i] == value) then
     *      index = i;
     *    end if
     * end do
     */
    ASR::ttype_t* array_type = ASRUtils::duplicate_type_with_empty_dims(al, arg_types[0]);
    // Convert ExpressionLength strings to AssumedLength to avoid
    // referencing variables from the caller's scope in the new function.
    // Use extract_type to look through Pointer/Allocatable/Array wrappers.
    auto assumed_length = [&](ASR::ttype_t* t) {
        ASR::ttype_t* elem_type = ASRUtils::extract_type(t);
        if (!ASR::is_a<ASR::String_t>(*elem_type) ||
                ASR::down_cast<ASR::String_t>(elem_type)->m_len_kind !=
                ASR::string_length_kindType::ExpressionLength) {
            return t;
        }
        return ASRUtils::with_changed<ASR::String_t>(al, t, [](ASR::String_t &str) {
            str.m_len = nullptr;
            str.m_len_kind = ASR::string_length_kindType::AssumedLength;
        });
    };
    array_type = assumed_length(array_type);
    ASR::ttype_t* value_type = arg_types[1];
    if (ASRUtils::is_character(*value_type)) {
        // A `value` with an allocatable type, e.g. the result of `trim`, may
        // be passed as a temporary without that attribute
        value_type = ASRUtils::TYPE(ASR::make_String_t(al, loc,
            ASRUtils::extract_kind_from_ttype_t(value_type), nullptr,
            ASR::string_length_kindType::AssumedLength,
            ASR::string_physical_typeType::DescriptorString));
    }
    ASR::ttype_t* array_elem_type = ASRUtils::extract_type(array_type);
    ASR::ttype_t* value_elem_type = ASRUtils::extract_type(value_type);
    bool has_mask_present = m_args.size() == 7;
    ASR::ttype_t* mask_type = ASRUtils::duplicate_type_with_empty_dims(al, arg_types[3]);
    fill_func_arg("array", array_type);
    fill_func_arg("value", value_type);
    fill_func_arg("dim", arg_types[2]);
    fill_func_arg("mask", mask_type);
    ASR::expr_t *mask_present = nullptr;
    if (has_mask_present) {
        fill_func_arg("__libasr_is_present_mask",
            ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)));
        mask_present = args[4];
    }
    fill_func_arg("kind", arg_types[4]);
    fill_func_arg("back", arg_types[5]);
    ASR::expr_t* result = nullptr;
    if( !ASRUtils::is_array(return_type) ) {
        result = declare("result", return_type, ReturnVar);
    } else {
        result = declare("result", ASRUtils::duplicate_type_with_empty_dims(
            al, return_type, ASR::array_physical_typeType::DescriptorArray, true), Out);
        args.push_back(al, result);
    }
    ASR::ttype_t *type = ASRUtils::extract_type(return_type);
    ASR::expr_t *array = args[0];
    ASR::expr_t *value = args[1];
    ASR::expr_t* dim = args[2];
    ASR::expr_t *mask = args[3];
    ASR::expr_t *back = args[has_mask_present ? 6 : 5];
    // `mask` and `back` may be of any logical kind: combine them with the
    // comparisons in the default one
    auto default_logical = [&](ASR::expr_t *x) {
        return CastingUtil::perform_casting(x, logical, al, loc);
    };
    // `value` has the type and kind in which the elements are compared
    // (see create_FindLoc): convert each element to it
    ASR::ttypeType cmp_type;
    int cmp_kind;
    bool convert_elements = comparison_type(array_elem_type,
        value_elem_type, cmp_type, cmp_kind);
    auto element = [&](ASR::expr_t *item) {
        return convert_elements ? CastingUtil::perform_casting(item,
            make_comparison_type(al, loc, cmp_type, cmp_kind), al, loc) : item;
    };
    if (overload_id < 2) {
        int array_rank = ASRUtils::extract_n_dims_from_ttype(array_type);
        int result_kind = extract_kind_from_ttype_t(type);
        ASR::ttype_t *idx_type = (index_kind == 8) ? int64 : int32;
        auto emit_no_dim_body = [&](bool use_mask, Vec<ASR::stmt_t*> &target_body) {
            Vec<ASR::expr_t*> idx_vars;
            Vec<ASR::stmt_t*> doloop_body;
            b.generate_reduction_intrinsic_stmts_for_scalar_output(
                loc, array, fn_symtab, target_body, idx_vars, doloop_body,
                [&] () {
                    target_body.push_back(al, b.Assignment(result, b.i_t(0, type)));
                }, [&] () {
                    ASR::expr_t *found = b.Eq(element(ArrayItem_02(array, idx_vars)), value);
                    if (use_mask) {
                        ASR::expr_t *mask_elem = mask;
                        if (ASRUtils::is_array(expr_type(mask))) {
                            Vec<ASR::expr_t*> mask_idx;
                            mask_idx.reserve(al, array_rank);
                            for (int d = 0; d < array_rank; d++) {
                                mask_idx.push_back(al, b.Add(
                                    b.Sub(idx_vars[d], b.GetLBound(array, d + 1, index_kind)),
                                    b.GetLBound(mask, d + 1, index_kind)));
                            }
                            mask_elem = ArrayItem_02(mask, mask_idx);
                        }
                        found = b.And(found, default_logical(mask_elem));
                    }
                    std::vector<ASR::stmt_t*> if_body;
                    if_body.reserve(array_rank + 1);
                    for (int d = 0; d < array_rank; d++) {
                        ASR::expr_t *pos = b.Add(
                            b.Sub(idx_vars[d], b.GetLBound(array, d + 1, index_kind)),
                            b.i_t(1, idx_type));
                        if (index_kind != result_kind) {
                            pos = b.i2i_t(pos, type);
                        }
                        if_body.push_back(b.Assignment(
                            b.ArrayItem_01(result, {b.i_t(d + 1, idx_type)}), pos));
                    }
                    if_body.push_back(b.If(b.Not(back), {
                        b.Return()
                    }, {}));
                    doloop_body.push_back(al, b.If(found, if_body, {}));
                }, index_kind);
        };
        if (has_mask_present && overload_id == 1) {
            Vec<ASR::stmt_t*> then_body; then_body.reserve(al, 2);
            Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 2);
            emit_no_dim_body(true, then_body);
            emit_no_dim_body(false, else_body);
            body.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                mask_present, then_body.p, then_body.size(), else_body.p, else_body.size())));
        } else {
            emit_no_dim_body(overload_id == 1, body);
        }
    } else {
        // `dim` is given: result(..) is the first (or with `back` the last)
        // position along `dim` where `array` equals `value` and `mask` is true
        int array_rank = ASRUtils::extract_n_dims_from_ttype(array_type);
        auto emit_with_dim_body = [&](bool use_mask, Vec<ASR::stmt_t*> &target_body) {
            Vec<ASR::expr_t*> idx_vars, target_idx_vars;
            Vec<ASR::stmt_t*> doloop_body;
            int branch_dim = 0;
            b.generate_reduction_intrinsic_stmts_for_array_output(
                loc, array, dim, fn_symtab, target_body, idx_vars, target_idx_vars, doloop_body,
                [&] () {
                    target_body.push_back(al, b.Assignment(result, b.i_t(0, type)));
                }, [&] () {
                    ASR::expr_t *result_ref = array_rank == 1 ? result
                        : ArrayItem_02(result, target_idx_vars);
                    ASR::expr_t *position = idx_vars[branch_dim - 1];
                    if (extract_kind_from_ttype_t(expr_type(position)) != extract_kind_from_ttype_t(type)) {
                        position = b.i2i_t(position, type);
                    }
                    ASR::expr_t *found = b.Eq(element(ArrayItem_02(array, idx_vars)), value);
                    if (use_mask) {
                        found = b.And(found, default_logical(ASRUtils::is_array(expr_type(mask))
                            ? ArrayItem_02(mask, idx_vars) : mask));
                    }
                    doloop_body.push_back(al, b.If(b.And(found,
                        b.Or(default_logical(back), b.Eq(result_ref, b.i_t(0, type)))), {
                        b.Assignment(result_ref, position)
                    }, {}));
                }, index_kind, &branch_dim);
        };
        if (has_mask_present && overload_id == 3) {
            Vec<ASR::stmt_t*> then_body; then_body.reserve(al, 2);
            Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 2);
            emit_with_dim_body(true, then_body);
            emit_with_dim_body(false, else_body);
            body.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                mask_present, then_body.p, then_body.size(), else_body.p, else_body.size())));
        } else {
            emit_with_dim_body(overload_id == 3, body);
        }
    }
    body.push_back(al, b.Return());
    ASR::symbol_t *fn_sym = nullptr;
    if( ASRUtils::expr_intent(result) == ASR::intentType::ReturnVar ) {
        fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
    } else {
        fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
    }
    scope->add_symbol(fn_name, fn_sym);
    if (has_mask_present) {
        Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 7);
        call_args.push_back(al, m_args[0]);
        call_args.push_back(al, m_args[1]);
        call_args.push_back(al, m_args[2]);
        call_args.push_back(al, m_args[3]);
        call_args.push_back(al, m_args[6]);
        call_args.push_back(al, m_args[4]);
        call_args.push_back(al, m_args[5]);
        return b.Call(fn_sym, call_args, return_type, nullptr);
    }
    return b.Call(fn_sym, m_args, return_type, nullptr);
}

} // namespace Findloc

namespace MinVal {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t& x,
            diag::Diagnostics& diagnostics) {
        ArrIntrinsic::verify_args(x, diagnostics, IntrinsicArrayFunctions::MinVal,
            &ArrIntrinsic::verify_array_int_real);
    }

    static inline ASR::expr_t *eval_MinVal(Allocator & al,
        const Location & loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& diag) {
        return ArrIntrinsic::eval_ArrIntrinsic(al, loc, t, args, diag,
            IntrinsicArrayFunctions::MinVal);
    }

    static inline ASR::asr_t* create_MinVal(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args,
            diag::Diagnostics& diag) {
        ASR::ttype_t* array_type = expr_type(args[0]);
        if (!is_integer(*array_type) && !is_real(*array_type) && !is_character(*array_type)) {
            diag.add(diag::Diagnostic("Input to `MinVal` is expected to be of integer, real or character type, but got " +
                type_to_str_fortran_expr(array_type, args[0]),
                diag::Level::Error,
                diag::Stage::Semantic,
                {diag::Label("must be integer, real or character type", { args[0]->base.loc })}));
            return nullptr;
        }
        return ArrIntrinsic::create_ArrIntrinsic(al, loc, args, diag,
            IntrinsicArrayFunctions::MinVal);
    }

    static inline ASR::expr_t* instantiate_MinVal(Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args,
            int64_t overload_id, int index_kind) {
        return ArrIntrinsic::instantiate_ArrIntrinsic(al, loc, scope, arg_types,
            return_type, new_args, overload_id, index_kind, IntrinsicArrayFunctions::MinVal,
            &get_maximum_value_with_given_type, &ASRBuilder::Min);
    }

} // namespace MinVal

namespace MatMul {

    static inline bool& fast_blocked_matmul_flag() {
        static thread_local bool enabled = false;
        return enabled;
    }

    static inline void set_fast_blocked_matmul(bool enabled) {
        fast_blocked_matmul_flag() = enabled;
    }

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 2, "`matmul` intrinsic accepts exactly "
            "two arguments", x.base.base.loc, diagnostics);
        require_impl(x.m_args[0], "`matrix_a` argument of `matmul` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
        require_impl(x.m_args[1], "`matrix_b` argument of `matmul` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
    }

    template <typename T>
    struct is_std_complex : std::false_type {};

    template <typename T>
    struct is_std_complex<std::complex<T>> : std::true_type {};

    static inline bool matmul_arg_foldable(ASR::ttype_t *arg_type,
            ASR::ttype_t *elem_type) {
        ASR::ttype_t *t = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable(arg_type));
        int arg_kind = ASRUtils::extract_kind_from_ttype_t(t);
        int res_kind = ASRUtils::extract_kind_from_ttype_t(elem_type);
        if (is_integer(*t)) {
            return is_integer(*elem_type) ? arg_kind <= res_kind
                : (is_real(*elem_type) || is_complex(*elem_type));
        } else if (is_real(*t)) {
            return (is_real(*elem_type) || is_complex(*elem_type)) &&
                arg_kind <= res_kind;
        } else if (is_complex(*t)) {
            return is_complex(*elem_type) && arg_kind <= res_kind;
        } else if (is_logical(*t)) {
            return is_logical(*elem_type) && arg_kind <= res_kind;
        }
        return false;
    }

    static inline ASR::ArrayConstant_t *matmul_constant_arg(ASR::expr_t *arg) {
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*arg)) {
            arg = ASR::down_cast<ASR::ArrayPhysicalCast_t>(arg)->m_arg;
        }
        arg = ASRUtils::expr_value(arg);
        if (arg && ASR::is_a<ASR::ArrayPhysicalCast_t>(*arg)) {
            arg = ASR::down_cast<ASR::ArrayPhysicalCast_t>(arg)->m_arg;
        }
        if (!arg || !ASR::is_a<ASR::ArrayConstant_t>(*arg)) {
            return nullptr;
        }
        return ASR::down_cast<ASR::ArrayConstant_t>(arg);
    }

    template <typename T>
    static inline bool matmul_element(Allocator &al, ASR::ArrayConstant_t *a,
            int64_t i, T &v) {
        ASR::expr_t *e = ASRUtils::fetch_ArrayConstant_value(al, a, i);
        if (e && ASR::is_a<ASR::ComplexConstructor_t>(*e)) {
            e = ASR::down_cast<ASR::ComplexConstructor_t>(e)->m_value;
        }
        if (!e) return false;
        if constexpr (std::is_same_v<T, bool>) {
            if (!ASR::is_a<ASR::LogicalConstant_t>(*e)) return false;
            v = ASR::down_cast<ASR::LogicalConstant_t>(e)->m_value;
            return true;
        } else {
            if (ASR::is_a<ASR::IntegerConstant_t>(*e)) {
                if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(e)) == 16) {
                    lf_int128 v128 = ASRUtils::extract_int128_value(e);
                    if constexpr (std::is_integral_v<T>) {
                        v = static_cast<T>(lf_i128_to_i64(v128));
                    } else if constexpr (std::is_same_v<T, long double>) {
                        v = lf_i128_to_ld(v128);
                    } else if constexpr (is_std_complex<T>::value) {
                        v = T(static_cast<typename T::value_type>(lf_i128_to_f64(v128)), 0);
                    } else {
                        v = static_cast<T>(lf_i128_to_f64(v128));
                    }
                } else {
                    v = static_cast<T>(ASR::down_cast<ASR::IntegerConstant_t>(e)->m_n);
                }
                return true;
            }
            if constexpr (std::is_same_v<T, long double>) {
                // A real(10) constant holds a host `long double`
                if (ASR::is_a<ASR::RealConstant_t>(*e)) {
                    ASR::RealConstant_t *r = ASR::down_cast<ASR::RealConstant_t>(e);
                    int r_kind = ASRUtils::extract_kind_from_ttype_t(r->m_type);
                    if (r_kind == 10) {
                        v = ASRUtils::real_constant_get_r10(r);
                    } else if (r_kind == 4) {
                        v = static_cast<long double>(static_cast<float>(r->m_r));
                    } else if (r_kind == 8) {
                        v = static_cast<long double>(r->m_r);
                    } else {
                        return false;
                    }
                    return true;
                }
            } else if constexpr (!std::is_integral_v<T>) {
                if (ASR::is_a<ASR::RealConstant_t>(*e)) {
                    ASR::RealConstant_t *r = ASR::down_cast<ASR::RealConstant_t>(e);
                    int r_kind = ASRUtils::extract_kind_from_ttype_t(r->m_type);
                    if (r_kind == 4) {
                        v = static_cast<T>(static_cast<float>(r->m_r));
                    } else {
                        v = static_cast<T>(r->m_r);
                    }
                    return true;
                }
            }
            if constexpr (is_std_complex<T>::value) {
                if (ASR::is_a<ASR::ComplexConstant_t>(*e)) {
                    ASR::ComplexConstant_t *c = ASR::down_cast<ASR::ComplexConstant_t>(e);
                    int c_kind = ASRUtils::extract_kind_from_ttype_t(c->m_type);
                    if (c_kind == 4) {
                        v = T(static_cast<typename T::value_type>(static_cast<float>(c->m_re)),
                            static_cast<typename T::value_type>(static_cast<float>(c->m_im)));
                    } else {
                        v = T(static_cast<typename T::value_type>(c->m_re),
                            static_cast<typename T::value_type>(c->m_im));
                    }
                    return true;
                }
            }
            return false;
        }
    }

    // Sets `s` to `s + x * y` and returns true, or returns false if the
    // product or the sum overflows int64_t.
    static inline bool matmul_checked_fma(int64_t &s, int64_t x, int64_t y) {
        constexpr int64_t max = std::numeric_limits<int64_t>::max();
        constexpr int64_t min = std::numeric_limits<int64_t>::min();
        if (x != 0 && y != 0) {
            bool overflow = x > 0
                ? (y > 0 ? x > max / y : y < min / x)
                : (y > 0 ? x < min / y : y < max / x);
            if (overflow) return false;
        }
        int64_t p = x * y;
        if ((p > 0 && s > max - p) || (p < 0 && s < min - p)) return false;
        s += p;
        return true;
    }

    // Folds `matrix_a` (n x k) times `matrix_b` (k x m), both column major,
    // computing in the precision of the result element type T. A rank 1
    // argument is a 1 x k or a k x 1 matrix. An integer result that
    // overflows T is an error.
    template <typename T>
    static inline ASR::expr_t *eval_MatMul_values(Allocator &al,
            const Location &loc, ASR::ttype_t *return_type,
            ASR::ArrayConstant_t *a, ASR::ArrayConstant_t *b,
            int64_t n, int64_t k, int64_t m, diag::Diagnostics &diag) {
        std::vector<T> va(n * k), vb(k * m);
        T v{};
        for (int64_t i = 0; i < n * k; i++) {
            if (!matmul_element(al, a, i, v)) return nullptr;
            va[i] = v;
        }
        for (int64_t i = 0; i < k * m; i++) {
            if (!matmul_element(al, b, i, v)) return nullptr;
            vb[i] = v;
        }
        ASR::ttype_t *elem_type = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable(return_type));
        std::vector<ASR::expr_t*> values(n * m);
        for (int64_t j = 0; j < m; j++) {
            for (int64_t i = 0; i < n; i++) {
                T s{};
                if constexpr (std::is_integral_v<T> && !std::is_same_v<T, bool>) {
                    // Accumulate exactly and reject a result outside T.
                    int64_t exact = 0;
                    bool fits = true;
                    for (int64_t p = 0; p < k && fits; p++) {
                        fits = matmul_checked_fma(exact,
                            va[i + p * n], vb[p + j * k]);
                    }
                    if (!fits || !integer_fits<T>(exact)) {
                        append_error(diag, "integer overflow in `matmul`: "
                            "the result does not fit in integer(" +
                            std::to_string(sizeof(T)) + ")", loc);
                        return nullptr;
                    }
                    s = static_cast<T>(exact);
                } else {
                    for (int64_t p = 0; p < k; p++) {
                        T x = va[i + p * n], y = vb[p + j * k];
                        if constexpr (std::is_same_v<T, bool>) {
                            s = s || (x && y);
                        } else {
                            s += x * y;
                        }
                    }
                }
                ASR::expr_t *value = nullptr;
                if constexpr (std::is_same_v<T, bool>) {
                    value = EXPR(ASR::make_LogicalConstant_t(al, loc, s, elem_type));
                } else if constexpr (std::is_integral_v<T>) {
                    value = EXPR(ASR::make_IntegerConstant_t(al, loc, s, elem_type));
                } else if constexpr (is_std_complex<T>::value) {
                    value = EXPR(ASRUtils::make_ComplexConstant_util(al, loc,
                        s.real(), s.imag(), elem_type));
                } else if constexpr (std::is_same_v<T, long double>) {
                    value = ASRUtils::make_RealConstant_r10(al, loc, s, elem_type);
                } else {
                    value = ASRUtils::make_RealConstant_util(al, loc, s, elem_type);
                }
                values[i + j * n] = value;
            }
        }
        ASRBuilder builder(al, loc);
        return builder.ArrayConstant(values, elem_type, false, return_type);
    }

    // Reads element `i` of `a` as a binary128 complex number (the imaginary
    // part of an integer or real element is zero). Returns false for an
    // element that is not an integer or a finite kind=16 real or complex.
    static inline bool matmul_kind16_element(Allocator &al,
            ASR::ArrayConstant_t *a, int64_t i, lf_float128 &re,
            lf_float128 &im) {
        ASR::expr_t *e = ASRUtils::fetch_ArrayConstant_value(al, a, i);
        if (e && ASR::is_a<ASR::ComplexConstructor_t>(*e)) {
            e = ASR::down_cast<ASR::ComplexConstructor_t>(e)->m_value;
        }
        if (!e) return false;
        im = _lfortran_f128_from_double(0.0);
        if (ASR::is_a<ASR::IntegerConstant_t>(*e)) {
            re = lf_i128_to_f128(ASRUtils::extract_int128_value(e));
            return true;
        } else if (ASR::is_a<ASR::RealConstant_t>(*e)) {
            int r_kind = ASRUtils::extract_kind_from_ttype_t(expr_type(e));
            if (r_kind == 16) {
                re = ASRUtils::real_expr_get_r16(e);
            } else if (r_kind == 4) {
                re = _lfortran_f128_from_double(static_cast<float>(
                    ASR::down_cast<ASR::RealConstant_t>(e)->m_r));
            } else if (r_kind == 8) {
                re = _lfortran_f128_from_double(
                    ASR::down_cast<ASR::RealConstant_t>(e)->m_r);
            } else {
                return false;
            }
        } else if (ASR::is_a<ASR::ComplexConstant_t>(*e)) {
            ASR::ComplexConstant_t *c = ASR::down_cast<ASR::ComplexConstant_t>(e);
            if (ASRUtils::complex_constant_is_r16(c)) {
                re = ASRUtils::complex_constant_re_r16(c);
                im = ASRUtils::complex_constant_im_r16(c);
            } else {
                int c_kind = ASRUtils::extract_kind_from_ttype_t(c->m_type);
                if (c_kind == 4) {
                    re = _lfortran_f128_from_double(static_cast<float>(c->m_re));
                    im = _lfortran_f128_from_double(static_cast<float>(c->m_im));
                } else if (c_kind == 8) {
                    re = _lfortran_f128_from_double(c->m_re);
                    im = _lfortran_f128_from_double(c->m_im);
                } else {
                    return false;
                }
            }
        } else {
            return false;
        }
        return !_lfortran_f128_isnan(re) && !_lfortran_f128_isinf(re) &&
            !_lfortran_f128_isnan(im) && !_lfortran_f128_isinf(im);
    }

    // Folds `matrix_a` (n x k) times `matrix_b` (k x m) into a real(16) or
    // complex(16) result in binary128, with the operations of the code
    // `instantiate_MatMul` generates: every element is summed over k in
    // increasing order starting from zero, and a complex product is
    // (ac - bd) + (ad + bc)i, a real or integer operand of a complex product
    // having a zero imaginary part. Returns nullptr for a non-finite operand
    // or a NaN result.
    static inline ASR::expr_t *eval_kind16_MatMul_values(Allocator &al,
            const Location &loc, ASR::ttype_t *return_type,
            ASR::ArrayConstant_t *a, ASR::ArrayConstant_t *b,
            int64_t n, int64_t k, int64_t m) {
        ASR::ttype_t *elem_type = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable(return_type));
        bool is_complex = ASRUtils::is_complex(*elem_type);
        std::vector<lf_float128> a_re(n * k), a_im(n * k), b_re(k * m), b_im(k * m);
        for (int64_t i = 0; i < n * k; i++) {
            if (!matmul_kind16_element(al, a, i, a_re[i], a_im[i])) return nullptr;
        }
        for (int64_t i = 0; i < k * m; i++) {
            if (!matmul_kind16_element(al, b, i, b_re[i], b_im[i])) return nullptr;
        }
        std::vector<ASR::expr_t*> values(n * m);
        for (int64_t j = 0; j < m; j++) {
            for (int64_t i = 0; i < n; i++) {
                lf_float128 s_re = _lfortran_f128_from_double(0.0);
                lf_float128 s_im = _lfortran_f128_from_double(0.0);
                for (int64_t p = 0; p < k; p++) {
                    int64_t ia = i + p * n, ib = p + j * k;
                    if (is_complex) {
                        lf_float128 ac = _lfortran_f128_mul(a_re[ia], b_re[ib]);
                        lf_float128 bd = _lfortran_f128_mul(a_im[ia], b_im[ib]);
                        lf_float128 ad = _lfortran_f128_mul(a_re[ia], b_im[ib]);
                        lf_float128 bc = _lfortran_f128_mul(a_im[ia], b_re[ib]);
                        s_re = _lfortran_f128_add(s_re, _lfortran_f128_sub(ac, bd));
                        s_im = _lfortran_f128_add(s_im, _lfortran_f128_add(ad, bc));
                    } else {
                        s_re = _lfortran_f128_add(s_re,
                            _lfortran_f128_mul(a_re[ia], b_re[ib]));
                    }
                }
                if (_lfortran_f128_isnan(s_re) || _lfortran_f128_isnan(s_im)) return nullptr;
                values[i + j * n] = is_complex
                    ? ASRUtils::make_ComplexConstant_r16(al, loc, s_re, s_im, elem_type)
                    : ASRUtils::make_RealConstant_r16(al, loc, s_re, elem_type);
            }
        }
        ASRBuilder builder(al, loc);
        return builder.ArrayConstant(values, elem_type, false, return_type);
    }

    static inline ASR::expr_t *eval_MatMul(Allocator &al,
        const Location &loc, ASR::ttype_t *return_type, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& diag) {
        ASR::ttype_t *elem_type = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable(return_type));
        ASR::ArrayConstant_t *consts[2];
        int64_t shape[2][2];
        for (int i = 0; i < 2; i++) {
            ASR::ttype_t *arg_type = expr_type(args[i]);
            if (!matmul_arg_foldable(arg_type, elem_type)) return nullptr;
            consts[i] = matmul_constant_arg(args[i]);
            if (!consts[i]) return nullptr;
            ASR::dimension_t *dims = nullptr;
            int rank = checked_integer_cast<int>(
                extract_dimensions_from_ttype(arg_type, dims));
            int64_t lengths[2] = {1, 1};
            for (int d = 0; d < rank; d++) {
                if (!dims[d].m_length || !ASRUtils::extract_value(
                        ASRUtils::expr_value(dims[d].m_length), lengths[d])) {
                    return nullptr;
                }
            }
            if (rank == 1) {
                // A vector `matrix_a` is a row, a vector `matrix_b` a column.
                shape[i][0] = i == 0 ? 1 : lengths[0];
                shape[i][1] = i == 0 ? lengths[0] : 1;
            } else {
                shape[i][0] = lengths[0];
                shape[i][1] = lengths[1];
            }
            if (ASRUtils::get_fixed_size_of_array(consts[i]->m_type) !=
                    shape[i][0] * shape[i][1]) {
                return nullptr;
            }
        }
        int64_t n = shape[0][0], k = shape[0][1], m = shape[1][1];
        if (shape[1][0] != k) return nullptr;
        int kind = ASRUtils::extract_kind_from_ttype_t(elem_type);
        if (is_logical(*elem_type)) {
            return eval_MatMul_values<bool>(al, loc, return_type,
                consts[0], consts[1], n, k, m, diag);
        } else if (is_integer(*elem_type) && kind == 1) {
            return eval_MatMul_values<int8_t>(al, loc, return_type,
                consts[0], consts[1], n, k, m, diag);
        } else if (is_integer(*elem_type) && kind == 2) {
            return eval_MatMul_values<int16_t>(al, loc, return_type,
                consts[0], consts[1], n, k, m, diag);
        } else if (is_integer(*elem_type) && kind == 4) {
            return eval_MatMul_values<int32_t>(al, loc, return_type,
                consts[0], consts[1], n, k, m, diag);
        } else if (is_integer(*elem_type) && kind == 8) {
            return eval_MatMul_values<int64_t>(al, loc, return_type,
                consts[0], consts[1], n, k, m, diag);
        } else if (is_integer(*elem_type) && kind == 16) {
            std::vector<lf_int128> va(n * k), vb(k * m);
            for (int64_t i = 0; i < n * k; i++) {
                ASR::expr_t *ea = ASRUtils::fetch_ArrayConstant_value(al, consts[0], i);
                if (!ea || !ASR::is_a<ASR::IntegerConstant_t>(*ea)) return nullptr;
                va[i] = ASRUtils::extract_int128_value(ea);
            }
            for (int64_t i = 0; i < k * m; i++) {
                ASR::expr_t *eb = ASRUtils::fetch_ArrayConstant_value(al, consts[1], i);
                if (!eb || !ASR::is_a<ASR::IntegerConstant_t>(*eb)) return nullptr;
                vb[i] = ASRUtils::extract_int128_value(eb);
            }
            std::vector<ASR::expr_t*> values(n * m);
            for (int64_t j = 0; j < m; j++) {
                for (int64_t i = 0; i < n; i++) {
                    lf_int128 s = lf_i128_zero();
                    for (int64_t p = 0; p < k; p++) {
                        s = lf_i128_add(s, lf_i128_mul(va[i + p * n], vb[p + j * k]));
                    }
                    values[i + j * n] = ASRUtils::make_IntegerConstant_i16(al, loc, s, elem_type);
                }
            }
            ASRBuilder builder(al, loc);
            return builder.ArrayConstant(values, elem_type, false, return_type);
        } else if (is_real(*elem_type) && kind == 4) {
            return eval_MatMul_values<float>(al, loc, return_type,
                consts[0], consts[1], n, k, m, diag);
        } else if (is_real(*elem_type) && kind == 8) {
            return eval_MatMul_values<double>(al, loc, return_type,
                consts[0], consts[1], n, k, m, diag);
        } else if (is_real(*elem_type) && kind == 10) {
            return eval_MatMul_values<long double>(al, loc, return_type,
                consts[0], consts[1], n, k, m, diag);
        } else if (is_complex(*elem_type) && kind == 4) {
            return eval_MatMul_values<std::complex<float>>(al, loc, return_type,
                consts[0], consts[1], n, k, m, diag);
        } else if (is_complex(*elem_type) && kind == 8) {
            return eval_MatMul_values<std::complex<double>>(al, loc, return_type,
                consts[0], consts[1], n, k, m, diag);
        } else if ((is_real(*elem_type) || is_complex(*elem_type)) && kind == 16) {
            return eval_kind16_MatMul_values(al, loc, return_type,
                consts[0], consts[1], n, k, m);
        }
        // Other kinds are not folded at compile time.
        return nullptr;
    }

    static inline ASR::asr_t* create_MatMul(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args,
            diag::Diagnostics& diag) {
        ASR::expr_t *matrix_a = args[0], *matrix_b = args[1];
        ASR::ttype_t *type_a = expr_type(matrix_a);
        ASR::ttype_t *type_b = expr_type(matrix_b);
        ASR::ttype_t *ret_type = nullptr;
        bool matrix_a_numeric = is_integer(*type_a) ||
                                is_real(*type_a) ||
                                is_complex(*type_a);
        bool matrix_a_logical = is_logical(*type_a);
        bool matrix_b_numeric = is_integer(*type_b) ||
                                is_real(*type_b) ||
                                is_complex(*type_b);
        bool matrix_b_logical = is_logical(*type_b);
        if ( !matrix_a_numeric && !matrix_a_logical ) {
            append_error(diag, "The argument `matrix_a` in `matmul` must be of type Integer, "
                "Real, Complex or Logical", matrix_a->base.loc);
            return nullptr;
        } else if ( matrix_a_numeric ) {
            if( !matrix_b_numeric ) {
                append_error(diag, "The argument `matrix_b` in `matmul` must be of type "
                    "Integer, Real or Complex if first matrix is of numeric "
                    "type", matrix_b->base.loc);
                    return nullptr;
            }
        } else {
            if( !matrix_b_logical ) {
                append_error(diag, "The argument `matrix_b` in `matmul` must be of type Logical"
                    " if first matrix is of Logical type", matrix_b->base.loc);
                return nullptr;
            }
        }
        ret_type = ArrIntrinsic::promoted_product_element_type(al, loc, type_a, type_b);
        ASR::dimension_t* matrix_a_dims = nullptr;
        ASR::dimension_t* matrix_b_dims = nullptr;
        int matrix_a_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_a, matrix_a_dims));
        int matrix_b_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_b, matrix_b_dims));
        if ( matrix_a_rank != 1 && matrix_a_rank != 2 ) {
            append_error(diag, "`matmul` accepts arrays of rank 1 or 2 only, provided an array "
                "with rank, " + std::to_string(matrix_a_rank), matrix_a->base.loc);
            return nullptr;
        } else if ( matrix_b_rank != 1 && matrix_b_rank != 2 ) {
            append_error(diag, "`matmul` accepts arrays of rank 1 or 2 only, provided an array "
                "with rank, " + std::to_string(matrix_b_rank), matrix_b->base.loc);
            return nullptr;
        }

        ASRBuilder b(al, loc);
        Vec<ASR::dimension_t> result_dims; result_dims.reserve(al, 1);
        int overload_id = -1;
        if (matrix_a_rank == 1 && matrix_b_rank == 2) {
            overload_id = 1;
            if (!dimension_expr_equal(matrix_a_dims[0].m_length,
                    matrix_b_dims[0].m_length)) {
                int matrix_a_dim_1 = -1, matrix_b_dim_1 = -1;
                extract_value(matrix_a_dims[0].m_length, matrix_a_dim_1);
                extract_value(matrix_b_dims[0].m_length, matrix_b_dim_1);
                if (matrix_a_dim_1 != -1 && matrix_b_dim_1 != -1) {
                    append_error(diag, "The argument `matrix_b` must be of dimension "
                        + std::to_string(matrix_a_dim_1) + ", provided an array "
                        "with dimension " + std::to_string(matrix_b_dim_1) +
                        " in `matrix_b('n', m)`", matrix_b->base.loc);
                    return nullptr;
                }
            }
            result_dims.push_back(al, ArrIntrinsic::result_dim(b,
                matrix_b_dims[1].m_length));
        } else if (matrix_a_rank == 2) {
            overload_id = 2;
            if (!dimension_expr_equal(matrix_a_dims[1].m_length,
                    matrix_b_dims[0].m_length)) {
                int matrix_a_dim_2 = -1, matrix_b_dim_1 = -1;
                extract_value(matrix_a_dims[1].m_length, matrix_a_dim_2);
                extract_value(matrix_b_dims[0].m_length, matrix_b_dim_1);
                if (matrix_a_dim_2 != -1 && matrix_b_dim_1 != -1) {
                    std::string err_dims = "('n', m)";
                    if (matrix_b_rank == 1) err_dims = "('n')";
                    append_error(diag, "The argument `matrix_b` must be of dimension "
                        + std::to_string(matrix_a_dim_2) + ", provided an array "
                        "with dimension " + std::to_string(matrix_b_dim_1) +
                        " in matrix_b" + err_dims, matrix_b->base.loc);
                    return nullptr;
                }
            }
            result_dims.push_back(al, ArrIntrinsic::result_dim(b,
                matrix_a_dims[0].m_length));
            if (matrix_b_rank == 2) {
                overload_id = 3;
                result_dims.push_back(al, ArrIntrinsic::result_dim(b,
                    matrix_b_dims[1].m_length));
            }
        } else {
            append_error(diag, "The argument `matrix_b` in `matmul` must be of rank 2, "
                "provided an array with rank, " + std::to_string(matrix_b_rank),
                matrix_b->base.loc);
            return nullptr;
        }
        ret_type = ASRUtils::duplicate_type(al, ret_type, &result_dims);
        ASR::expr_t *value = eval_MatMul(al, loc, ret_type, args, diag);
        return make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::MatMul),
            args.p, args.n, overload_id, ret_type, value);
    }

    static inline ASR::expr_t *instantiate_MatMul(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &m_args, int64_t overload_id,
            int /*index_kind*/) {
        /*
         *    2 x 3          3 x 2          2 x 2
         *   ------▶
         * [ 1, 2, 3 ]  *  [ 1, 2 ] │  =  [ 14, 20 ]
         * [ 2, 3, 4 ]     │ 2, 3 │ │     [ 20, 29 ]
         *                 [ 3, 4 ] ▼
         */
        declare_basic_variables("_lcompilers_matmul");
        fill_func_arg("matrix_a_m", duplicate_type_with_empty_dims(al, arg_types[0]));
        fill_func_arg("matrix_b_m", duplicate_type_with_empty_dims(al, arg_types[1]));
        ASR::ttype_t* return_type_ = return_type;
        bool is_allocatable = ASRUtils::is_allocatable(return_type);
        Vec<ASR::dimension_t> empty_dims;
        int result_dims = 2;
        if( overload_id == 1 || overload_id == 2 ) {
            result_dims = 1;
        }
        empty_dims.reserve(al, result_dims);
        for( int idim = 0; idim < result_dims; idim++ ) {
            ASR::dimension_t empty_dim;
            empty_dim.loc = loc;
            empty_dim.m_start = nullptr;
            empty_dim.m_length = nullptr;
            empty_dims.push_back(al, empty_dim);
        }
        return_type_ = ASRUtils::make_Array_t_util(al, loc,
            ASRUtils::extract_type(return_type_), empty_dims.p, empty_dims.size());
        if( is_allocatable ) {
            return_type_ = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc, return_type_));
        }

        ASR::expr_t *result = declare("result", return_type_, Out);
        args.push_back(al, result);
        ASR::expr_t *i = declare("i", int32, Local);
        ASR::expr_t *j = declare("j", int32, Local);
        ASR::expr_t *k = declare("k", int32, Local);
        ASR::dimension_t* matrix_a_dims = nullptr;
        ASR::dimension_t* matrix_b_dims = nullptr;
        extract_dimensions_from_ttype(arg_types[0], matrix_a_dims);
        extract_dimensions_from_ttype(arg_types[1], matrix_b_dims);
        ASR::expr_t *res_ref, *a_ref, *b_ref, *a_lbound, *b_lbound;
        ASR::expr_t *dim_mismatch_check, *a_ubound, *b_ubound;
        bool trans_a = (overload_id == 5 || overload_id == 6);
        bool trans_b = (overload_id == 4 || overload_id == 6);
        int64_t a_m_dim = trans_a ? 2 : 1;
        int64_t a_k_dim = trans_a ? 1 : 2;
        int64_t b_k_dim = trans_b ? 2 : 1;
        int64_t b_n_dim = trans_b ? 1 : 2;
        dim_mismatch_check = b.Eq(b.GetUBound(args[0], a_k_dim), b.GetUBound(args[1], b_k_dim));
        a_lbound = b.GetLBound(args[0], a_m_dim); a_ubound = b.GetUBound(args[0], a_m_dim);
        b_lbound = b.GetLBound(args[1], b_n_dim); b_ubound = b.GetUBound(args[1], b_n_dim);
        std::string assert_msg = "'MatMul' intrinsic dimension mismatch: "
            "please make sure the dimensions are ";
        Vec<ASR::dimension_t> alloc_dims; alloc_dims.reserve(al, 1);
        if ( overload_id == 1 ) {
            // r(j) = r(j) + a(k) * b(k, j)
            res_ref = b.ArrayItem_01(result,  {j});
            a_ref   = b.ArrayItem_01(args[0], {k});
            b_ref   = b.ArrayItem_01(args[1], {k, j});
            a_ubound = a_lbound;
            alloc_dims.push_back(al, b.set_dim(b.GetLBound(args[1], 2), b.GetUBound(args[1], 2)));
            dim_mismatch_check = b.Eq(b.GetUBound(args[0], 1), b.GetUBound(args[1], 1));
            assert_msg += "`matrix_a(k)` and `matrix_b(k, j)`";
        } else if ( overload_id == 2 ) {
            // r(i) = r(i) + a(i, k) * b(k)
            res_ref = b.ArrayItem_01(result,  {i});
            a_ref   = b.ArrayItem_01(args[0], {i, k});
            b_ref   = b.ArrayItem_01(args[1], {k});
            b_ubound = b_lbound = b.GetLBound(args[1], 1);
            alloc_dims.push_back(al, b.set_dim(b.GetLBound(args[0], 1), b.GetUBound(args[0], 1)));
            assert_msg += "`matrix_a(i, k)` and `matrix_b(k)`";
        } else {
            // r(i, j) = r(i, j) + a_op(i, k) * b_op(k, j)
            res_ref = b.ArrayItem_01(result,  {i, j});
            a_ref   = trans_a ? b.ArrayItem_01(args[0], {k, i}) : b.ArrayItem_01(args[0], {i, k});
            b_ref   = trans_b ? b.ArrayItem_01(args[1], {j, k}) : b.ArrayItem_01(args[1], {k, j});
            alloc_dims.push_back(al, b.set_dim(b.GetLBound(args[0], a_m_dim), b.GetUBound(args[0], a_m_dim)));
            alloc_dims.push_back(al, b.set_dim(b.GetLBound(args[1], b_n_dim), b.GetUBound(args[1], b_n_dim)));
            assert_msg += "`matrix_a(i, k)` and `matrix_b(k, j)`";
        }
        // Note: allocation/reallocation for allocatable results is handled by
        // the assignment pass based on the --realloc-lhs-arrays flag, not here.
        body.push_back(al, STMT(ASR::make_Assert_t(al, loc, dim_mismatch_check,
            EXPR(ASR::make_StringConstant_t(al, loc, s2c(al, assert_msg),
            character(assert_msg.size()))))));
        // Every loop below runs over the bounds of the dimensions it indexes
        // and the assertion checks that the contracted dimensions agree, so
        // the elements of the operands need no bounds checks.
        ASR::down_cast<ASR::ArrayItem_t>(a_ref)->m_in_bounds = true;
        ASR::down_cast<ASR::ArrayItem_t>(b_ref)->m_in_bounds = true;
        ASR::ttype_t *elem_res_type = ASRUtils::extract_type(return_type);
        ASR::stmt_t *load_b_elem = nullptr;
        if ( overload_id != 1 ) {
            // `matrix_b(k, j)` does not depend on the innermost index `i`
            ASR::expr_t *b_elem = declare("b_elem",
                ASRUtils::duplicate_type(al, elem_res_type), Local);
            load_b_elem = b.Assignment(b_elem,
                ArrIntrinsic::cast_element_to_type(al, loc, b_ref, elem_res_type));
            b_ref = b_elem;
        } else {
            b_ref = ArrIntrinsic::cast_element_to_type(al, loc, b_ref, elem_res_type);
        }
        a_ref = ArrIntrinsic::cast_element_to_type(al, loc, a_ref, elem_res_type);
        ASR::expr_t *mul_value;
        if (is_logical(*elem_res_type)) {
            mul_value = b.And(a_ref, b_ref);
        } else {
            mul_value = b.Mul(a_ref, b_ref);
        }
        if ( overload_id == 1 ) {
            // Each element is a dot product over a column of `matrix_b`,
            // accumulated in a scalar local and stored once.
            ASR::expr_t *acc = declare("acc",
                ASRUtils::duplicate_type(al, expr_type(res_ref)), Local);
            ASR::stmt_t *init_stmt = nullptr;
            ASR::stmt_t *update_stmt = nullptr;
            if (is_logical(*expr_type(res_ref))) {
                init_stmt = b.Assignment(acc, b.bool_t(false, expr_type(res_ref)));
                update_stmt = b.Assignment(acc, b.Or(acc, mul_value));
            } else {
                init_stmt = b.Assign_Constant(acc, 0);
                update_stmt = b.Assignment(acc, b.Add(acc, mul_value));
            }
            body.push_back(al, b.DoLoop(i, a_lbound, a_ubound, {
                b.DoLoop(j, b_lbound, b_ubound, {
                    init_stmt,
                    b.DoLoop(k, b.GetLBound(args[1], 1), b.GetUBound(args[1], 1), {
                        update_stmt
                    }),
                    b.Assignment(res_ref, acc),
                })
            }));
        } else if ( fast_blocked_matmul_flag() && (overload_id == 3 || overload_id == 4) && !is_logical(*elem_res_type) ) {
            // 4x4 register-blocked 2D x 2D matmul (A*B and fused A*B^T):
            // processes 4 columns of `result` and 4 k-steps per inner `i` sweep,
            // reusing loaded columns of `matrix_a` 4x and cutting `result`
            // load/store traffic by 4x while preserving exact k-summation order.
            ASR::expr_t *m_lb = declare("m_lb", int32, Local);
            ASR::expr_t *m_ub = declare("m_ub", int32, Local);
            ASR::expr_t *n_lb = declare("n_lb", int32, Local);
            ASR::expr_t *n_ub = declare("n_ub", int32, Local);
            ASR::expr_t *k_lb = declare("k_lb", int32, Local);
            ASR::expr_t *k_ub = declare("k_ub", int32, Local);
            ASR::expr_t *n_ub4 = declare("n_ub4", int32, Local);
            ASR::expr_t *k_ub4 = declare("k_ub4", int32, Local);
            ASR::expr_t *j_rem = declare("j_rem", int32, Local);
            ASR::expr_t *k_rem = declare("k_rem", int32, Local);
            ASR::expr_t *c1 = b.i32(1), *c2 = b.i32(2), *c3 = b.i32(3), *c4 = b.i32(4);

            body.push_back(al, b.Assignment(m_lb, b.GetLBound(args[0], 1)));
            body.push_back(al, b.Assignment(m_ub, b.GetUBound(args[0], 1)));
            body.push_back(al, b.Assignment(n_lb, b.GetLBound(args[1], b_n_dim)));
            body.push_back(al, b.Assignment(n_ub, b.GetUBound(args[1], b_n_dim)));
            body.push_back(al, b.Assignment(k_lb, b.GetLBound(args[1], b_k_dim)));
            body.push_back(al, b.Assignment(k_ub, b.GetUBound(args[1], b_k_dim)));
            body.push_back(al, b.Assignment(n_ub4, b.Sub(n_ub, c3)));
            body.push_back(al, b.Assignment(k_ub4, b.Sub(k_ub, c3)));
            body.push_back(al, b.Assignment(j_rem, n_lb));

            auto inb_item = [&](ASR::expr_t *arr, ASR::expr_t *idx1, ASR::expr_t *idx2) {
                ASR::expr_t *it = b.ArrayItem_01(arr, {idx1, idx2});
                ASR::down_cast<ASR::ArrayItem_t>(it)->m_in_bounds = true;
                return it;
            };
            auto load_cast = [&](ASR::expr_t *arr, ASR::expr_t *idx1, ASR::expr_t *idx2) {
                return ArrIntrinsic::cast_element_to_type(
                    al, loc, inb_item(arr, idx1, idx2), elem_res_type);
            };
            auto load_b = [&](ASR::expr_t *ki, ASR::expr_t *ji) {
                return trans_b ? load_cast(args[1], ji, ki) : load_cast(args[1], ki, ji);
            };

            ASR::expr_t *a_s[4];
            for (int r = 0; r < 4; r++) {
                a_s[r] = declare("a_s" + std::to_string(r),
                    ASRUtils::duplicate_type(al, elem_res_type), Local);
            }
            ASR::expr_t *b_s[4][4];
            for (int kr = 0; kr < 4; kr++) {
                for (int jr = 0; jr < 4; jr++) {
                    b_s[kr][jr] = declare("b_s" + std::to_string(kr) + std::to_string(jr),
                        ASRUtils::duplicate_type(al, elem_res_type), Local);
                }
            }

            ASR::expr_t *j_idx[4] = {j, b.Add(j, c1), b.Add(j, c2), b.Add(j, c3)};
            ASR::expr_t *k_idx[4] = {k, b.Add(k, c1), b.Add(k, c2), b.Add(k, c3)};

            // 1) Main j-blocked loop (4 columns of result at a time)
            std::vector<ASR::stmt_t*> j4_init;
            for (int jr = 0; jr < 4; jr++) {
                j4_init.push_back(b.Assign_Constant(inb_item(result, i, j_idx[jr]), 0));
            }
            std::vector<ASR::stmt_t*> k4_j4_body;
            for (int kr = 0; kr < 4; kr++) {
                for (int jr = 0; jr < 4; jr++) {
                    k4_j4_body.push_back(b.Assignment(b_s[kr][jr],
                        load_b(k_idx[kr], j_idx[jr])));
                }
            }
            std::vector<ASR::stmt_t*> i_k4_j4;
            for (int kr = 0; kr < 4; kr++) {
                i_k4_j4.push_back(b.Assignment(a_s[kr], load_cast(args[0], i, k_idx[kr])));
            }
            for (int jr = 0; jr < 4; jr++) {
                ASR::expr_t *acc = inb_item(result, i, j_idx[jr]);
                for (int kr = 0; kr < 4; kr++) {
                    acc = b.Add(acc, b.Mul(a_s[kr], b_s[kr][jr]));
                }
                i_k4_j4.push_back(b.Assignment(inb_item(result, i, j_idx[jr]), acc));
            }
            k4_j4_body.push_back(b.DoLoop(i, m_lb, m_ub, i_k4_j4));
            k4_j4_body.push_back(b.Assignment(k_rem, b.Add(k, c4)));

            std::vector<ASR::stmt_t*> k1_j4_body;
            for (int jr = 0; jr < 4; jr++) {
                k1_j4_body.push_back(b.Assignment(b_s[0][jr], load_b(k, j_idx[jr])));
            }
            std::vector<ASR::stmt_t*> i_k1_j4;
            i_k1_j4.push_back(b.Assignment(a_s[0], load_cast(args[0], i, k)));
            for (int jr = 0; jr < 4; jr++) {
                i_k1_j4.push_back(b.Assignment(inb_item(result, i, j_idx[jr]),
                    b.Add(inb_item(result, i, j_idx[jr]), b.Mul(a_s[0], b_s[0][jr]))));
            }
            k1_j4_body.push_back(b.DoLoop(i, m_lb, m_ub, i_k1_j4));

            body.push_back(al, b.DoLoop(j, n_lb, n_ub4, {
                b.DoLoop(i, m_lb, m_ub, j4_init),
                b.Assignment(k_rem, k_lb),
                b.DoLoop(k, k_lb, k_ub4, k4_j4_body, c4),
                b.DoLoop(k, k_rem, k_ub, k1_j4_body),
                b.Assignment(j_rem, b.Add(j, c4))
            }, c4));

            // 2) Tail j loop (remaining 0..3 columns)
            std::vector<ASR::stmt_t*> k4_j1_body;
            for (int kr = 0; kr < 4; kr++) {
                k4_j1_body.push_back(b.Assignment(b_s[kr][0], load_b(k_idx[kr], j)));
            }
            ASR::expr_t *acc1 = inb_item(result, i, j);
            for (int kr = 0; kr < 4; kr++) {
                acc1 = b.Add(acc1, b.Mul(load_cast(args[0], i, k_idx[kr]), b_s[kr][0]));
            }
            k4_j1_body.push_back(b.DoLoop(i, m_lb, m_ub, {
                b.Assignment(inb_item(result, i, j), acc1)
            }));
            k4_j1_body.push_back(b.Assignment(k_rem, b.Add(k, c4)));

            body.push_back(al, b.DoLoop(j, j_rem, n_ub, {
                b.DoLoop(i, m_lb, m_ub, {
                    b.Assign_Constant(inb_item(result, i, j), 0)
                }),
                b.Assignment(k_rem, k_lb),
                b.DoLoop(k, k_lb, k_ub4, k4_j1_body, c4),
                b.DoLoop(k, k_rem, k_ub, {
                    b.Assignment(b_s[0][0], load_b(k, j)),
                    b.DoLoop(i, m_lb, m_ub, {
                        b.Assignment(inb_item(result, i, j),
                            b.Add(inb_item(result, i, j),
                                b.Mul(load_cast(args[0], i, k), b_s[0][0])))
                    })
                })
            }));
        } else if ( fast_blocked_matmul_flag() && (overload_id == 5 || overload_id == 6) && !is_logical(*elem_res_type) ) {
            // Fused A^T * B (overload 5) and A^T * B^T (overload 6):
            // A(:, i) is contiguous along k, and for overload 4 B(:, j) is also
            // contiguous along k. Compute a 4x4 register-blocked dot-product tile
            // (16 scalar accumulators) so each column of A and B is reused 4x and
            // result(i..i+3, j..j+3) is stored once per tile.
            ASR::expr_t *m_lb = declare("m_lb", int32, Local);
            ASR::expr_t *m_ub = declare("m_ub", int32, Local);
            ASR::expr_t *n_lb = declare("n_lb", int32, Local);
            ASR::expr_t *n_ub = declare("n_ub", int32, Local);
            ASR::expr_t *k_lb = declare("k_lb", int32, Local);
            ASR::expr_t *k_ub = declare("k_ub", int32, Local);
            ASR::expr_t *m_ub4 = declare("m_ub4", int32, Local);
            ASR::expr_t *n_ub4 = declare("n_ub4", int32, Local);
            ASR::expr_t *i_rem = declare("i_rem", int32, Local);
            ASR::expr_t *j_rem = declare("j_rem", int32, Local);
            ASR::expr_t *c1 = b.i32(1), *c2 = b.i32(2), *c3 = b.i32(3), *c4 = b.i32(4);

            body.push_back(al, b.Assignment(m_lb, b.GetLBound(args[0], 2)));
            body.push_back(al, b.Assignment(m_ub, b.GetUBound(args[0], 2)));
            body.push_back(al, b.Assignment(n_lb, b.GetLBound(args[1], b_n_dim)));
            body.push_back(al, b.Assignment(n_ub, b.GetUBound(args[1], b_n_dim)));
            body.push_back(al, b.Assignment(k_lb, b.GetLBound(args[1], b_k_dim)));
            body.push_back(al, b.Assignment(k_ub, b.GetUBound(args[1], b_k_dim)));
            body.push_back(al, b.Assignment(m_ub4, b.Sub(m_ub, c3)));
            body.push_back(al, b.Assignment(n_ub4, b.Sub(n_ub, c3)));
            body.push_back(al, b.Assignment(j_rem, n_lb));

            auto inb_item = [&](ASR::expr_t *arr, ASR::expr_t *idx1, ASR::expr_t *idx2) {
                ASR::expr_t *it = b.ArrayItem_01(arr, {idx1, idx2});
                ASR::down_cast<ASR::ArrayItem_t>(it)->m_in_bounds = true;
                return it;
            };
            auto load_cast = [&](ASR::expr_t *arr, ASR::expr_t *idx1, ASR::expr_t *idx2) {
                return ArrIntrinsic::cast_element_to_type(
                    al, loc, inb_item(arr, idx1, idx2), elem_res_type);
            };
            auto load_b = [&](ASR::expr_t *ki, ASR::expr_t *ji) {
                return trans_b ? load_cast(args[1], ji, ki) : load_cast(args[1], ki, ji);
            };

            ASR::expr_t *a_s[4], *b_s[4], *c_s[4][4];
            for (int r = 0; r < 4; r++) {
                a_s[r] = declare("at_s" + std::to_string(r),
                    ASRUtils::duplicate_type(al, elem_res_type), Local);
                b_s[r] = declare("bt_s" + std::to_string(r),
                    ASRUtils::duplicate_type(al, elem_res_type), Local);
                for (int jr = 0; jr < 4; jr++) {
                    c_s[r][jr] = declare("ct_s" + std::to_string(r) + std::to_string(jr),
                        ASRUtils::duplicate_type(al, elem_res_type), Local);
                }
            }

            ASR::expr_t *i_idx[4] = {i, b.Add(i, c1), b.Add(i, c2), b.Add(i, c3)};
            ASR::expr_t *j_idx[4] = {j, b.Add(j, c1), b.Add(j, c2), b.Add(j, c3)};

            // Main 4x4 (i, j) tile
            std::vector<ASR::stmt_t*> ij44_body;
            for (int ir = 0; ir < 4; ir++) {
                for (int jr = 0; jr < 4; jr++) {
                    ij44_body.push_back(b.Assign_Constant(c_s[ir][jr], 0));
                }
            }
            std::vector<ASR::stmt_t*> k44_body;
            for (int ir = 0; ir < 4; ir++) {
                k44_body.push_back(b.Assignment(a_s[ir], load_cast(args[0], k, i_idx[ir])));
            }
            for (int jr = 0; jr < 4; jr++) {
                k44_body.push_back(b.Assignment(b_s[jr], load_b(k, j_idx[jr])));
            }
            for (int jr = 0; jr < 4; jr++) {
                for (int ir = 0; ir < 4; ir++) {
                    k44_body.push_back(b.Assignment(c_s[ir][jr],
                        b.Add(c_s[ir][jr], b.Mul(a_s[ir], b_s[jr]))));
                }
            }
            ij44_body.push_back(b.DoLoop(k, k_lb, k_ub, k44_body));
            for (int jr = 0; jr < 4; jr++) {
                for (int ir = 0; ir < 4; ir++) {
                    ij44_body.push_back(b.Assignment(inb_item(result, i_idx[ir], j_idx[jr]), c_s[ir][jr]));
                }
            }
            ij44_body.push_back(b.Assignment(i_rem, b.Add(i, c4)));

            // Tail i (1 x 4) for j-blocked columns
            std::vector<ASR::stmt_t*> ij14_body;
            for (int jr = 0; jr < 4; jr++) {
                ij14_body.push_back(b.Assign_Constant(c_s[0][jr], 0));
            }
            std::vector<ASR::stmt_t*> k14_body;
            k14_body.push_back(b.Assignment(a_s[0], load_cast(args[0], k, i)));
            for (int jr = 0; jr < 4; jr++) {
                k14_body.push_back(b.Assignment(c_s[0][jr],
                    b.Add(c_s[0][jr], b.Mul(a_s[0], load_b(k, j_idx[jr])))));
            }
            ij14_body.push_back(b.DoLoop(k, k_lb, k_ub, k14_body));
            for (int jr = 0; jr < 4; jr++) {
                ij14_body.push_back(b.Assignment(inb_item(result, i, j_idx[jr]), c_s[0][jr]));
            }

            body.push_back(al, b.DoLoop(j, n_lb, n_ub4, {
                b.Assignment(i_rem, m_lb),
                b.DoLoop(i, m_lb, m_ub4, ij44_body, c4),
                b.DoLoop(i, i_rem, m_ub, ij14_body),
                b.Assignment(j_rem, b.Add(j, c4))
            }, c4));

            // Tail j (0..3 remaining columns)
            body.push_back(al, b.DoLoop(j, j_rem, n_ub, {
                b.DoLoop(i, m_lb, m_ub, {
                    b.Assign_Constant(c_s[0][0], 0),
                    b.DoLoop(k, k_lb, k_ub, {
                        b.Assignment(c_s[0][0],
                            b.Add(c_s[0][0],
                                b.Mul(load_cast(args[0], k, i), load_b(k, j))))
                    }),
                    b.Assignment(inb_item(result, i, j), c_s[0][0])
                })
            }));
        } else if ( (overload_id == 5 || overload_id == 6) && !is_logical(*elem_res_type) ) {
            // Compact fused A^T * B / A^T * B^T (non-fast mode):
            // each element is a dot product over k, accumulated in a scalar.
            ASR::expr_t *acc = declare("acc",
                ASRUtils::duplicate_type(al, expr_type(res_ref)), Local);
            ASR::expr_t *a_el = ArrIntrinsic::cast_element_to_type(
                al, loc, b.ArrayItem_01(args[0], {k, i}), elem_res_type);
            ASR::expr_t *b_el = ArrIntrinsic::cast_element_to_type(
                al, loc, trans_b ? b.ArrayItem_01(args[1], {j, k})
                                 : b.ArrayItem_01(args[1], {k, j}), elem_res_type);
            body.push_back(al, b.DoLoop(j, b_lbound, b_ubound, {
                b.DoLoop(i, a_lbound, a_ubound, {
                    b.Assign_Constant(acc, 0),
                    b.DoLoop(k, b.GetLBound(args[1], b_k_dim), b.GetUBound(args[1], b_k_dim), {
                        b.Assignment(acc, b.Add(acc, b.Mul(a_el, b_el)))
                    }),
                    b.Assignment(res_ref, acc)
                })
            }));
        } else {
            // Column j of the result is accumulated in place, one column of
            // `matrix_a` at a time (for a vector `matrix_b` the j loop has one
            // iteration):
            //     r(:, j) = 0
            //     do k: t = b(k, j); r(:, j) = r(:, j) + a(:, k) * t
            // The innermost loop walks the columns of `matrix_a` and of the
            // result contiguously, and every element is still summed over k
            // in increasing order. The result must not overlap an operand;
            // the caller assigns through a temporary when it might.
            auto res_item = [&]() {
                return overload_id == 2 ? b.ArrayItem_01(result, {i})
                    : b.ArrayItem_01(result, {i, j});
            };
            ASR::stmt_t *init_stmt = nullptr;
            ASR::stmt_t *update_stmt = nullptr;
            if (is_logical(*expr_type(res_ref))) {
                init_stmt = b.Assignment(res_ref, b.bool_t(false, expr_type(res_ref)));
                update_stmt = b.Assignment(res_item(), b.Or(res_item(), mul_value));
            } else {
                init_stmt = b.Assign_Constant(res_ref, 0);
                update_stmt = b.Assignment(res_item(), b.Add(res_item(), mul_value));
            }
            body.push_back(al, b.DoLoop(j, b_lbound, b_ubound, {
                b.DoLoop(i, a_lbound, a_ubound, {
                    init_stmt
                }),
                b.DoLoop(k, b.GetLBound(args[1], b_k_dim), b.GetUBound(args[1], b_k_dim), {
                    load_b_elem,
                    b.DoLoop(i, b.GetLBound(args[0], 1), b.GetUBound(args[0], 1), {
                        update_stmt
                    })
                })
            }));
        }
        body.push_back(al, b.Return());
        ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, fn_sym);
        return b.Call(fn_sym, m_args, return_type, nullptr);
    }

} // namespace MatMul

namespace Count {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 1 || x.n_args == 2 || x.n_args == 3, "`count` intrinsic accepts "
            "one, two or three arguments", x.base.base.loc, diagnostics);
        require_impl(x.m_args[0], "`mask` argument of `count` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
    }

    static inline ASR::expr_t *eval_Count(Allocator &al,
        const Location &loc, ASR::ttype_t *return_type, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        return ArrIntrinsic::eval_mask_reduction(al, loc, return_type, args,
            [&](const std::vector<bool> &mask, ASR::ttype_t *type) {
                int64_t count = std::count(mask.begin(), mask.end(), true);
                return ASRUtils::make_IntegerConstant_util(al, loc, count, type);
            });
    }

    static inline ASR::asr_t* create_Count(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        int64_t id_mask = 0, id_mask_dim = 1;
        int64_t overload_id = id_mask;
        if (!is_array(expr_type(args[0])) || !is_logical(*expr_type(args[0]))){
            append_error(diag, "`mask` argument to `count` intrinsic must be a logical array",
                args[0]->base.loc);
            return nullptr;
        }
        ASR::expr_t *mask = args[0], *dim_ = nullptr, *kind = nullptr;

        if (args.size() == 2) {
            dim_ = args[1];
        } else if (args.size() == 3) {
            dim_ = args[1];
            kind = args[2];
        }
        ASR::dimension_t* array_dims = nullptr;
        int array_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(ASRUtils::expr_type(args[0]), array_dims));

        ASR::ttype_t* mask_type = ASRUtils::expr_type(mask);
        if ( dim_ != nullptr ) {
            size_t dim_rank = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(dim_));
            if (dim_rank != 0) {
                append_error(diag, "dim argument to count must be a scalar and must not be an array",
                    dim_->base.loc);
                return nullptr;
            }
            overload_id = id_mask_dim;
        }
        if (!ArrIntrinsic::check_mask_dim(mask, dim_, "count", diag)) {
            return nullptr;
        }
        if (array_rank == 1) {
            overload_id = id_mask;
        }
        if ( kind != nullptr) {
            size_t kind_rank = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(kind));
            if (kind_rank != 0) {
                append_error(diag, "kind argument to count must be a scalar and must not be an array",
                    kind->base.loc);
                return nullptr;
            }
        }
        ASR::expr_t *value = nullptr;
        Vec<ASR::expr_t*> arg_values; arg_values.reserve(al, 2);
        arg_values.push_back(al, ASRUtils::expr_value(mask));
        if( dim_ ) {
            arg_values.push_back(al, ASRUtils::expr_value(dim_));
        }

        ASR::ttype_t* base_type = int32;
        if ( kind ) {
            int64_t kind_value = 0;
            ASR::expr_t* kind_val_expr = ASRUtils::expr_value(kind);
            if (!kind_val_expr || !ASRUtils::extract_int64_from_constant(kind_val_expr, kind_value) ||
                    (kind_value != 1 && kind_value != 2 && kind_value != 4 && kind_value != 8 && kind_value != 16)) {
                append_error(diag, "`kind` argument to `count` must be a valid constant integer kind",
                    kind->base.loc);
                return nullptr;
            }
            base_type = TYPE(ASR::make_Integer_t(al, loc, kind_value));
        }

        ASR::ttype_t* return_type = nullptr;
        if( overload_id == id_mask ) {
            return_type = base_type;
        } else if( overload_id == id_mask_dim ) {
            Vec<ASR::dimension_t> dims;
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(mask_type);
            dims.reserve(al, (int) n_dims - 1);
            for( int i = 0; i < (int) n_dims - 1; i++ ) {
                ASR::dimension_t dim;
                dim.loc = mask->base.loc;
                dim.m_length = nullptr;
                dim.m_start = nullptr;
                dims.push_back(al, dim);
            }
            return_type = ASRUtils::make_Array_t_util(al, loc,
                base_type, dims.p, dims.n, ASR::abiType::Source,
                false);
        }
        value = eval_Count(al, loc, return_type, arg_values, diag);
        if (value && ASRUtils::is_array(return_type)) {
            // The folded value has the extents of the result, which are
            // deferred in `return_type`
            return_type = ASRUtils::duplicate_type(al, ASRUtils::expr_type(value));
        }

        Vec<ASR::expr_t*> arr_intrinsic_args; arr_intrinsic_args.reserve(al, 2);
        arr_intrinsic_args.push_back(al, mask);
        if( dim_ && array_rank != 1 ) {
            arr_intrinsic_args.push_back(al, dim_);
        }
        return make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::Count),
            arr_intrinsic_args.p, arr_intrinsic_args.n, overload_id, return_type, value);
    }

    static inline ASR::expr_t *instantiate_Count(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &m_args, int64_t overload_id,
            int /*index_kind*/) {
        declare_basic_variables("_lcompilers_count");
        fill_func_arg("mask", duplicate_type_with_empty_dims(al, arg_types[0]));
        if (overload_id == 0) {
            ASR::expr_t *result = declare("result", return_type, ReturnVar);
            /*
                for array of rank 2, the following code is generated:
                result = 0
                do i = lbound(mask, 2), ubound(mask, 2)
                    do j = lbound(mask, 1), ubound(mask, 1)
                        if (mask(j, i)) then
                            result = result + 1
                        end if
                    end do
                end do
            */
            ASR::dimension_t* array_dims = nullptr;
            int array_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(arg_types[0], array_dims));
            std::vector<ASR::expr_t*> do_loop_variables;
            for (int i = 0; i < array_rank; i++) {
                do_loop_variables.push_back(declare("i_" + std::to_string(i), int32, Local));
            }
            body.push_back(al, b.Assignment(result, b.i_t(0, return_type)));
            ASR::stmt_t* do_loop = PassUtils::create_do_loop_helper_count(al, loc, do_loop_variables, args[0], result, array_rank);
            body.push_back(al, do_loop);
            body.push_back(al, b.Return());
            ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                    body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, fn_sym);
            return b.Call(fn_sym, m_args, return_type, nullptr);
        } else {
            fill_func_arg("dim", duplicate_type_with_empty_dims(al, arg_types[1]));
            int result_dims = extract_n_dims_from_ttype(return_type);
            ASR::ttype_t* result_type = return_type;
            if( !ASRUtils::is_fixed_size_array(return_type) ) {
                Vec<ASR::dimension_t> empty_dims;
                empty_dims.reserve(al, result_dims);
                for( int idim = 0; idim < result_dims; idim++ ) {
                    ASR::dimension_t empty_dim;
                    empty_dim.loc = loc;
                    empty_dim.m_start = nullptr;
                    empty_dim.m_length = nullptr;
                    empty_dims.push_back(al, empty_dim);
                }
                result_type = ASRUtils::make_Array_t_util(al, loc,
                    ASRUtils::extract_type(return_type), empty_dims.p, empty_dims.size());
            }
            ASR::expr_t *result = declare("result", result_type, Out);
            args.push_back(al, result);
            /*
                for array of rank 3, the following code is generated:
                dim == 2
                do i = 1, ubound(mask, 1)
                    do k = 1, ubound(mask, 3)
                        c = 0
                        do j = 1, ubound(mask, 2)
                            if (mask(i, j, k)) then
                                c = c + 1
                            end if
                        end do
                        res(i, k) = c
                    end do
                end do
            */
            ASR::dimension_t* array_dims = nullptr;
            int array_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(arg_types[0], array_dims));
            std::vector<ASR::expr_t*> res_idx;
            for (int i = 0; i < array_rank - 1; i++) {
                res_idx.push_back(declare("i_" + std::to_string(i), int32, Local));
            }
            ASR::expr_t* j = declare("j", int32, Local);
            ASR::ttype_t* res_elem_type = ASRUtils::extract_type(return_type);
            ASR::expr_t* c = declare("c", res_elem_type, Local);

            auto generate_count_dim_loop = [&](int dim_val) -> ASR::stmt_t* {
                std::vector<ASR::expr_t*> idx; bool dim_found = false;
                for (int i = 0; i < array_rank; i++) {
                    if (i == dim_val - 1) {
                        idx.push_back(j);
                        dim_found = true;
                    } else {
                        dim_found ? idx.push_back(res_idx[i-1]):
                                    idx.push_back(res_idx[i]);
                    }
                }
                ASR::stmt_t* inner_most_do_loop = b.DoLoop(j, b.GetLBound(args[0], dim_val), b.GetUBound(args[0], dim_val), {
                    b.If(b.ArrayItem_01(args[0], idx), {
                        b.Assignment(c, b.Add(c, b.i_t(1, res_elem_type))),
                    }, {})
                });
                return PassUtils::create_do_loop_helper_count_dim(al, loc,
                                        idx, res_idx, inner_most_do_loop, c, args[0], result, 0, dim_val);
            };

            ASR::expr_t* dim_expr = m_args[1].m_value;
            int64_t const_dim = -1;
            if (!ASRUtils::extract_int64_from_constant(dim_expr, const_dim)) {
                ASR::expr_t* dim_value = ASRUtils::expr_value(dim_expr);
                if (dim_value) {
                    ASRUtils::extract_int64_from_constant(dim_value, const_dim);
                }
            }

            if (const_dim > 0 && const_dim <= array_rank) {
                body.push_back(al, generate_count_dim_loop(checked_integer_cast<int>(const_dim)));
            } else {
                // Runtime dim: generate if-else chain for each possible dim value
                ASR::stmt_t** else_ = nullptr;
                size_t else_n = 0;
                for (int i = 1; i <= array_rank; i++) {
                    ASR::expr_t* test_expr = b.Eq(args[1], b.i_t(i, arg_types[1]));
                    ASR::stmt_t* do_loop = generate_count_dim_loop(i);
                    Vec<ASR::stmt_t*> if_body;
                    if_body.reserve(al, 1);
                    if_body.push_back(al, do_loop);
                    ASR::stmt_t* if_ = ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr, test_expr,
                                                if_body.p, if_body.size(), else_, else_n));
                    Vec<ASR::stmt_t*> if_else_if;
                    if_else_if.reserve(al, 1);
                    if_else_if.push_back(al, if_);
                    else_ = if_else_if.p;
                    else_n = if_else_if.size();
                }
                body.push_back(al, else_[0]);
            }
            body.push_back(al, b.Return());
            ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                    body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, fn_sym);
            return b.Call(fn_sym, m_args, return_type, nullptr);
        }
    }

} // namespace Count

namespace Parity {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 1 || x.n_args == 2, "`parity` intrinsic accepts "
            "atmost two arguments", x.base.base.loc, diagnostics);
        require_impl(x.m_args[0], "`mask` argument of `parity` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
    }

    static inline ASR::expr_t *eval_Parity(Allocator &al,
        const Location &loc, ASR::ttype_t *return_type, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        return ArrIntrinsic::eval_mask_reduction(al, loc, return_type, args,
            [&](const std::vector<bool> &mask, ASR::ttype_t *type) {
                bool parity = false;
                for (bool m: mask) {
                    parity ^= m;
                }
                return ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc,
                    parity, type));
            });
    }

    static inline ASR::asr_t* create_Parity(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        int64_t id_mask = 0, id_mask_dim = 1;
        int64_t overload_id = id_mask;

        ASR::expr_t *mask = args[0], *dim_ = nullptr;

        if (args.size() == 2) {
            dim_ = args[1];
        }
        ASR::dimension_t* array_dims = nullptr;
        int array_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(ASRUtils::expr_type(args[0]), array_dims));

        ASR::ttype_t* mask_type = ASRUtils::expr_type(mask);

        if (!ASRUtils::is_logical(*mask_type)) {
            diag.add(diag::Diagnostic("The `mask` argument to `parity` must be logical, but got " +
                ASRUtils::type_to_str_fortran_expr(mask_type, mask),
                diag::Level::Error,
                diag::Stage::Semantic,
                {diag::Label("must be logical type", { mask->base.loc })}));
            return nullptr;
        }
        if ( dim_ != nullptr ) {
            size_t dim_rank = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(dim_));
            if (dim_rank != 0) {
                append_error(diag, "dim argument to `parity` must be a scalar and must not be an array",
                    dim_->base.loc);
                return nullptr;
            }
            overload_id = id_mask_dim;
        }
        if (!ArrIntrinsic::check_mask_dim(mask, dim_, "parity", diag)) {
            return nullptr;
        }
        if (array_rank == 1) {
            overload_id = id_mask;
        }
        ASR::expr_t *value = nullptr;
        Vec<ASR::expr_t*> arg_values; arg_values.reserve(al, 2);
        arg_values.push_back(al, ASRUtils::expr_value(mask));
        if( dim_ ) {
            arg_values.push_back(al, ASRUtils::expr_value(dim_));
        }

        // The result has the kind of `mask`
        ASR::ttype_t* mask_logical = ASRUtils::TYPE(ASR::make_Logical_t(al, loc,
            ASRUtils::extract_kind_from_ttype_t(mask_type)));
        ASR::ttype_t* return_type = nullptr;
        if( overload_id == id_mask ) {
            return_type = mask_logical;
        } else if( overload_id == id_mask_dim ) {
            Vec<ASR::dimension_t> dims;
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(mask_type);
            dims.reserve(al, (int) n_dims - 1);
            for( int i = 0; i < (int) n_dims - 1; i++ ) {
                ASR::dimension_t dim;
                dim.loc = mask->base.loc;
                dim.m_length = nullptr;
                dim.m_start = nullptr;
                dims.push_back(al, dim);
            }
            return_type = ASRUtils::make_Array_t_util(al, loc,
                mask_logical, dims.p, dims.n, ASR::abiType::Source,
                false);
        }
        value = eval_Parity(al, loc, return_type, arg_values, diag);
        if (value && ASRUtils::is_array(return_type)) {
            // The folded value has the extents of the result, which are
            // deferred in `return_type`
            return_type = ASRUtils::duplicate_type(al, ASRUtils::expr_type(value));
        }

        Vec<ASR::expr_t*> arr_intrinsic_args; arr_intrinsic_args.reserve(al, 2);
        arr_intrinsic_args.push_back(al, mask);
        if( dim_ && array_rank != 1 ) {
            arr_intrinsic_args.push_back(al, dim_);
        }
        return make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::Parity),
            arr_intrinsic_args.p, arr_intrinsic_args.n, overload_id, return_type, value);
    }

    static inline ASR::expr_t *instantiate_Parity(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &m_args, int64_t overload_id,
            int /*index_kind*/) {
        declare_basic_variables("_lcompilers_parity");
        fill_func_arg("mask", duplicate_type_with_empty_dims(al, arg_types[0]));
        if (overload_id == 0) {
            ASR::expr_t *result = declare("result", return_type, ReturnVar);
            /*
                for array of rank 2, the following code is generated:
                result = false
                do i = lbound(mask, 2), ubound(mask, 2)
                    do j = lbound(mask, 1), ubound(mask, 1)
                        if (mask(j, i)) then
                            result = result | mask(j, i)
                        end if
                    end do
                end do
            */
            ASR::dimension_t* array_dims = nullptr;
            int array_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(arg_types[0], array_dims));
            std::vector<ASR::expr_t*> do_loop_variables;
            for (int i = 0; i < array_rank; i++) {
                do_loop_variables.push_back(declare("i_" + std::to_string(i), int32, Local));
            }
            body.push_back(al, b.Assignment(result, b.bool_t(0, return_type)));
            ASR::stmt_t* do_loop = PassUtils::create_do_loop_helper_parity(al, loc, do_loop_variables, args[0], result, array_rank);
            body.push_back(al, do_loop);
            body.push_back(al, b.Return());
            ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                    body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, fn_sym);
            return b.Call(fn_sym, m_args, return_type, nullptr);
        } else {
            fill_func_arg("dim", duplicate_type_with_empty_dims(al, arg_types[1]));
            // The extents of a result of a shape known only at run time are
            // expressions of the caller, so the argument has empty ones
            ASR::ttype_t* result_type = return_type;
            if (!ASRUtils::is_fixed_size_array(return_type)) {
                result_type = duplicate_type_with_empty_dims(al, return_type);
            }
            ASR::expr_t *result = declare("result", result_type, Out);
            args.push_back(al, result);
            /*
                for array of rank 3, the following code is generated:
                dim == 2
                do i = 1, ubound(mask, 1)
                    do k = 1, ubound(mask, 3)
                        c = 0
                        do j = 1, ubound(mask, 2)
                                c = c | mask(i, j, k)
                            end if
                        end do
                        res(i, k) = c
                    end do
                end do
            */
            ASR::dimension_t* array_dims = nullptr;
            int array_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(arg_types[0], array_dims));
            std::vector<ASR::expr_t*> res_idx;
            for (int i = 0; i < array_rank - 1; i++) {
                res_idx.push_back(declare("i_" + std::to_string(i), int32, Local));
            }
            ASR::expr_t* j = declare("j", int32, Local);
            ASR::expr_t* c = declare("c", extract_type(return_type), Local);

            auto generate_parity_dim_loop = [&](int dim_val) -> ASR::stmt_t* {
                std::vector<ASR::expr_t*> idx; bool dim_found = false;
                for (int i = 0; i < array_rank; i++) {
                    if (i == dim_val - 1) {
                        idx.push_back(j);
                        dim_found = true;
                    } else {
                        dim_found ? idx.push_back(res_idx[i-1]):
                                    idx.push_back(res_idx[i]);
                    }
                }
                ASR::stmt_t* inner_most_do_loop = b.DoLoop(j, b.GetLBound(args[0], dim_val), b.GetUBound(args[0], dim_val), {
                    b.Assignment(c, b.Xor(c, b.ArrayItem_01(args[0], idx)))
                });
                return PassUtils::create_do_loop_helper_parity_dim(al, loc,
                                        idx, res_idx, inner_most_do_loop, c, args[0], result, 0, dim_val);
            };

            ASR::expr_t* dim_expr = m_args[1].m_value;
            int64_t const_dim = -1;
            if (!ASRUtils::extract_int64_from_constant(dim_expr, const_dim)) {
                ASR::expr_t* dim_value = ASRUtils::expr_value(dim_expr);
                if (dim_value) {
                    ASRUtils::extract_int64_from_constant(dim_value, const_dim);
                }
            }

            if (const_dim > 0 && const_dim <= array_rank) {
                body.push_back(al, generate_parity_dim_loop(checked_integer_cast<int>(const_dim)));
            } else {
                ASR::stmt_t** else_ = nullptr;
                size_t else_n = 0;
                for (int i = 1; i <= array_rank; i++) {
                    ASR::expr_t* test_expr = b.Eq(args[1], b.i_t(i, arg_types[1]));
                    ASR::stmt_t* do_loop = generate_parity_dim_loop(i);
                    Vec<ASR::stmt_t*> if_body;
                    if_body.reserve(al, 1);
                    if_body.push_back(al, do_loop);
                    ASR::stmt_t* if_ = ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr, test_expr,
                                                if_body.p, if_body.size(), else_, else_n));
                    Vec<ASR::stmt_t*> if_else_if;
                    if_else_if.reserve(al, 1);
                    if_else_if.push_back(al, if_);
                    else_ = if_else_if.p;
                    else_n = if_else_if.size();
                }
                body.push_back(al, else_[0]);
            }

            body.push_back(al, b.Return());
            ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                    body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, fn_sym);
            return b.Call(fn_sym, m_args, return_type, nullptr);
        }
    }

} // namespace Parity

namespace Norm2 {

    // norm2 avoids undue overflow and underflow, at run time and when folded:
    // if the sum of the squares of the elements is at least 2**big, it may
    // have overflowed, and if it is below 2**small = tiny/epsilon, squares
    // may have underflowed. Then it is summed again with the elements scaled
    // by 2**(-e) or by 2**e, and the square root is scaled back. The scaling
    // is exact, so the result is the same as without scaling whenever that
    // neither overflows nor underflows.
    struct Scaling {
        int e, big, small;
    };

    // `e` keeps the scaled squares well inside the range in both directions.
    // The arguments are those of std::numeric_limits of the real format.
    static inline Scaling get_scaling(int digits, int min_exponent,
            int max_exponent) {
        return {(2*max_exponent - min_exponent + 1)/4, max_exponent - 1,
            min_exponent + digits - 2};
    }

    static inline Scaling get_scaling(int64_t kind) {
        switch (kind) {
            case 4: return get_scaling(std::numeric_limits<float>::digits,
                std::numeric_limits<float>::min_exponent,
                std::numeric_limits<float>::max_exponent);
            case 8: return get_scaling(std::numeric_limits<double>::digits,
                std::numeric_limits<double>::min_exponent,
                std::numeric_limits<double>::max_exponent);
            case 10: return get_scaling(std::numeric_limits<long double>::digits,
                std::numeric_limits<long double>::min_exponent,
                std::numeric_limits<long double>::max_exponent);
            default: return get_scaling(113, -16381, 16384); // binary128
        }
    }

    // The norm of the `n` values `x(i)`, computed like at run time.
    template <typename T, typename Get>
    static inline T scaled_norm2(size_t n, Get x) {
        Scaling s = get_scaling(std::numeric_limits<T>::digits,
            std::numeric_limits<T>::min_exponent,
            std::numeric_limits<T>::max_exponent);
        auto sum_squares = [&](T factor) {
            T ssq = 0;
            for (size_t i = 0; i < n; i++) {
                T y = x(i)*factor;
                ssq += y*y;
            }
            return ssq;
        };
        T ssq = sum_squares(1);
        if (ssq >= std::ldexp(T(1), s.big)) {
            return std::sqrt(sum_squares(std::ldexp(T(1), -s.e)))*std::ldexp(T(1), s.e);
        } else if (ssq < std::ldexp(T(1), s.small)) {
            return std::sqrt(sum_squares(std::ldexp(T(1), s.e)))*std::ldexp(T(1), -s.e);
        }
        return std::sqrt(ssq);
    }

    // The binary128 norm of the `n` values `x(i)`, computed like at run time.
    template <typename Get>
    static inline lf_float128 scaled_norm2_r16(size_t n, Get x) {
        Scaling s = get_scaling(16);
        auto sum_squares = [&](lf_float128 factor) {
            lf_float128 ssq = _lfortran_f128_from_double(0.0);
            for (size_t i = 0; i < n; i++) {
                lf_float128 y = _lfortran_f128_mul(x(i), factor);
                ssq = _lfortran_f128_add(ssq, _lfortran_f128_mul(y, y));
            }
            return ssq;
        };
        lf_float128 ssq = sum_squares(ASRUtils::real16_pow2(0));
        if (_lfortran_f128_isnan(ssq)) {
            return ssq;
        } else if (_lfortran_f128_cmp(ssq, ASRUtils::real16_pow2(s.big)) >= 0) {
            return _lfortran_f128_mul(_lfortran_f128_sqrt(sum_squares(ASRUtils::real16_pow2(-s.e))),
                ASRUtils::real16_pow2(s.e));
        } else if (_lfortran_f128_cmp(ssq, ASRUtils::real16_pow2(s.small)) < 0) {
            return _lfortran_f128_mul(_lfortran_f128_sqrt(sum_squares(ASRUtils::real16_pow2(s.e))),
                ASRUtils::real16_pow2(-s.e));
        }
        return _lfortran_f128_sqrt(ssq);
    }

    // The real constant 2**n of type `type`.
    static inline ASR::expr_t* pow2(Allocator &al, const Location &loc, int n,
            ASR::ttype_t* type) {
        int64_t kind = ASRUtils::extract_kind_from_ttype_t(type);
        if (kind == 16) {
            return ASRUtils::make_RealConstant_r16(al, loc, ASRUtils::real16_pow2(n), type);
        } else if (kind == 10) {
            return ASRUtils::make_RealConstant_r10(al, loc, std::ldexp(1.0L, n), type);
        }
        return ASRUtils::make_RealConstant_util(al, loc, std::ldexp(1.0, n), type);
    }

    // The statement that replaces the sum of squares `ssq`, accumulated by
    // `sum_squares(nullptr)`, with the norm. `sum_squares(factor)` returns the
    // loop that adds the squares of the elements times `factor` to `ssq`.
    template <typename SumSquares>
    static inline ASR::stmt_t* finalize_norm2(Allocator &al, const Location &loc,
            ASR::expr_t* ssq, SumSquares sum_squares) {
        ASRUtils::ASRBuilder b(al, loc);
        ASR::ttype_t* type = ASRUtils::expr_type(ssq);
        Scaling s = get_scaling(ASRUtils::extract_kind_from_ttype_t(type));
        auto root = [&]() {
            return ASRUtils::EXPR(ASR::make_RealSqrt_t(al, loc, ssq, type, nullptr));
        };
        return b.If(b.GtE(ssq, pow2(al, loc, s.big, type)), {
            b.Assignment(ssq, b.f_t(0.0, type)),
            sum_squares(pow2(al, loc, -s.e, type)),
            b.Assignment(ssq, b.Mul(root(), pow2(al, loc, s.e, type)))
        }, {
            b.If(b.Lt(ssq, pow2(al, loc, s.small, type)), {
                b.Assignment(ssq, b.f_t(0.0, type)),
                sum_squares(pow2(al, loc, s.e, type)),
                b.Assignment(ssq, b.Mul(root(), pow2(al, loc, -s.e, type)))
            }, {
                b.Assignment(ssq, root())
            })
        });
    }

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 1 || x.n_args == 2, "`norm2` intrinsic accepts "
            "atleast 1 and atmost 2 arguments", x.base.base.loc, diagnostics);
        require_impl(x.m_args[0], "`array` argument of `norm2` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
        ASR::ttype_t* array_type = ASRUtils::expr_type(x.m_args[0]);
        require_impl(ASRUtils::extract_n_dims_from_ttype(array_type) > 0,
            "`array` argument of `norm2` intrinsic must be an array",
            x.base.base.loc, diagnostics);
        require_impl(ASRUtils::is_real(*array_type),
            "`array` argument of `norm2` intrinsic must be real",
            x.base.base.loc, diagnostics);
    }

    static inline ASR::expr_t *eval_Norm2(Allocator &al,
        const Location &loc, ASR::ttype_t *return_type, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::expr_t* array = args[0];
        if (ASRUtils::is_array(return_type)) {
            // With `dim` (args[1]) each element of the result is the norm of
            // a rank-1 section of `array` along `dim`.
            return ArrIntrinsic::eval_reduction_along_dim(al, loc, return_type, args,
                [&](Vec<ASR::expr_t*>& section_args, ASR::ttype_t *element_type) {
                    return eval_Norm2(al, loc, element_type, section_args, diag);
                });
        }
        if (ASRUtils::is_kind16_array_constant(array)) {
            // The squares are summed in array element order and the square
            // root taken exactly, in binary128, like the run time
            // implementation. A non-finite result is left to run time.
            ASR::ArrayConstant_t *arr = ASR::down_cast<ASR::ArrayConstant_t>(array);
            size_t size = ASRUtils::get_fixed_size_of_array(arr->m_type);
            lf_float128 norm = scaled_norm2_r16(size, [&](size_t i) {
                return ASRUtils::real_expr_get_r16(
                    ASRUtils::fetch_ArrayConstant_value(al, arr, i));
            });
            if (_lfortran_f128_isnan(norm) || _lfortran_f128_isinf(norm)) return nullptr;
            return ASRUtils::make_RealConstant_r16(al, loc, norm, return_type);
        } else if (ASRUtils::is_real10_array_constant(array)) {
            // The same, in long double
            ASR::ArrayConstant_t *arr = ASR::down_cast<ASR::ArrayConstant_t>(array);
            size_t size = ASRUtils::get_fixed_size_of_array(arr->m_type);
            long double norm = scaled_norm2<long double>(size, [&](size_t i) {
                return ASRUtils::real_constant_get_r10(ASR::down_cast<ASR::RealConstant_t>(
                    ASRUtils::fetch_ArrayConstant_value(al, arr, i)));
            });
            if (!std::isfinite(norm)) return nullptr;
            return ASRUtils::make_RealConstant_r10(al, loc, norm, return_type);
        }
        if (array && ASR::is_a<ASR::ArrayConstant_t>(*array)) {
            ASR::ArrayConstant_t *arr = ASR::down_cast<ASR::ArrayConstant_t>(array);
            size_t size = ASRUtils::get_fixed_size_of_array(arr->m_type);
            int64_t kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(array));
            if (kind == 4) {
                float norm = scaled_norm2<float>(size, [&](size_t i) {
                    return ((float*)(arr->m_data))[i];
                });
                return ASRUtils::EXPR(ASR::make_RealConstant_t(al, loc, norm, return_type));
            } else {
                double norm = scaled_norm2<double>(size, [&](size_t i) {
                    return ((double*)(arr->m_data))[i];
                });
                return ASRUtils::EXPR(ASR::make_RealConstant_t(al, loc, norm, return_type));
            }
        }
        return nullptr;
    }

    static inline ASR::asr_t* create_Norm2(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        int64_t id_array = 0, id_array_dim = 1;
        int64_t overload_id = id_array;

        ASR::expr_t *array = args[0], *dim_ = nullptr;

        if (args.size() == 2) {
            dim_ = args[1];
        }

        ASR::dimension_t* array_dims = nullptr;
        int64_t array_rank = extract_dimensions_from_ttype(ASRUtils::expr_type(args[0]), array_dims);

        ASR::ttype_t* array_type = ASRUtils::expr_type(array);
        if (array_rank == 0) {
            append_error(diag, "`array` argument of `norm2` intrinsic must be an array",
                array->base.loc);
            return nullptr;
        }
        if (!ASRUtils::is_real(*array_type)) {
            append_error(diag, "`array` argument of `norm2` intrinsic must be real",
                array->base.loc);
            return nullptr;
        }
        if ( dim_ != nullptr ) {
            size_t dim_rank = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(dim_));
            if (dim_rank != 0) {
                append_error(diag, "`dim` argument to `norm2` must be a scalar and must not be an array",
                    dim_->base.loc);
                return nullptr;
            }
            int64_t dim_value = -1;
            ASR::expr_t* dim_expr_value = ASRUtils::expr_value(dim_);
            if (dim_expr_value && ASRUtils::extract_value(dim_expr_value, dim_value) &&
                    (dim_value < 1 || dim_value > array_rank)) {
                append_error(diag, "`dim` argument of `norm2` intrinsic is not a valid dimension index",
                    dim_->base.loc);
                return nullptr;
            }
            overload_id = id_array_dim;
        }
        if (array_rank == 1) {
            overload_id = id_array;
        }

        ASR::expr_t *value = nullptr;
        Vec<ASR::expr_t*> arg_values; arg_values.reserve(al, 2);
        arg_values.push_back(al, ASRUtils::expr_value(array));
        if( dim_ ) {
            arg_values.push_back(al, ASRUtils::expr_value(dim_));
        }
        ASR::ttype_t* type = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(ASRUtils::expr_type(array)));
        ASR::ttype_t* return_type = ASRUtils::duplicate_type_without_dims(
                        al, type, loc);
        if( overload_id == id_array_dim ) {
            Vec<ASR::dimension_t> dims;
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(array_type);
            dims.reserve(al, (int) n_dims - 1);
            for( int i = 0; i < (int) n_dims - 1; i++ ) {
                ASR::dimension_t dim;
                dim.loc = array->base.loc;
                dim.m_length = nullptr;
                dim.m_start = nullptr;
                dims.push_back(al, dim);
            }
            return_type = ASRUtils::make_Array_t_util(al, loc,
                return_type, dims.p, dims.n, ASR::abiType::Source,
                false);
        }

        value = eval_Norm2(al, loc, return_type, arg_values, diag);
        Vec<ASR::expr_t*> arr_intrinsic_args; arr_intrinsic_args.reserve(al, 2);
        arr_intrinsic_args.push_back(al, array);
        if( dim_ && array_rank != 1 ) {
            arr_intrinsic_args.push_back(al, dim_);
        }
        return make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::Norm2),
            arr_intrinsic_args.p, arr_intrinsic_args.n, overload_id, return_type, value);
    }

    static inline ASR::expr_t *instantiate_Norm2(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &m_args, int64_t overload_id,
            int /*index_kind*/) {
        declare_basic_variables("_lcompilers_norm2");
        fill_func_arg("array", duplicate_type_with_empty_dims(al, arg_types[0]));
        if (overload_id == 0) {
            ASR::expr_t *result = declare("result", return_type, ReturnVar);
            /*
                for array of rank 2, the following code is generated:
                result = 0
                do i = lbound(array, 2), ubound(array, 2)
                    do j = lbound(array, 1), ubound(array, 1)
                        result = result + array(j, i) * array(j, i)
                    end do
                end do
                result = sqrt(result)
            */
            ASR::dimension_t* array_dims = nullptr;
            int64_t array_rank = extract_dimensions_from_ttype(arg_types[0], array_dims);
            std::vector<ASR::expr_t*> do_loop_variables;
            for (int64_t i = 0; i < array_rank; i++) {
                do_loop_variables.push_back(declare("i_" + std::to_string(i), int32, Local));
            }
            auto sum_squares = [&](ASR::expr_t* factor) {
                return PassUtils::create_do_loop_helper_norm2(al, loc, do_loop_variables, args[0], result,
                    checked_integer_cast<int>(array_rank), factor);
            };
            body.push_back(al, b.Assignment(result, b.f_t(0.0, return_type)));
            body.push_back(al, sum_squares(nullptr));
            body.push_back(al, finalize_norm2(al, loc, result, sum_squares));
            body.push_back(al, b.Return());
            ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                    body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, fn_sym);
            return b.Call(fn_sym, m_args, return_type, nullptr);
        } else {
            fill_func_arg("dim", duplicate_type_with_empty_dims(al, arg_types[1]));
            ASR::expr_t *result = declare("result", return_type, Out);
            args.push_back(al, result);
            /*
                for array of rank 3, the following code is generated:
                dim == 2
                do i = 1, ubound(mask, 1)
                    do k = 1, ubound(mask, 3)
                        c = 0
                        do j = 1, ubound(mask, 2)
                            c = c + mask(i, j, k) * mask(i, j, k)
                        end do
                        res(i, k) = sqrt(c)
                    end do
                end do
            */
            ASR::dimension_t* array_dims = nullptr;
            int64_t array_rank = extract_dimensions_from_ttype(arg_types[0], array_dims);
            std::vector<ASR::expr_t*> res_idx;
            for (int i = 0; i < array_rank - 1; i++) {
                res_idx.push_back(declare("i_" + std::to_string(i), int32, Local));
            }
            ASR::expr_t* j = declare("j", int32, Local);
            ASR::ttype_t* scalar_type = extract_type(return_type);
            ASR::expr_t* c = declare("c", scalar_type, Local);

            auto generate_norm2_dim_loop = [&](int dim_val) -> ASR::stmt_t* {
                std::vector<ASR::expr_t*> idx; bool dim_found = false;
                for (int i = 0; i < array_rank; i++) {
                    if (i == dim_val - 1) {
                        idx.push_back(j);
                        dim_found = true;
                    } else {
                        dim_found ? idx.push_back(res_idx[i-1]):
                                    idx.push_back(res_idx[i]);
                    }
                }
                auto sum_squares = [&](ASR::expr_t* factor) {
                    auto x = [&]() {
                        ASR::expr_t* item = b.ArrayItem_01(args[0], idx);
                        return factor ? b.Mul(item, factor) : item;
                    };
                    return b.DoLoop(j, b.GetLBound(args[0], dim_val), b.GetUBound(args[0], dim_val), {
                        b.Assignment(c, b.Add(c, b.Mul(x(), x()))),
                    });
                };
                return PassUtils::create_do_loop_helper_norm2_dim(al, loc,
                                        idx, res_idx, sum_squares(nullptr), c, args[0], result, 0, dim_val,
                                        finalize_norm2(al, loc, c, sum_squares));
            };

            ASR::expr_t* dim_expr = m_args[1].m_value;
            int64_t const_dim = -1;
            if (!ASRUtils::extract_int64_from_constant(dim_expr, const_dim)) {
                ASR::expr_t* dim_value = ASRUtils::expr_value(dim_expr);
                if (dim_value) {
                    ASRUtils::extract_int64_from_constant(dim_value, const_dim);
                }
            }

            if (const_dim > 0 && const_dim <= array_rank) {
                body.push_back(al, generate_norm2_dim_loop(checked_integer_cast<int>(const_dim)));
            } else {
                ASR::stmt_t** else_ = nullptr;
                size_t else_n = 0;
                for (int i = 1; i <= array_rank; i++) {
                    ASR::expr_t* test_expr = b.Eq(args[1], b.i_t(i, arg_types[1]));
                    ASR::stmt_t* do_loop = generate_norm2_dim_loop(i);
                    Vec<ASR::stmt_t*> if_body;
                    if_body.reserve(al, 1);
                    if_body.push_back(al, do_loop);
                    ASR::stmt_t* if_ = ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr, test_expr,
                                                if_body.p, if_body.size(), else_, else_n));
                    Vec<ASR::stmt_t*> if_else_if;
                    if_else_if.reserve(al, 1);
                    if_else_if.push_back(al, if_);
                    else_ = if_else_if.p;
                    else_n = if_else_if.size();
                }
                body.push_back(al, else_[0]);
            }
            body.push_back(al, b.Return());
            ASR::symbol_t *fn_sym = make_Function_Without_ReturnVar_t(fn_name, fn_symtab, dep, args,
                    body, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, fn_sym);
            return b.Call(fn_sym, m_args, return_type, nullptr);
        }
    }

} // namespace Norm2

namespace Pack {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 2 || x.n_args == 3, "`pack` intrinsic accepts "
            "two or three arguments", x.base.base.loc, diagnostics);
        require_impl(x.m_args[0], "`array` argument of `pack` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
        require_impl(x.m_args[1], "`mask` argument of `pack` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
    }

    template<typename T>
    void populate_vector(Allocator &al, std::vector<T> &a, ASR::expr_t *vector_a, int dim) {
        if (!vector_a) return;
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vector_a)) {
            vector_a = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vector_a)->m_arg;
        }
        vector_a = ASRUtils::expr_value(vector_a);
        LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*vector_a));
        ASR::ArrayConstant_t *a_const = ASR::down_cast<ASR::ArrayConstant_t>(vector_a);

        for (int i = 0; i < dim; i++) {
            ASR::expr_t* arg_a = ASRUtils::fetch_ArrayConstant_value(al, a_const, i);
            if (ASR::is_a<ASR::IntegerConstant_t>(*arg_a)) {
                a[i] = array_element_from_integer<T>(
                    lf_i128_to_i64(ASRUtils::extract_int128_value(arg_a)));
            } else if (ASR::is_a<ASR::RealConstant_t>(*arg_a)) {
                a[i] = static_cast<T>(ASR::down_cast<ASR::RealConstant_t>(arg_a)->m_r);
            } else if (ASR::is_a<ASR::LogicalConstant_t>(*arg_a)) {
                a[i] = ASR::down_cast<ASR::LogicalConstant_t>(arg_a)->m_value;
            } else {
                LCOMPILERS_ASSERT(false);
            }
        }
    }

    template<typename T>
    void populate_vector_complex(Allocator &al, std::vector<T> &a, ASR::expr_t *vector_a, int dim) {
        if (!vector_a) return;
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vector_a)) {
            vector_a = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vector_a)->m_arg;
        }
        vector_a = ASRUtils::expr_value(vector_a);
        LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*vector_a));
        ASR::ArrayConstant_t *a_const = ASR::down_cast<ASR::ArrayConstant_t>(vector_a);

        for (int i = 0; i < dim; i++) {
            ASR::expr_t* arg_a = ASRUtils::fetch_ArrayConstant_value(al, a_const, i);

            if (ASR::is_a<ASR::ComplexConstructor_t>(*arg_a)) {
                arg_a = ASR::down_cast<ASR::ComplexConstructor_t>(arg_a)->m_value;
            }
            if (arg_a && ASR::is_a<ASR::ComplexConstant_t>(*arg_a)) {
                ASR::ComplexConstant_t *c_a = ASR::down_cast<ASR::ComplexConstant_t>(arg_a);
                a[i] = complex_element_from_constant<T>(c_a);
            } else {
                LCOMPILERS_ASSERT(false);
            }
        }
    }

    template<typename T>
    void evaluate_Pack(std::vector<T> &a, std::vector<bool> &b, std::vector<T> &c, std::vector<T> &res) {
        for (size_t i = 0; i < a.size(); i++) {
            if (b[i]) res.push_back(a[i]);
        }

        for (size_t i = res.size(); i < c.size(); i++) {
            res.push_back(c[i]);
        }
    }

    static inline ASR::expr_t *eval_Pack(Allocator & al,
        const Location & loc, ASR::ttype_t *return_type, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        ASRBuilder builder(al, loc);
        ASR::expr_t *array = args[0], *mask = args[1], *vector = nullptr;
        if (args.size() > 2) {
            vector = args[2];
        }
        ASR::ttype_t *type_array = ASRUtils::type_get_past_pointer(ASRUtils::type_get_past_allocatable(expr_type(array)));
        ASR::ttype_t* type_a = ASRUtils::type_get_past_array(type_array);

        int kind = ASRUtils::extract_kind_from_ttype_t(type_a);
        int dim_array = checked_integer_cast<int>(ASRUtils::get_fixed_size_of_array(type_array));
        int dim_vector = 0;

        bool is_vector_present = false;
        if (vector) is_vector_present = true;
        if (is_vector_present) {
            ASR::ttype_t *type_vector = ASRUtils::type_get_past_pointer(ASRUtils::type_get_past_allocatable(expr_type(vector)));
            dim_vector = checked_integer_cast<int>(ASRUtils::get_fixed_size_of_array(type_vector));
        }

        std::vector<bool> b(dim_array);
        populate_vector(al, b, mask, dim_array);

        // Copying the element constants keeps real(10), real(16), complex(16)
        // and integer(16) elements exact and also folds character arrays
        if (is_extended_real_or_complex(type_a) || ASRUtils::is_character(*type_a) ||
                (ASRUtils::is_integer(*type_a) && kind == 16)) {
            std::vector<ASR::expr_t*> a = constant_elements(al, array, dim_array), c, res;
            if (is_vector_present) {
                c = constant_elements(al, vector, dim_vector);
            }
            evaluate_Pack(a, b, c, res);
            return builder.ArrayConstant(res, extract_type(return_type), false);
        } else if (ASRUtils::is_real(*type_a)) {
            if (kind == 4) {
                std::vector<float> a(dim_array), c(dim_vector), res;
                populate_vector(al, a, array, dim_array);
                if (is_vector_present) {
                    populate_vector(al, c, vector, dim_vector);
                }
                evaluate_Pack(a, b, c, res);
                std::vector<ASR::expr_t*> values;
                for (auto it: res) {
                    values.push_back(EXPR(ASR::make_RealConstant_t(al, loc, it, real32)));
                }
                return builder.ArrayConstant(values, extract_type(return_type), false);
            } else if (kind == 8) {
                std::vector<double> a(dim_array), c(dim_vector), res;
                populate_vector(al, a, array, dim_array);
               if (is_vector_present) {
                    populate_vector(al, c, vector, dim_vector);
                }
                evaluate_Pack(a, b, c, res);
                std::vector<ASR::expr_t*> values;
                for (auto it: res) {
                    values.push_back(EXPR(ASR::make_RealConstant_t(al, loc, it, real64)));
                }
                return builder.ArrayConstant(values, extract_type(return_type), false);
            }
        } else if (ASRUtils::is_integer(*type_a)) {
            if (kind == 1) {
                std::vector<int8_t> a(dim_array), c(dim_vector), res;
                populate_vector(al, a, array, dim_array);
                if (is_vector_present) {
                    populate_vector(al, c, vector, dim_vector);
                }
                evaluate_Pack(a, b, c, res);
                std::vector<ASR::expr_t*> values;
                for (auto it: res) {
                    values.push_back(EXPR(ASR::make_IntegerConstant_t(al, loc, it, int8)));
                }
                return builder.ArrayConstant(values, extract_type(return_type), false);
            } else if (kind == 2) {
                std::vector<int16_t> a(dim_array), c(dim_vector), res;
                populate_vector(al, a, array, dim_array);
                if (is_vector_present) {
                    populate_vector(al, c, vector, dim_vector);
                }
                evaluate_Pack(a, b, c, res);
                std::vector<ASR::expr_t*> values;
                for (auto it: res) {
                    values.push_back(EXPR(ASR::make_IntegerConstant_t(al, loc, it, int16)));
                }
                return builder.ArrayConstant(values, extract_type(return_type), false);
            } else if (kind == 4) {
                std::vector<int32_t> a(dim_array), c(dim_vector), res;
                populate_vector(al, a, array, dim_array);
                if (is_vector_present) {
                    populate_vector(al, c, vector, dim_vector);
                }
                evaluate_Pack(a, b, c, res);
                std::vector<ASR::expr_t*> values;
                for (auto it: res) {
                    values.push_back(EXPR(ASR::make_IntegerConstant_t(al, loc, it, int32)));
                }
                return builder.ArrayConstant(values, extract_type(return_type), false);
            } else if (kind == 8) {
                std::vector<int64_t> a(dim_array), c(dim_vector), res;
                populate_vector(al, a, array, dim_array);
                if (is_vector_present) {
                    populate_vector(al, c, vector, dim_vector);
                }
                evaluate_Pack(a, b, c, res);
                std::vector<ASR::expr_t*> values;
                for (auto it: res) {
                    values.push_back(EXPR(ASR::make_IntegerConstant_t(al, loc, it, int64)));
                }
                return builder.ArrayConstant(values, extract_type(return_type), false);
            }
        } else if (ASRUtils::is_logical(*type_a)) {
            std::vector<bool> a(dim_array), c(dim_vector), res;
            populate_vector(al, a, array, dim_array);
            if (is_vector_present) {
                populate_vector(al, c, vector, dim_vector);
            }
            evaluate_Pack(a, b, c, res);
            std::vector<ASR::expr_t*> values;
                for (auto it: res) {
                    values.push_back(EXPR(ASR::make_LogicalConstant_t(al, loc, it, int32)));
                }
                return builder.ArrayConstant(values, extract_type(return_type), false);
        } else if (ASRUtils::is_complex(*type_a)) {
            if (kind == 4) {
                std::vector<std::pair<float, float>> a(dim_array), c(dim_vector), res;
                populate_vector_complex(al, a, array, dim_array);
                if (is_vector_present) {
                    populate_vector_complex(al, c, vector, dim_vector);
                }
                evaluate_Pack(a, b, c, res);
                 std::vector<ASR::expr_t*> values;
                for (auto it: res) {
                    values.push_back(EXPR(ASRUtils::make_ComplexConstant_util(al, loc, it.first, it.second, type_get_past_array(return_type))));
                }
                return builder.ArrayConstant(values, extract_type(return_type), false);
            } else if (kind == 8) {
                std::vector<std::pair<double, double>> a(dim_array), c(dim_vector), res;
                populate_vector_complex(al, a, array, dim_array);
                if (is_vector_present) {
                    populate_vector_complex(al, c, vector, dim_vector);
                }
                evaluate_Pack(a, b, c, res);
                std::vector<ASR::expr_t*> values;
                for (auto it: res) {
                    values.push_back(EXPR(ASRUtils::make_ComplexConstant_util(al, loc, it.first, it.second, type_get_past_array(return_type))));
                }
                return builder.ArrayConstant(values, extract_type(return_type), false);
            }
        }
        // Other types and kinds are not folded at compile time.
        return nullptr;
    }

    static inline ASR::asr_t* create_Pack(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args,
            diag::Diagnostics& diag) {
        ASR::expr_t *array = args[0], *mask = args[1], *vector = args[2];
        bool is_type_allocatable = false;
        bool is_vector_present = false;
        if (ASRUtils::is_allocatable(array) || ASRUtils::is_allocatable(mask)) {
            // TODO: Use Array type as return type instead of allocatable
            //  for both Array and Allocatable as input arguments.
            is_type_allocatable = true;
        }
        if (vector) {
            is_vector_present = true;
        }

        ASR::ttype_t *type_array = expr_type(array);
        ASR::ttype_t *type_mask = expr_type(mask);
        ASR::ttype_t *type_vector = nullptr;
        if (is_vector_present) type_vector = expr_type(vector);
        ASR::ttype_t *ret_type = expr_type(array);
        bool mask_logical = is_logical(*type_mask);
        if( !mask_logical ) {
            append_error(diag, "The argument `mask` in `pack` must be of type Logical", mask->base.loc);
            return nullptr;
        }
        ASR::dimension_t* array_dims = nullptr;
        ASR::dimension_t* mask_dims = nullptr;
        ASR::dimension_t* vector_dims = nullptr;
        int array_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_array, array_dims));
        int mask_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_mask, mask_dims));
        int array_dim = -1, mask_dim = -1, fixed_size_array = -1;
        fixed_size_array = checked_integer_cast<int>(ASRUtils::get_fixed_size_of_array(type_array));
        extract_value(array_dims[0].m_length, array_dim);
        if (mask_rank != 0) extract_value(mask_dims[0].m_length, mask_dim);
        // Only the evaluation at compile time needs a mask with the shape of
        // the array. At run time the scalar is used as it is, because one
        // copy per element would make the code as large as the array.
        Vec<ASR::expr_t*> scalar_mask_args; scalar_mask_args.reserve(al, 3);
        scalar_mask_args.push_back(al, array);
        scalar_mask_args.push_back(al, mask);
        if (is_vector_present) scalar_mask_args.push_back(al, vector);
        if (mask_rank == 0 && fixed_size_array != -1 &&
                all_args_evaluated(scalar_mask_args, false, false, true)) {
            Vec<ASR::expr_t*> mask_expr; mask_expr.reserve(al, fixed_size_array);
            for (int i = 0; i < fixed_size_array; i++) {
                mask_expr.push_back(al, mask);
            }
            ASR::ttype_t* mask_type = TYPE(ASR::make_Array_t(al, mask->base.loc, logical, array_dims, array_rank, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
            mask = EXPR(ASRUtils::make_ArrayConstant_t_util(al, mask->base.loc,
                    ASRUtils::set_ArrayConstant_data(mask_expr.p, mask_expr.n, logical),
                    mask_type, ASR::arraystorageType::ColMajor));
            type_mask = expr_type(mask);
            mask_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_mask, mask_dims));
        }
        int vector_rank = 0;
        if (is_vector_present) {
            vector_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_vector, vector_dims));
        }
        if (array_rank != mask_rank && mask_rank != 0) {
            append_error(diag, "The argument `mask` must be of rank " + std::to_string(array_rank) +
                ", an array with rank " + std::to_string(mask_rank) + " was provided.", mask->base.loc);
            return nullptr;
        }
         if (array_dim != -1 && mask_dim != -1 && !dimension_expr_equal(array_dims[0].m_length,
                mask_dims[0].m_length)) {
            append_error(diag, "Different shape for arguments `array` and `mask` for pack intrinsic "
                "(" + std::to_string(array_dim) + " and " + std::to_string(mask_dim) + ")", mask->base.loc);
            return nullptr;
        }
        if (is_vector_present && vector_rank != 1) {
            append_error(diag, "`pack` accepts vector of rank 1 only, provided an array "
                "with rank, " + std::to_string(vector_rank), vector->base.loc);
            return nullptr;
        }
        if (is_vector_present && !ASRUtils::check_equal_type(type_array, type_vector, array, vector)) {
            append_error(diag, "`array` and `vector` arguments of `pack` must have the same type and kind, but got " +
                ASRUtils::type_to_str_with_kind(ASRUtils::extract_type(type_array), array) + " and " +
                ASRUtils::type_to_str_with_kind(ASRUtils::extract_type(type_vector), vector), vector->base.loc);
            return nullptr;
        }

        ASRBuilder b(al, loc);
        Vec<ASR::dimension_t> result_dims; result_dims.reserve(al, 1);
        int overload_id = 2;
        if (is_vector_present) {
            result_dims.push_back(al, ArrIntrinsic::result_dim(b, vector_dims[0].m_length));
            ret_type = ASRUtils::duplicate_type(al, ret_type, &result_dims);
        } else {
            ASR::expr_t* count = nullptr;
            if (mask_rank == 0) {
                Vec<ASR::expr_t*> merge_args; merge_args.reserve(al, 3);
                ASR::expr_t* tsource = PassUtils::create_array_size_pack(al, loc, args[0], extract_n_dims_from_ttype(expr_type(args[0])));
                ASR::expr_t* fsource = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, int32));
                merge_args.push_back(al, tsource);
                merge_args.push_back(al, fsource);
                merge_args.push_back(al, mask);
                count = EXPR(Merge::create_Merge(al, loc, merge_args, diag));
            } else {
                Vec<ASR::expr_t*> args_count; args_count.reserve(al, 1); args_count.push_back(al, mask);
                count = EXPR(Count::create_Count(al, loc, args_count, diag));
            }
            result_dims.push_back(al, ArrIntrinsic::result_dim(b, count));
            ret_type = ASRUtils::duplicate_type(al, ret_type, &result_dims, ASR::array_physical_typeType::DescriptorArray, true);
            is_type_allocatable = true;
        }
        if (is_type_allocatable) {
            ret_type = TYPE(ASRUtils::make_Allocatable_t_util(al, loc,
                ASRUtils::type_get_past_allocatable_pointer(ret_type)));
        }
        Vec<ASR::expr_t*> arg_values; arg_values.reserve(al, 3);
        arg_values.push_back(al, expr_value(array)); arg_values.push_back(al, expr_value(mask));
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 3);
        m_args.push_back(al, array); m_args.push_back(al, mask);
        if (is_vector_present) {
            arg_values.push_back(al, expr_value(vector));
            m_args.push_back(al, vector);
            overload_id = 3;
        }
        ASR::expr_t *value = nullptr;
        if (all_args_evaluated(m_args, false, false, true)) {
            value = eval_Pack(al, loc, ret_type, arg_values, diag);
            if (value) {
                ret_type = ASRUtils::expr_type(value);
            }
        }
        return make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::Pack),
            m_args.p, m_args.n, overload_id, ret_type, value);
    }

    static inline ASR::expr_t *instantiate_Pack(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &m_args, int64_t overload_id,
            int /*index_kind*/) {
        declare_basic_variables("_lcompilers_pack");
        bool is_struct_type_arg = ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(arg_types[0]));
        if (is_struct_type_arg) {
            fill_func_arg_struct_type("array", duplicate_type_with_empty_dims(al, arg_types[0]), m_args[0].m_value);
        } else {
            fill_func_arg("array", duplicate_type_with_empty_dims(al, arg_types[0]));
        }
        fill_func_arg("mask", duplicate_type_with_empty_dims(al, arg_types[1]));
        if (overload_id == 3) {
            if (is_struct_type_arg) {
                fill_func_arg_struct_type("vector", duplicate_type_with_empty_dims(al, arg_types[2]), m_args[0].m_value);
            } else {
                fill_func_arg("vector", duplicate_type_with_empty_dims(al, arg_types[2]));
            }
        }
        ASR::ttype_t* ret_type = ASRUtils::duplicate_type_with_empty_dims(
            al, ASRUtils::type_get_past_pointer(
                    ASRUtils::type_get_past_allocatable(return_type)),
            ASR::array_physical_typeType::DescriptorArray, true);
        ret_type = ArrIntrinsic::result_dummy_type(al, ret_type);
        ASR::expr_t *result;
        if (is_struct_type_arg) {
            result = declare_struct_type("result", ret_type, Out, m_args[0].m_value);
        } else {
            result = declare("result", ret_type, Out);
        }
        args.push_back(al, result);
        /*
            For array of rank 2, the following code is generated:
            k = lbound(vector, 1)
            print *, k
            do i = lbound(array, 2), ubound(array, 2)
                do j = lbound(array, 1), ubound(array, 1)
                    ! print *, "mask(", j, ",", i, ") ", mask(j, i)
                    if (mask(j, i)) then
                        res(k) = array(j, i)
                        ! print *, "array(", j, ",", i, ") ", array(j, i)
                        ! print *, "res(", k, ") ", res(k)
                        k = k + 1
                    end if
                end do
            end do

            do i = k, ubound(vector, 1)
                res(k) = vector(k)
                k = k + 1
            end do
        */
        ASR::dimension_t* array_dims = nullptr;
        int array_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(arg_types[0], array_dims));
        std::vector<ASR::expr_t*> do_loop_variables;
        for (int i = 0; i < array_rank; i++) {
            do_loop_variables.push_back(declare("i_" + std::to_string(i), int32, Local));
        }
        ASR::expr_t *k = declare("k", int32, Local);
        body.push_back(al, b.Assignment(k, b.i32(1)));
        ASR::stmt_t* do_loop = PassUtils::create_do_loop_helper_pack(al, loc, do_loop_variables, args[0], args[1], result, k, array_rank);
        body.push_back(al, do_loop);

        if (overload_id == 3) {
            body.push_back(al, b.DoLoop(do_loop_variables[0], k, b.GetUBound(args[2], 1), {
                b.Assignment(b.ArrayItem_01(result, {k}), b.ArrayItem_01(args[2], {k})),
                b.Assignment(k, b.Add(k, b.i32(1)))
            }));
        }
        body.push_back(al, b.Return());
        ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, fn_sym);
        return b.Call(fn_sym, m_args, return_type, nullptr);
    }

} // namespace Pack

namespace Unpack {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 3, "`unpack` intrinsic accepts "
            "three arguments", x.base.base.loc, diagnostics);
        require_impl(x.m_args[0], "`vector` argument of `unpack` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
        require_impl(x.m_args[1], "`mask` argument of `unpack` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
        require_impl(x.m_args[2], "`field` argument of `unpack` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
    }

    template<typename T>
    void populate_vector(Allocator &al, std::vector<T> &a, ASR::expr_t *vector_a, int dim) {
        if (!vector_a) return;
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vector_a)) {
            vector_a = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vector_a)->m_arg;
        }
        vector_a = ASRUtils::expr_value(vector_a);
        LCOMPILERS_ASSERT(ASRUtils::is_value_constant(vector_a));
        for (int i = 0; i < dim; i++) {
            ASR::expr_t* arg_a {};
            if (ASR::is_a<ASR::ArrayConstant_t>(*vector_a)) {
                ASR::ArrayConstant_t *a_const = ASR::down_cast<ASR::ArrayConstant_t>(vector_a);
                arg_a = ASRUtils::fetch_ArrayConstant_value(al, a_const, i);
            } else {
                arg_a = vector_a;
            }
            if (ASR::is_a<ASR::IntegerConstant_t>(*arg_a)) {
                a[i] = array_element_from_integer<T>(
                    lf_i128_to_i64(ASRUtils::extract_int128_value(arg_a)));
            } else if (ASR::is_a<ASR::RealConstant_t>(*arg_a)) {
                a[i] = static_cast<T>(ASR::down_cast<ASR::RealConstant_t>(arg_a)->m_r);
            } else if (ASR::is_a<ASR::LogicalConstant_t>(*arg_a)) {
                a[i] = ASR::down_cast<ASR::LogicalConstant_t>(arg_a)->m_value;
            } else {
                LCOMPILERS_ASSERT(false);
            }
        }
    }

    static inline ASR::expr_t *eval_Unpack(Allocator & al,
        const Location & loc, ASR::ttype_t *return_type, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        ASR::expr_t * vector= args[0], *mask = args[1], *field = args[2];
        ASR::ttype_t *type_vector = ASRUtils::type_get_past_pointer(ASRUtils::type_get_past_allocatable(expr_type(vector)));
        ASR::ttype_t *type_mask = ASRUtils::type_get_past_pointer(ASRUtils::type_get_past_allocatable(expr_type(mask)));
        int dim_mask = checked_integer_cast<int>(ASRUtils::get_fixed_size_of_array(type_mask));
        int dim_vector = checked_integer_cast<int>(ASRUtils::get_fixed_size_of_array(type_vector));
        int k = 0;
        std::vector<bool> b(dim_mask);
        populate_vector(al, b, mask, dim_mask);

        // unpack only rearranges elements, so copy the element constants of
        // `vector` and `field` into the result. This works for every element
        // type and kind and keeps the values exact.
        std::vector<ASR::expr_t*> a = constant_elements(al, vector, dim_vector);
        std::vector<ASR::expr_t*> c = constant_elements(al, field, dim_mask);
        std::vector<ASR::expr_t*> values(dim_mask);
        for (int i = 0; i < dim_mask; i++) {
            values[i] = b[i] ? a[k++] : c[i];
        }
        // The result has the shape of `mask`, with the values above in array
        // element order.
        ASR::dimension_t *mask_dims = nullptr;
        size_t mask_rank = ASRUtils::extract_dimensions_from_ttype(type_mask, mask_dims);
        std::vector<int64_t> shape(mask_rank);
        for (size_t i = 0; i < mask_rank; i++) {
            if (!mask_dims[i].m_length || !ASRUtils::extract_value(
                    ASRUtils::expr_value(mask_dims[i].m_length), shape[i])) {
                return nullptr;
            }
        }
        ASRBuilder builder(al, loc);
        ASR::ttype_t *elem_type = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(return_type));
        return builder.ArrayConstant(values, elem_type, false,
            builder.Array(shape, elem_type));
    }

    static inline ASR::asr_t* create_Unpack(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args,
            diag::Diagnostics& diag) {
        ASR::expr_t *vector = args[0], *mask = args[1], *field = args[2];
        bool is_type_allocatable = false;
        if (ASRUtils::is_allocatable(field) || ASRUtils::is_allocatable(mask)) {
            // TODO: Use Array type as return type instead of allocatable
            //  for both Array and Allocatable as input arguments.
            is_type_allocatable = true;
        }

        ASR::ttype_t *type_vector = ASRUtils::type_get_past_allocatable_pointer(expr_type(vector));
        ASR::ttype_t *type_mask = ASRUtils::type_get_past_allocatable_pointer(expr_type(mask));
        ASR::ttype_t *type_field = ASRUtils::type_get_past_allocatable_pointer(expr_type(field));
        ASR::ttype_t *ret_type = type_field;
        bool mask_logical = is_logical(*type_mask);
        if( !mask_logical ) {
            append_error(diag, "The argument `mask` in `unpack` must be of type Logical", mask->base.loc);
            return nullptr;
        }
        ASR::dimension_t* vector_dims = nullptr;
        ASR::dimension_t* mask_dims = nullptr;
        ASR::dimension_t* field_dims = nullptr;
        int vector_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_vector, vector_dims));
        int mask_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_mask, mask_dims));
        int field_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_field, field_dims));
        bool field_is_scalar = (field_rank == 0);
        int vector_dim = -1, mask_dim = -1, field_dim = -1;
        extract_value(vector_dims[0].m_length, vector_dim);
        extract_value(mask_dims[0].m_length, mask_dim);
        if (!field_is_scalar) {
            extract_value(field_dims[0].m_length, field_dim);
        }
        if (vector_rank != 1) {
            append_error(diag, "`unpack` accepts vector of rank 1 only, provided an array "
                "with rank, " + std::to_string(vector_rank), vector->base.loc);
            return nullptr;
        }
        if (!ASRUtils::check_equal_type(type_vector, type_field, vector, field)) {
            append_error(diag, "`vector` and `field` arguments of `unpack` must have the same type and kind, but got " +
                ASRUtils::type_to_str_with_kind(ASRUtils::extract_type(type_vector), vector) + " and " +
                ASRUtils::type_to_str_with_kind(ASRUtils::extract_type(type_field), field), field->base.loc);
            return nullptr;
        }
        if (mask_rank == 0) {
            append_error(diag, "The argument `mask` in `unpack` must be an array and not a scalar", mask->base.loc);
        }
        if (!field_is_scalar && field_rank != mask_rank) {
            append_error(diag, "The argument `field` must be of rank " + std::to_string(mask_rank) +
                ", provided an array with rank, " + std::to_string(field_rank), mask->base.loc);
            return nullptr;
        }
        if (!field_is_scalar && !dimension_expr_equal(field_dims[0].m_length,
                mask_dims[0].m_length)) {
            append_error(diag, "The argument `field` must be of dimension "
                + std::to_string(mask_dim) + ", provided an array "
                "with dimension " + std::to_string(field_dim), mask->base.loc);
            return nullptr;
        }
        ASRBuilder b(al, loc);
        Vec<ASR::dimension_t> result_dims; result_dims.reserve(al, 1);
        int overload_id = 2;
        for (int i = 0; i < mask_rank; i++) {
            result_dims.push_back(al, ArrIntrinsic::result_dim(b, mask_dims[i].m_length));
        }
        ret_type = ASRUtils::duplicate_type(al, ret_type, &result_dims);
        if (is_type_allocatable) {
            ret_type = TYPE(ASRUtils::make_Allocatable_t_util(al, loc, ret_type));
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 3);
        m_args.push_back(al, vector); m_args.push_back(al, mask); m_args.push_back(al, field);
        ASR::expr_t *value = nullptr;
        if (all_args_evaluated(m_args, false, true, true)) {
            value = eval_Unpack(al, loc, ret_type, m_args, diag);
        }
        return make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::Unpack),
            m_args.p, m_args.n, overload_id, ret_type, value);
    }

    static inline ASR::expr_t *instantiate_Unpack(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &m_args, int64_t /*overload_id*/,
            int /*index_kind*/) {
        declare_basic_variables("_lcompilers_unpack");
        bool is_struct_type_vec = ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(arg_types[0]));
        bool is_struct_type_field = ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(arg_types[2]));
        if (is_struct_type_vec) {
            fill_func_arg_struct_type("vector", duplicate_type_with_empty_dims(al, arg_types[0]), m_args[0].m_value);
        } else {
            fill_func_arg("vector", duplicate_type_with_empty_dims(al, arg_types[0]));
        }
        fill_func_arg("mask", duplicate_type_with_empty_dims(al, arg_types[1]));
        ASR::ttype_t *field_type = ArrIntrinsic::assumed_length_if_not_constant(al,
            ASRUtils::type_get_past_allocatable_pointer(arg_types[2]));
        if (is_struct_type_field) {
            fill_func_arg_struct_type("field", duplicate_type_with_empty_dims(al, field_type), m_args[2].m_value);
        } else {
            fill_func_arg("field", duplicate_type_with_empty_dims(al, field_type));
        }
        ASR::ttype_t *res_type = ASRUtils::duplicate_type_with_empty_dims(
            al, ASRUtils::type_get_past_pointer(
                    ASRUtils::type_get_past_allocatable(return_type)),
            ASR::array_physical_typeType::DescriptorArray, true);
        res_type = ArrIntrinsic::result_dummy_type(al, res_type);
        ASR::expr_t *result;
        if (is_struct_type_vec) {
            result = declare_struct_type("result", res_type, Out, m_args[0].m_value);
        } else {
            result = declare("result", res_type, Out);
        }
        args.push_back(al, result);
        /*
            For array of rank 2, the following code is generated:
            k = lbound(vector, 1)
            res = field
            do i = lbound(mask, 2), ubound(mask, 2)
                do j = lbound(mask, 1), ubound(mask, 1)
                    print *, "mask(", j, i, ") = ", mask(j, i)
                    if (mask(j, i)) then
                        res(j, i) = vector(k)
                        k = k + 1
                    end if
                end do
            end do
        */
        ASR::dimension_t* array_dims = nullptr;
        int mask_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(arg_types[1], array_dims));
        std::vector<ASR::expr_t*> do_loop_variables;
        for (int i = 0; i < mask_rank; i++) {
            do_loop_variables.push_back(declare("i_" + std::to_string(i), int32, Local));
        }
        ASR::expr_t *k = declare("k", int32, Local);
        body.push_back(al, b.Assignment(k, b.GetLBound(args[0], 1)));
        body.push_back(al, b.Assignment(result, args[2]));
        ASR::stmt_t* do_loop = PassUtils::create_do_loop_helper_unpack(al, loc, do_loop_variables, args[0], args[1], result, k, mask_rank);
        body.push_back(al, do_loop);
        body.push_back(al, b.Return());
        ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, fn_sym);
        return b.Call(fn_sym, m_args, return_type, nullptr);
    }

} // namespace Unpack

namespace DotProduct {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 2, "`dot_product` intrinsic accepts exactly"
            "two arguments", x.base.base.loc, diagnostics);
        require_impl(x.m_args[0], "`vector_a` argument of `dot_product` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
        require_impl(x.m_args[1], "`vector_b` argument of `dot_product` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
    }

    template<typename T>
    static inline bool extract_complex_element(ASR::expr_t *arg, T &out) {
        if (!arg) return false;
        if (ASR::is_a<ASR::ComplexConstructor_t>(*arg)) {
            arg = ASR::down_cast<ASR::ComplexConstructor_t>(arg)->m_value;
            if (!arg) return false;
        }
        if (ASR::is_a<ASR::ComplexConstant_t>(*arg)) {
            out = complex_element_from_constant<T>(
                ASR::down_cast<ASR::ComplexConstant_t>(arg));
            return true;
        }
        if (ASR::is_a<ASR::RealConstant_t>(*arg)) {
            out = {static_cast<typename T::first_type>(
                ASR::down_cast<ASR::RealConstant_t>(arg)->m_r),
                static_cast<typename T::second_type>(0)};
            return true;
        }
        if (ASR::is_a<ASR::IntegerConstant_t>(*arg)) {
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(arg)) == 16) {
                lf_int128 v128 = ASRUtils::extract_int128_value(arg);
                using F = typename T::first_type;
                F re = std::is_same_v<F, float>
                    ? static_cast<F>(lf_i128_to_f32(v128))
                    : static_cast<F>(lf_i128_to_f64(v128));
                out = {re, static_cast<typename T::second_type>(0)};
            } else {
                out = {static_cast<typename T::first_type>(
                    ASR::down_cast<ASR::IntegerConstant_t>(arg)->m_n),
                    static_cast<typename T::second_type>(0)};
            }
            return true;
        }
        return false;
    }

    template<typename T>
    static inline bool extract_scalar_element(ASR::expr_t *arg, T &out) {
        if (!arg) return false;
        if (ASR::is_a<ASR::IntegerConstant_t>(*arg)) {
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(arg)) == 16) {
                lf_int128 v128 = ASRUtils::extract_int128_value(arg);
                if constexpr (std::is_same_v<T, float>) {
                    out = lf_i128_to_f32(v128);
                } else if constexpr (std::is_floating_point_v<T>) {
                    out = static_cast<T>(lf_i128_to_f64(v128));
                } else {
                    out = array_element_from_integer<T>(lf_i128_to_i64(v128));
                }
            } else {
                out = array_element_from_integer<T>(
                    ASR::down_cast<ASR::IntegerConstant_t>(arg)->m_n);
            }
            return true;
        }
        if (ASR::is_a<ASR::RealConstant_t>(*arg)) {
            out = static_cast<T>(ASR::down_cast<ASR::RealConstant_t>(arg)->m_r);
            return true;
        }
        if (ASR::is_a<ASR::LogicalConstant_t>(*arg)) {
            out = static_cast<T>(ASR::down_cast<ASR::LogicalConstant_t>(arg)->m_value);
            return true;
        }
        return false;
    }

    template<typename T>
    bool populate_vector_complex(Allocator &al, std::vector<T> &a, std::vector<T>& b, ASR::expr_t *vector_a, ASR::expr_t* vector_b, int dim) {
        vector_a = ASRUtils::expr_value(vector_a);
        vector_b = ASRUtils::expr_value(vector_b);
        if (!vector_a || !vector_b) return false;
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vector_a)) {
            vector_a = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vector_a)->m_arg;
        }
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vector_b)) {
            vector_b = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vector_b)->m_arg;
        }
        if (!ASR::is_a<ASR::ArrayConstant_t>(*vector_a) || !ASR::is_a<ASR::ArrayConstant_t>(*vector_b)) {
            return false;
        }
        ASR::ArrayConstant_t *a_const = ASR::down_cast<ASR::ArrayConstant_t>(vector_a);
        ASR::ArrayConstant_t *b_const = ASR::down_cast<ASR::ArrayConstant_t>(vector_b);

        for (int i = 0; i < dim; i++) {
            ASR::expr_t* arg_a = ASRUtils::fetch_ArrayConstant_value(al, a_const, i);
            ASR::expr_t* arg_b = ASRUtils::fetch_ArrayConstant_value(al, b_const, i);
            if (!extract_complex_element(arg_a, a[i]) || !extract_complex_element(arg_b, b[i])) {
                return false;
            }
        }
        return true;
    }

    template<typename T>
    bool populate_vector(Allocator &al, std::vector<T> &a, std::vector<T>& b, ASR::expr_t *vector_a, ASR::expr_t* vector_b, int dim) {
        vector_a = ASRUtils::expr_value(vector_a);
        vector_b = ASRUtils::expr_value(vector_b);
        if (!vector_a || !vector_b) return false;
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vector_a)) {
            vector_a = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vector_a)->m_arg;
        }
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vector_b)) {
            vector_b = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vector_b)->m_arg;
        }
        if (!ASR::is_a<ASR::ArrayConstant_t>(*vector_a) || !ASR::is_a<ASR::ArrayConstant_t>(*vector_b)) {
            return false;
        }
        ASR::ArrayConstant_t *a_const = ASR::down_cast<ASR::ArrayConstant_t>(vector_a);
        ASR::ArrayConstant_t *b_const = ASR::down_cast<ASR::ArrayConstant_t>(vector_b);

        for (int i = 0; i < dim; i++) {
            ASR::expr_t* arg_a = ASRUtils::fetch_ArrayConstant_value(al, a_const, i);
            ASR::expr_t* arg_b = ASRUtils::fetch_ArrayConstant_value(al, b_const, i);
            T va{}, vb{};
            if (!extract_scalar_element(arg_a, va) || !extract_scalar_element(arg_b, vb)) {
                return false;
            }
            a[i] = va;
            b[i] = vb;
        }
        return true;
    }

    // Folds dot_product of real(10), real(16) or complex(16) array constants
    // exactly, in their host value type `T` (see ASRUtils::ExtendedReal).
    template <typename T>
    static inline ASR::expr_t *eval_extended_dot_product(Allocator &al, const Location &loc,
            ASR::ttype_t *return_type, ASR::expr_t *vector_a, ASR::expr_t *vector_b, int dim) {
        using R = ASRUtils::ExtendedReal<T>;
        vector_a = ASRUtils::expr_value(vector_a);
        vector_b = ASRUtils::expr_value(vector_b);
        if (!vector_a || !vector_b) return nullptr;
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vector_a)) {
            vector_a = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vector_a)->m_arg;
        }
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vector_b)) {
            vector_b = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vector_b)->m_arg;
        }
        if (!ASR::is_a<ASR::ArrayConstant_t>(*vector_a) ||
                !ASR::is_a<ASR::ArrayConstant_t>(*vector_b)) {
            return nullptr;
        }
        ASR::ArrayConstant_t *a_const = ASR::down_cast<ASR::ArrayConstant_t>(vector_a);
        ASR::ArrayConstant_t *b_const = ASR::down_cast<ASR::ArrayConstant_t>(vector_b);
        bool is_complex = ASRUtils::is_complex(*ASRUtils::extract_type(return_type));
        T re = R::from_double(0.0), im = R::from_double(0.0);
        for (int i = 0; i < dim; i++) {
            ASR::expr_t *ea = ASRUtils::fetch_ArrayConstant_value(al, a_const, i);
            ASR::expr_t *eb = ASRUtils::fetch_ArrayConstant_value(al, b_const, i);
            if (is_complex) {
                T ar, ai, br, bi;
                if (!R::get_complex(ea, ar, ai) || !R::get_complex(eb, br, bi)) {
                    return nullptr;
                }
                // conjg(a) * b
                re = R::add(re, R::add(R::mul(ar, br), R::mul(ai, bi)));
                im = R::add(im, R::sub(R::mul(ar, bi), R::mul(ai, br)));
            } else {
                re = R::add(re, R::mul(R::get(ea), R::get(eb)));
            }
        }
        if (is_complex) {
            return R::make_complex(al, loc, re, im, return_type);
        }
        return R::make(al, loc, re, return_type);
    }

    static inline ASR::expr_t *eval_DotProduct(Allocator & al,
        const Location & loc, ASR::ttype_t *return_type, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        ASR::expr_t *vector_a = args[0], *vector_b = args[1];
        ASR::ttype_t *type_vector_a = ASRUtils::type_get_past_pointer(ASRUtils::type_get_past_allocatable(expr_type(vector_a)));
        ASR::ttype_t *type_a = ASRUtils::type_get_past_array(type_vector_a);

        int kind_a = ASRUtils::extract_kind_from_ttype_t(type_a);
        int dim = checked_integer_cast<int>(ASRUtils::get_fixed_size_of_array(type_vector_a));

        if (dim < 0) return nullptr;
        if (dim == 0) {
            if (ASRUtils::is_integer(*return_type)) {
                return ASRUtils::make_IntegerConstant_util(al, loc, 0, return_type);
            } else if (ASRUtils::is_real(*return_type)) {
                return ASRUtils::make_RealConstant_util(al, loc, 0.0, return_type);
            } else if (ASRUtils::is_logical(*return_type)) {
                return make_ConstantWithType(make_LogicalConstant_t, false, return_type, loc);
            } else if (ASRUtils::is_complex(*return_type)) {
                return EXPR(ASRUtils::make_ComplexConstant_util(al, loc, 0.0, 0.0, return_type));
            }
            return nullptr;
        }

        ASR::ttype_t *type_vector_b = ASRUtils::type_get_past_pointer(ASRUtils::type_get_past_allocatable(expr_type(vector_b)));
        ASR::ttype_t *type_b = ASRUtils::type_get_past_array(type_vector_b);
        int kind_b = ASRUtils::extract_kind_from_ttype_t(type_b);
        bool kind16_a = kind_a == 16 && (ASRUtils::is_real(*type_a) || ASRUtils::is_complex(*type_a));
        bool kind16_b = kind_b == 16 && (ASRUtils::is_real(*type_b) || ASRUtils::is_complex(*type_b));
        if (kind16_a || kind16_b) {
            if (!(kind16_a && kind16_b)) return nullptr;
            return eval_extended_dot_product<lf_float128>(al, loc, return_type,
                vector_a, vector_b, dim);
        }
        bool real10_a = kind_a == 10 && ASRUtils::is_real(*type_a);
        bool real10_b = kind_b == 10 && ASRUtils::is_real(*type_b);
        if (real10_a || real10_b) {
            if (!(real10_a && real10_b)) return nullptr;
            return eval_extended_dot_product<long double>(al, loc, return_type,
                vector_a, vector_b, dim);
        }

        int ret_kind = ASRUtils::extract_kind_from_ttype_t(return_type);
        if (ASRUtils::is_real(*return_type)) {
            if (ret_kind == 4) {
                std::vector<float> a(dim), b(dim);
                if (!populate_vector(al, a, b, vector_a, vector_b, dim)) return nullptr;
                float result = std::inner_product(a.begin(), a.end(), b.begin(), 0.0f);
                return ASRUtils::make_RealConstant_util(al, loc, result, return_type);
            } else if (ret_kind == 8) {
                std::vector<double> a(dim), b(dim);
                if (!populate_vector(al, a, b, vector_a, vector_b, dim)) return nullptr;
                double result = std::inner_product(a.begin(), a.end(), b.begin(), 0.0);
                return ASRUtils::make_RealConstant_util(al, loc, result, return_type);
            }
        } else if (ASRUtils::is_integer(*return_type)) {
            if (ret_kind == 1) {
                std::vector<int8_t> a(dim), b(dim);
                if (!populate_vector(al, a, b, vector_a, vector_b, dim)) return nullptr;
                int8_t result = std::inner_product(a.begin(), a.end(), b.begin(), int8_t{0});
                return make_ConstantWithType(make_IntegerConstant_t, result, return_type, loc);
            } else if (ret_kind == 2) {
                std::vector<int16_t> a(dim), b(dim);
                if (!populate_vector(al, a, b, vector_a, vector_b, dim)) return nullptr;
                int16_t result = std::inner_product(a.begin(), a.end(), b.begin(), int16_t{0});
                return make_ConstantWithType(make_IntegerConstant_t, result, return_type, loc);
            } else if (ret_kind == 4) {
                std::vector<int32_t> a(dim), b(dim);
                if (!populate_vector(al, a, b, vector_a, vector_b, dim)) return nullptr;
                int32_t result = std::inner_product(a.begin(), a.end(), b.begin(), int32_t{0});
                return make_ConstantWithType(make_IntegerConstant_t, result, return_type, loc);
            } else if (ret_kind == 8) {
                std::vector<int64_t> a(dim), b(dim);
                if (!populate_vector(al, a, b, vector_a, vector_b, dim)) return nullptr;
                int64_t result = std::inner_product(a.begin(), a.end(), b.begin(), int64_t{0});
                return make_ConstantWithType(make_IntegerConstant_t, result, return_type, loc);
            } else if (ret_kind == 16) {
                ASR::expr_t* va_val = ASRUtils::expr_value(vector_a);
                ASR::expr_t* vb_val = ASRUtils::expr_value(vector_b);
                if (!va_val || !vb_val) return nullptr;
                if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*va_val)) {
                    va_val = ASR::down_cast<ASR::ArrayPhysicalCast_t>(va_val)->m_arg;
                }
                if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vb_val)) {
                    vb_val = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vb_val)->m_arg;
                }
                if (!ASR::is_a<ASR::ArrayConstant_t>(*va_val) || !ASR::is_a<ASR::ArrayConstant_t>(*vb_val)) {
                    return nullptr;
                }
                ASR::ArrayConstant_t* ac = ASR::down_cast<ASR::ArrayConstant_t>(va_val);
                ASR::ArrayConstant_t* bc = ASR::down_cast<ASR::ArrayConstant_t>(vb_val);
                lf_int128 acc = lf_i128_zero();
                for (int i = 0; i < dim; i++) {
                    ASR::expr_t* ea = ASRUtils::fetch_ArrayConstant_value(al, ac, i);
                    ASR::expr_t* eb = ASRUtils::fetch_ArrayConstant_value(al, bc, i);
                    if (!ea || !eb || !ASR::is_a<ASR::IntegerConstant_t>(*ea) || !ASR::is_a<ASR::IntegerConstant_t>(*eb)) {
                        return nullptr;
                    }
                    acc = lf_i128_add(acc, lf_i128_mul(
                        ASRUtils::extract_int128_value(ea),
                        ASRUtils::extract_int128_value(eb)));
                }
                return ASRUtils::make_IntegerConstant_i16(al, loc, acc, return_type);
            }
        } else if (ASRUtils::is_logical(*return_type)) {
            std::vector<bool> a(dim), b(dim);
            if (!populate_vector(al, a, b, vector_a, vector_b, dim)) return nullptr;
            bool result = false;
            for (int i = 0; i < dim; i++) {
                result = result || (a[i] && b[i]);
            }
            return make_ConstantWithType(make_LogicalConstant_t, result, return_type, loc);
        } else if (ASRUtils::is_complex(*return_type)) {
            if (ret_kind == 4) {
                std::vector<std::pair<float, float>> a(dim), b(dim);
                if (!populate_vector_complex(al, a, b, vector_a, vector_b, dim)) return nullptr;
                std::pair<float, float> result = {0.0f, 0.0f};
                for (int i = 0; i < dim; i++) {
                    result.first += a[i].first * b[i].first + (a[i].second * b[i].second);
                    result.second += a[i].first * b[i].second + ((-a[i].second)* b[i].first);
                }
                return EXPR(ASRUtils::make_ComplexConstant_util(al, loc, result.first, result.second, return_type));
            } else if (ret_kind == 8) {
                std::vector<std::pair<double, double>> a(dim), b(dim);
                if (!populate_vector_complex(al, a, b, vector_a, vector_b, dim)) return nullptr;
                std::pair<double, double> result = {0.0, 0.0};
                for (int i = 0; i < dim; i++) {
                    result.first += a[i].first * b[i].first + (a[i].second * b[i].second);
                    result.second += a[i].first * b[i].second + ((-a[i].second)* b[i].first);
                }
                return EXPR(ASRUtils::make_ComplexConstant_util(al, loc, result.first, result.second, return_type));
            }
        }
        // Other types and kinds are not folded at compile time.
        return nullptr;
    }

    static inline ASR::asr_t* create_DotProduct(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args,
            diag::Diagnostics& diag) {
        ASR::expr_t *matrix_a = args[0], *matrix_b = args[1];
        ASR::ttype_t *type_a = expr_type(matrix_a);
        ASR::ttype_t *type_b = expr_type(matrix_b);
        ASR::ttype_t *ret_type = nullptr;
        bool matrix_a_numeric = is_integer(*type_a) ||
                                is_real(*type_a) ||
                                is_complex(*type_a);
        bool matrix_a_logical = is_logical(*type_a);
        bool matrix_b_numeric = is_integer(*type_b) ||
                                is_real(*type_b) ||
                                is_complex(*type_b);
        bool matrix_b_logical = is_logical(*type_b);
        if ( !matrix_a_numeric && !matrix_a_logical ) {
            append_error(diag, "The argument `matrix_a` in `dot_product` must be of type Integer, "
                "Real, Complex or Logical", matrix_a->base.loc);
            return nullptr;
        } else if ( matrix_a_numeric ) {
            if( !matrix_b_numeric ) {
                append_error(diag, "The argument `matrix_b` in `dot_product` must be of type "
                    "Integer, Real or Complex if first matrix is of numeric "
                    "type", matrix_b->base.loc);
                    return nullptr;
            }
        } else {
            if( !matrix_b_logical ) {
                append_error(diag, "The argument `matrix_b` in `dot_product` must be of type Logical"
                    " if first matrix is of Logical type", matrix_b->base.loc);
                return nullptr;
            }
        }
        ret_type = ArrIntrinsic::promoted_product_element_type(al, loc, type_a, type_b);
        ASR::dimension_t* matrix_a_dims = nullptr;
        ASR::dimension_t* matrix_b_dims = nullptr;
        int matrix_a_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_a, matrix_a_dims));
        int matrix_b_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_b, matrix_b_dims));
        if ( matrix_a_rank != 1) {
            append_error(diag, "`dot_product` accepts arrays of rank 1 only, provided an array "
                "with rank, " + std::to_string(matrix_a_rank), matrix_a->base.loc);
            return nullptr;
        } else if ( matrix_b_rank != 1 ) {
            append_error(diag, "`dot_product` accepts arrays of rank 1 only, provided an array "
                "with rank, " + std::to_string(matrix_b_rank), matrix_b->base.loc);
            return nullptr;
        }

        int overload_id = 1;
        int matrix_a_dim_1 = -1, matrix_b_dim_1 = -1;
        if ( !dimension_expr_equal(matrix_a_dims[0].m_length, matrix_b_dims[0].m_length) ) {
            extract_value(matrix_a_dims[0].m_length, matrix_a_dim_1);
            extract_value(matrix_b_dims[0].m_length, matrix_b_dim_1);
            if (matrix_a_dim_1 != -1 && matrix_b_dim_1 != -1) {
                append_error(diag, "The argument `matrix_b` must be of dimension "
                    + std::to_string(matrix_a_dim_1) + ", provided an array "
                    "with dimension " + std::to_string(matrix_b_dim_1) +
                    " in `matrix_b('n')`", matrix_b->base.loc);
                return nullptr;
            }
        }

        ASR::expr_t *value = nullptr;
        if (all_args_evaluated(args, false, false, true)) {
            value = eval_DotProduct(al, loc, ret_type, args, diag);
        }
        return make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::DotProduct),
            args.p, args.n, overload_id, ret_type, value);
    }

    static inline ASR::expr_t *instantiate_DotProduct(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &m_args, int64_t /*overload_id*/,
            int index_kind) {
        declare_basic_variables("_lcompilers_dot_product");
        fill_func_arg("matrix_a", duplicate_type_with_empty_dims(al, arg_types[0]));
        fill_func_arg("matrix_b", duplicate_type_with_empty_dims(al, arg_types[1]));
        ASR::expr_t *result = declare("result", return_type, ReturnVar);
        ASR::expr_t *i = declare("i", int32, Local);
        /*
            res = 0
            do i = b.GetLBound(matrix_a, 1), b.GetUBound(matrix_a, 1)
                res = res + matrix_a(i) * matrix_b(i)
            end do
        */
        ASR::expr_t *a_elem = ArrIntrinsic::cast_element_to_type(al, loc,
            b.ArrayItem_01(args[0], {i}), return_type);
        ASR::expr_t *b_elem = ArrIntrinsic::cast_element_to_type(al, loc,
            b.ArrayItem_01(args[1], {i}), return_type);
        if (is_logical(*return_type)) {
            body.push_back(al, b.Assignment(result, ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc, false, return_type))));
            body.push_back(al, b.DoLoop(i, b.GetLBound(args[0], 1), b.GetUBound(args[0], 1), {
                b.Assignment(result, b.Or(result, b.And(a_elem, b_elem)))
            }));
        } else if (is_complex(*return_type)) {
            body.push_back(al, b.Assignment(result, EXPR(ASRUtils::make_ComplexConstant_util(al, loc, 0.0, 0.0, return_type))));

            Vec<ASR::call_arg_t> new_args_conjg; new_args_conjg.reserve(al, 1);
            ASR::call_arg_t call_arg; call_arg.loc = loc;
            call_arg.m_value = a_elem;
            new_args_conjg.push_back(al, call_arg);

            Vec<ASR::ttype_t*> arg_types_conjg; arg_types_conjg.reserve(al, 1);
            arg_types_conjg.push_back(al, return_type);

            ASR::expr_t* func_call_conjg = Conjg::instantiate_Conjg(al, loc, scope, arg_types_conjg, return_type, new_args_conjg, 0, index_kind);
            body.push_back(al, b.DoLoop(i, b.GetLBound(args[0], 1), b.GetUBound(args[0], 1), {
                b.Assignment(result, b.Add(result, EXPR(ASR::make_ComplexBinOp_t(al, loc, func_call_conjg, ASR::binopType::Mul, b_elem, return_type, nullptr))))
            }, nullptr));
        } else if (is_real(*return_type)) {
            body.push_back(al, b.Assignment(result, ASRUtils::make_RealConstant_util(al, loc, 0.0, return_type)));
            body.push_back(al, b.DoLoop(i, b.GetLBound(args[0], 1), b.GetUBound(args[0], 1), {
                b.Assignment(result, b.Add(result, b.Mul(a_elem, b_elem)))
            }, nullptr));
        } else {
            body.push_back(al, b.Assignment(result, b.i_t(0, return_type)));
            body.push_back(al, b.DoLoop(i, b.GetLBound(args[0], 1), b.GetUBound(args[0], 1), {
                b.Assignment(result, b.Add(result, b.Mul(a_elem, b_elem)))
            }, nullptr));
        }
        body.push_back(al, b.Return());
        ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, fn_sym);
        return b.Call(fn_sym, m_args, return_type, nullptr);
    }

} // namespace DotProduct

namespace Transpose {

    static inline void verify_args(const ASR::IntrinsicArrayFunction_t &x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 1, "`transpose` intrinsic accepts exactly"
            "one arguments", x.base.base.loc, diagnostics);
        require_impl(x.m_args[0], "`matrix` argument of `transpose` intrinsic "
            "cannot be nullptr", x.base.base.loc, diagnostics);
    }

    static inline ASR::expr_t *eval_Transpose(Allocator &al,
        const Location &loc, ASR::ttype_t *return_type, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        ASR::expr_t *matrix = args[0];
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*matrix)) {
            matrix = ASR::down_cast<ASR::ArrayPhysicalCast_t>(matrix)->m_arg;
        }
        matrix = ASRUtils::expr_value(matrix);
        if (!matrix || !ASR::is_a<ASR::ArrayConstant_t>(*matrix)) {
            return nullptr;
        }
        ASR::ArrayConstant_t *a = ASR::down_cast<ASR::ArrayConstant_t>(matrix);
        ASR::ttype_t *type_a = a->m_type;
        ASR::dimension_t *dims = nullptr;
        int rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_a, dims));
        if (rank != 2) return nullptr;
        int64_t nrows = -1, ncols = -1;
        if (!dims[0].m_length || !ASRUtils::extract_value(
                ASRUtils::expr_value(dims[0].m_length), nrows)) return nullptr;
        if (!dims[1].m_length || !ASRUtils::extract_value(
                ASRUtils::expr_value(dims[1].m_length), ncols)) return nullptr;
        int64_t total = nrows * ncols;

        ASR::ttype_t *elem_type = ASRUtils::type_get_past_array(type_a);
        ASRBuilder builder(al, loc);

        std::vector<ASR::expr_t*> values(total);
        for (int64_t i = 0; i < nrows; i++) {
            for (int64_t j = 0; j < ncols; j++) {
                // Column-major: a(i,j) is at index i + j*nrows
                // Transposed: result(j,i) is at index j + i*ncols
                ASR::expr_t *elem = ASRUtils::fetch_ArrayConstant_value(
                    al, a, i + j * nrows);
                values[j + i * ncols] = elem;
            }
        }
        return builder.ArrayConstant(values, elem_type, false, return_type);
    }

    static inline ASR::asr_t* create_Transpose(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args,
            diag::Diagnostics& diag) {
        ASR::expr_t *matrix_a = args[0];
        bool is_type_allocatable = false;
        if (ASRUtils::is_allocatable(matrix_a)) {
            // TODO: Use Array type as return type instead of allocatable
            //  for both Array and Allocatable as input arguments.
            is_type_allocatable = true;
        }
        ASR::ttype_t *type_a = expr_type(matrix_a);
        ASR::ttype_t *ret_type = nullptr;
        ret_type = extract_type(type_a);
        ASR::dimension_t* matrix_a_dims = nullptr;
        int matrix_a_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(type_a, matrix_a_dims));
        if ( matrix_a_rank != 2 ) {
            append_error(diag, "`transpose` accepts arrays of rank 2 only, provided an array "
                "with rank, " + std::to_string(matrix_a_rank), matrix_a->base.loc);
            return nullptr;
        }
        ASRBuilder b(al, loc);
        Vec<ASR::dimension_t> result_dims; result_dims.reserve(al, 2);
        int overload_id = 2;
        result_dims.push_back(al, ArrIntrinsic::result_dim(b,
            matrix_a_dims[1].m_length));
        result_dims.push_back(al, ArrIntrinsic::result_dim(b,
            matrix_a_dims[0].m_length));
        ret_type = ASRUtils::duplicate_type(al, ret_type, &result_dims);
        if (is_type_allocatable) {
            ret_type = TYPE(ASRUtils::make_Allocatable_t_util(al, loc, ret_type));
        }
        ASR::expr_t *value = nullptr;
        if (all_args_evaluated(args)) {
            value = eval_Transpose(al, loc, ret_type, args, diag);
        } else {
            // Check if args can be evaluated after looking through casts
            bool can_eval = true;
            for (size_t i = 0; i < args.size(); i++) {
                ASR::expr_t* arg = args[i];
                if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*arg)) {
                    arg = ASR::down_cast<ASR::ArrayPhysicalCast_t>(arg)->m_arg;
                }
                ASR::expr_t* a_value = ASRUtils::expr_value(arg);
                if (!ASRUtils::is_value_constant(a_value)) {
                    can_eval = false;
                    break;
                }
            }
            if (can_eval) {
                value = eval_Transpose(al, loc, ret_type, args, diag);
            }
        }
        return make_IntrinsicArrayFunction_t_util(al, loc,
            static_cast<int64_t>(IntrinsicArrayFunctions::Transpose),
            args.p, args.n, overload_id, ret_type, value);
    }

    static inline ASR::expr_t *instantiate_Transpose(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &m_args, int64_t /*overload_id*/,
            int /*index_kind*/) {
        /*
            do i = lbound(m,1), ubound(m,1)
                do j = lbound(m,2), ubound(m,2)
                    result(j,i) = m(i,j)
                end do
            end do
         */
        declare_basic_variables("_lcompilers_transpose");
        // The derived type of the elements of `matrix_a_t` and `result`
        ASR::symbol_t* struct_decl = ASR::is_a<ASR::StructType_t>(
                *ASRUtils::extract_type(arg_types[0]))
            ? ASRUtils::get_struct_sym_from_struct_expr(m_args[0].m_value)
            : nullptr;
        args.push_back(al, b.Variable(fn_symtab, "matrix_a_t",
            duplicate_type_with_empty_dims(al, arg_types[0]),
            ASR::intentType::In, struct_decl));
        ASR::ttype_t* return_type_ = return_type;
        if( !ASRUtils::is_fixed_size_array(return_type) ) {
            bool is_allocatable = ASRUtils::is_allocatable(return_type);
            Vec<ASR::dimension_t> empty_dims;
            empty_dims.reserve(al, 2);
            for( int idim = 0; idim < 2; idim++ ) {
                ASR::dimension_t empty_dim;
                empty_dim.loc = loc;
                empty_dim.m_start = nullptr;
                empty_dim.m_length = nullptr;
                empty_dims.push_back(al, empty_dim);
            }
            return_type_ = ASRUtils::make_Array_t_util(al, loc,
                ASRUtils::extract_type(return_type_), empty_dims.p, empty_dims.size());
            if( is_allocatable ) {
                return_type_ = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc, return_type_));
            }
        }
        return_type_ = ArrIntrinsic::result_dummy_type(al, return_type_);
        ASR::expr_t *result = b.Variable(fn_symtab, "result", return_type_,
            ASR::intentType::Out, struct_decl);
        args.push_back(al, result);
        ASR::expr_t *i = declare("i", int32, Local);
        ASR::expr_t *j = declare("j", int32, Local);
        body.push_back(al, b.DoLoop(i, b.GetLBound(args[0], 1), b.GetUBound(args[0], 1), {
            b.DoLoop(j, b.GetLBound(args[0], 2), b.GetUBound(args[0], 2), {
                b.Assignment(b.ArrayItem_01(result, {j, i}), b.ArrayItem_01(args[0], {i, j}))
            }, nullptr)
        }, nullptr));
        body.push_back(al, b.Return());
        ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, fn_sym);
        return b.Call(fn_sym, m_args, return_type, nullptr);
    }

} // namespace Transpose

/*
A reduction with a scalar result over an elementwise array expression, such
as `sum(a(i:j) * b(i:j))`, `count(x > 0.5)` or `dot_product(a * 2, b)`, is
lowered by array_op into one loop nest that accumulates the elements of the
expression, so that the expression is never evaluated into an array
temporary (array_struct_temporary does not create one for it). The loop has
the initial value, operation and element order of the generated function of
the reduction (see instantiate_ArrIntrinsic, AnyAll::instantiate_AnyAll,
Count::instantiate_Count and DotProduct::instantiate_DotProduct), so the
result is the same.
*/
namespace ElementwiseReduction {

    static inline bool has_elementwise_element_type(ASR::expr_t* x) {
        ASR::ttype_t* type = ASRUtils::extract_type(ASRUtils::expr_type(x));
        return ASR::is_a<ASR::Integer_t>(*type) || ASR::is_a<ASR::Real_t>(*type) ||
            ASR::is_a<ASR::Complex_t>(*type) || ASR::is_a<ASR::Logical_t>(*type);
    }

    // Whether `x` is a component of a scalar that the loop can evaluate again
    // for each element, i.e. without a reference to a function, unlike
    // `s(next())%a`
    static inline bool is_component_of_scalar(ASR::expr_t* x) {
        class FunctionReferenceFinder:
                public ASR::BaseWalkVisitor<FunctionReferenceFinder> {
            public:
            bool found = false;
            FunctionReferenceFinder() { visit_compile_time_value = false; }
            void visit_FunctionCall(const ASR::FunctionCall_t& /*x*/) { found = true; }
            void visit_ttype(const ASR::ttype_t& /*x*/) {}
        };
        if (!ASR::is_a<ASR::StructInstanceMember_t>(*x)) {
            return false;
        }
        ASR::expr_t* base = ASR::down_cast<ASR::StructInstanceMember_t>(x)->m_v;
        if (ASRUtils::is_array(ASRUtils::expr_type(base))) {
            return false;
        }
        FunctionReferenceFinder finder;
        finder.visit_expr(*base);
        return !finder.found;
    }

    // Whether `x` is a selection with vector subscripts, such as `a(idx)` or
    // `s%a(i, idx)`, that the loop indexes in place as `a(idx(k))`: its base
    // and vector subscripts are variables or components of scalar ones, and
    // its scalar subscripts can be evaluated again for each element.
    static inline bool is_vector_subscripted_designator(ASR::expr_t* x) {
        x = ASRUtils::get_past_array_physical_cast(x);
        if (!ASR::is_a<ASR::ArrayItem_t>(*x) ||
                !ASRUtils::is_vector_subscripted_selection(x) ||
                ASRUtils::is_simd_array(x)) {
            return false;
        }
        auto is_whole_array = [](ASR::expr_t* e) {
            e = ASRUtils::get_past_array_physical_cast(e);
            return ASR::is_a<ASR::Var_t>(*e) || is_component_of_scalar(e);
        };
        ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(x);
        if (!is_whole_array(item->m_v)) {
            return false;
        }
        for (size_t i = 0; i < item->n_args; i++) {
            ASR::expr_t* subscript = item->m_args[i].m_right;
            if (item->m_args[i].m_left || item->m_args[i].m_step || !subscript) {
                return false;
            }
            ASR::ttype_t* type = ASRUtils::expr_type(subscript);
            if (!ASRUtils::is_integer(*type)) {
                return false;
            }
            if (ASRUtils::is_array(type) ? !is_whole_array(subscript) :
                    !PassUtils::is_reevaluable_integer_expr(subscript, true, true)) {
                return false;
            }
        }
        return true;
    }

    // Whether the array `x` is a variable, or a section of one, that the
    // loop indexes in place.
    static inline bool is_designator(ASR::expr_t* x) {
        x = ASRUtils::get_past_array_physical_cast(x);
        if (ASRUtils::is_assumed_rank_array(ASRUtils::expr_type(x))) {
            return false;
        }
        switch (x->type) {
            case ASR::exprType::Var: {
                return true;
            }
            case ASR::exprType::ArraySection: {
                ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(x);
                return !ASRUtils::is_array_indexed_with_array_indices(section) &&
                    (ASR::is_a<ASR::Var_t>(*section->m_v) ||
                     (ASR::is_a<ASR::StructInstanceMember_t>(*section->m_v) &&
                      !ASRUtils::is_array(ASRUtils::expr_type(
                          ASR::down_cast<ASR::StructInstanceMember_t>(section->m_v)->m_v))));
            }
            case ASR::exprType::StructInstanceMember: {
                return !ASRUtils::is_array(ASRUtils::expr_type(
                    ASR::down_cast<ASR::StructInstanceMember_t>(x)->m_v));
            }
            case ASR::exprType::ArrayItem: {
                return is_vector_subscripted_designator(x);
            }
            default: {
                return false;
            }
        }
    }

    static inline bool is_elementwise_operation(ASR::expr_t* x);

    // Whether `x` is a scalar, which is the same for every element, or an
    // array that the loop reads element by element.
    static inline bool is_elementwise_operand(ASR::expr_t* x) {
        if (x == nullptr) {
            return true;
        }
        x = ASRUtils::get_past_array_broadcast(x);
        if (!ASRUtils::is_array(ASRUtils::expr_type(x))) {
            return true;
        }
        return has_elementwise_element_type(x) &&
            (is_designator(x) || is_elementwise_operation(x));
    }

    // Whether the elemental reference `call` passes an array to an optional
    // dummy. It may be absent, and has no elements for the loop to read then.
    // The actual argument does not tell: it can be replaced by a pointer
    // while the statement is prepared, which must not change the answer.
    static inline bool passes_array_to_optional_dummy(const ASR::FunctionCall_t& call,
            const ASR::Function_t& function) {
        for (size_t i = 0; i < call.n_args && i < function.n_args; i++) {
            ASR::expr_t* arg = call.m_args[i].m_value;
            ASR::Variable_t* dummy = ASRUtils::expr_to_variable_or_null(function.m_args[i]);
            if (arg != nullptr && dummy != nullptr &&
                    dummy->m_presence == ASR::presenceType::Optional &&
                    ASRUtils::is_array(ASRUtils::expr_type(arg))) {
                return true;
            }
        }
        return false;
    }

    // Whether `x` is a reference to a pure elemental function that is
    // invoked once for each element of its array actuals, so that the loop
    // can evaluate it element by element instead of once into an array
    // temporary. A function that may write to a module variable, through a
    // saved local or an impure definition, is not.
    static inline bool is_elemental_function_reference(ASR::expr_t* x) {
        if (!ASR::is_a<ASR::FunctionCall_t>(*x)) {
            return false;
        }
        ASR::FunctionCall_t* call = ASR::down_cast<ASR::FunctionCall_t>(x);
        if (call->m_dt != nullptr || call->m_value != nullptr ||
                !ASRUtils::is_array(call->m_type) ||
                !ASRUtils::is_elemental(call->m_name)) {
            return false;
        }
        ASR::symbol_t* symbol = ASRUtils::symbol_get_past_external(call->m_name);
        if (!ASR::is_a<ASR::Function_t>(*symbol)) {
            return false;
        }
        ASR::Function_t* function = ASR::down_cast<ASR::Function_t>(symbol);
        return !passes_array_to_optional_dummy(*call, *function) &&
            ASRUtils::is_side_effect_free_function(*function);
    }

    // Whether `x` is an array computed element by element from its operands
    // by intrinsic operations, and elemental intrinsic functions if
    // `elemental_functions`, only, with `operand` true for each operand.
    // A reference to a pure elemental function is one of them if
    // `elemental_calls`.
    template <typename Operand>
    static inline bool is_elementwise_operation_of(ASR::expr_t* x,
            const Operand& operand, bool elemental_functions,
            bool elemental_calls = false) {
        x = ASRUtils::get_past_array_physical_cast(x);
        if (!ASRUtils::is_array(ASRUtils::expr_type(x)) ||
                ASRUtils::is_simd_array(x) || !has_elementwise_element_type(x)) {
            return false;
        }
        switch (x->type) {
            case ASR::exprType::IntegerBinOp: {
                ASR::IntegerBinOp_t* op = ASR::down_cast<ASR::IntegerBinOp_t>(x);
                return operand(op->m_left) && operand(op->m_right);
            }
            case ASR::exprType::RealBinOp: {
                ASR::RealBinOp_t* op = ASR::down_cast<ASR::RealBinOp_t>(x);
                return operand(op->m_left) && operand(op->m_right);
            }
            case ASR::exprType::ComplexBinOp: {
                ASR::ComplexBinOp_t* op = ASR::down_cast<ASR::ComplexBinOp_t>(x);
                return operand(op->m_left) && operand(op->m_right);
            }
            case ASR::exprType::LogicalBinOp: {
                ASR::LogicalBinOp_t* op = ASR::down_cast<ASR::LogicalBinOp_t>(x);
                return operand(op->m_left) && operand(op->m_right);
            }
            case ASR::exprType::IntegerCompare: {
                ASR::IntegerCompare_t* op = ASR::down_cast<ASR::IntegerCompare_t>(x);
                return operand(op->m_left) && operand(op->m_right);
            }
            case ASR::exprType::RealCompare: {
                ASR::RealCompare_t* op = ASR::down_cast<ASR::RealCompare_t>(x);
                return operand(op->m_left) && operand(op->m_right);
            }
            case ASR::exprType::ComplexCompare: {
                ASR::ComplexCompare_t* op = ASR::down_cast<ASR::ComplexCompare_t>(x);
                return operand(op->m_left) && operand(op->m_right);
            }
            case ASR::exprType::LogicalCompare: {
                ASR::LogicalCompare_t* op = ASR::down_cast<ASR::LogicalCompare_t>(x);
                return operand(op->m_left) && operand(op->m_right);
            }
            case ASR::exprType::IntegerUnaryMinus: {
                return operand(ASR::down_cast<ASR::IntegerUnaryMinus_t>(x)->m_arg);
            }
            case ASR::exprType::RealUnaryMinus: {
                return operand(ASR::down_cast<ASR::RealUnaryMinus_t>(x)->m_arg);
            }
            case ASR::exprType::ComplexUnaryMinus: {
                return operand(ASR::down_cast<ASR::ComplexUnaryMinus_t>(x)->m_arg);
            }
            case ASR::exprType::LogicalNot: {
                return operand(ASR::down_cast<ASR::LogicalNot_t>(x)->m_arg);
            }
            case ASR::exprType::Cast: {
                return operand(ASR::down_cast<ASR::Cast_t>(x)->m_arg);
            }
            case ASR::exprType::IntrinsicElementalFunction: {
                if (!elemental_functions) {
                    return false;
                }
                ASR::IntrinsicElementalFunction_t* f =
                    ASR::down_cast<ASR::IntrinsicElementalFunction_t>(x);
                for (size_t i = 0; i < f->n_args; i++) {
                    if (!operand(f->m_args[i])) {
                        return false;
                    }
                }
                return true;
            }
            case ASR::exprType::FunctionCall: {
                if (!elemental_calls || !is_elemental_function_reference(x)) {
                    return false;
                }
                ASR::FunctionCall_t* call = ASR::down_cast<ASR::FunctionCall_t>(x);
                for (size_t i = 0; i < call->n_args; i++) {
                    if (call->m_args[i].m_value != nullptr &&
                            !operand(call->m_args[i].m_value)) {
                        return false;
                    }
                }
                return true;
            }
            default: {
                return false;
            }
        }
    }

    // Whether `x` is an array computed element by element from its operands
    // by intrinsic operations, elemental intrinsic functions and references
    // to pure elemental functions only. A reference to any other function,
    // which may have side effects or return an array of its own, is not.
    static inline bool is_elementwise_operation(ASR::expr_t* x) {
        return is_elementwise_operation_of(x, is_elementwise_operand, true, true);
    }

    // The array and mask operands of the reduction `x`, if it is one with a
    // scalar result that the loop can compute. For COUNT, the elements of
    // its mask are counted and there is no array operand. For DOT_PRODUCT,
    // `array` is its first vector and `vector_b` its second one.
    static inline bool get_operands(ASR::IntrinsicArrayFunction_t* x,
            ASR::expr_t*& array, ASR::expr_t*& vector_b, ASR::expr_t*& mask) {
        array = nullptr;
        vector_b = nullptr;
        mask = nullptr;
        if (ASRUtils::is_array(x->m_type) ||
                ASRUtils::is_value_constant(x->m_value)) {
            return false;
        }
        switch (static_cast<IntrinsicArrayFunctions>(x->m_arr_intrinsic_id)) {
            case IntrinsicArrayFunctions::Sum:
            case IntrinsicArrayFunctions::Product:
            case IntrinsicArrayFunctions::MaxVal:
            case IntrinsicArrayFunctions::MinVal: {
                // Without `dim`, with an optional `mask`
                if (x->m_overload_id == 0 && x->n_args >= 1) {
                    array = x->m_args[0];
                } else if (x->m_overload_id == 2 && x->n_args == 2) {
                    array = x->m_args[0];
                    mask = x->m_args[1];
                } else {
                    return false;
                }
                break;
            }
            case IntrinsicArrayFunctions::Any:
            case IntrinsicArrayFunctions::All: {
                if (x->m_overload_id != 0 || x->n_args < 1) {
                    return false;
                }
                array = x->m_args[0];
                break;
            }
            case IntrinsicArrayFunctions::Count: {
                if (x->m_overload_id != 0 || x->n_args < 1) {
                    return false;
                }
                mask = x->m_args[0];
                break;
            }
            case IntrinsicArrayFunctions::DotProduct: {
                if (x->n_args != 2) {
                    return false;
                }
                array = x->m_args[0];
                vector_b = x->m_args[1];
                break;
            }
            default: {
                return false;
            }
        }
        // The loop reads the elements whatever the physical type of the array
        if (array) {
            array = ASRUtils::get_past_array_physical_cast(array);
        }
        if (vector_b) {
            vector_b = ASRUtils::get_past_array_physical_cast(vector_b);
            // The generated function converts the elements of both vectors
            // to the result type. The loop needs no such conversion: it
            // accumulates only vectors whose elements have the type of the
            // result, as the arguments of a DOT_PRODUCT that are converted
            // to a common type do.
            if (!ASRUtils::is_array(ASRUtils::expr_type(vector_b)) ||
                    !ASRUtils::types_equal(ASRUtils::extract_type(ASRUtils::expr_type(array)),
                        ASRUtils::extract_type(ASRUtils::expr_type(vector_b)), array, vector_b) ||
                    !ASRUtils::types_equal(ASRUtils::extract_type(ASRUtils::expr_type(array)),
                        x->m_type, array, nullptr)) {
                return false;
            }
        }
        if (mask) {
            mask = ASRUtils::get_past_array_physical_cast(mask);
        }
        // A scalar mask is evaluated once, by the generated function
        return (array == nullptr || ASRUtils::is_array(ASRUtils::expr_type(array))) &&
            (mask == nullptr || (ASRUtils::is_array(ASRUtils::expr_type(mask)) &&
                ASRUtils::is_logical(*ASRUtils::expr_type(mask))));
    }

    // Whether `x` is lowered into a loop that accumulates the elements of its
    // operands: a reduction with a scalar result, an operand of which is an
    // elementwise operation, or a selection with a vector subscript, that
    // would otherwise be evaluated into an array temporary.
    static inline bool is_lowered_to_loop(ASR::IntrinsicArrayFunction_t* x) {
        ASR::expr_t *array = nullptr, *vector_b = nullptr, *mask = nullptr;
        if (!get_operands(x, array, vector_b, mask)) {
            return false;
        }
        bool has_operation = false;
        for (ASR::expr_t* operand: {array, vector_b, mask}) {
            has_operation = has_operation || (operand &&
                (is_elementwise_operation(operand) ||
                 is_vector_subscripted_designator(operand)));
        }
        return has_operation && is_elementwise_operand(array) &&
            is_elementwise_operand(vector_b) && is_elementwise_operand(mask);
    }

    static inline bool is_lowered_to_loop(ASR::expr_t* x) {
        return ASR::is_a<ASR::IntrinsicArrayFunction_t>(*x) &&
            is_lowered_to_loop(ASR::down_cast<ASR::IntrinsicArrayFunction_t>(x));
    }

    // Whether assigning `value` to `target` is lowered into a loop that
    // accumulates the elements of the reduction `value` and then assigns
    // the accumulator to `target`: an intrinsic assignment to a scalar of
    // the type of the result. A defined assignment, given by `overloaded`,
    // is carried out by its subroutine instead. Its target never has the
    // type of the result, since a defined assignment cannot replace an
    // intrinsic one, so the types tell it apart when `overloaded` is not
    // at hand.
    static inline bool is_assigned_by_loop(ASR::expr_t* target, ASR::expr_t* value,
            ASR::stmt_t* overloaded) {
        ASR::ttype_t* target_type = ASRUtils::expr_type(target);
        return overloaded == nullptr && !ASRUtils::is_array(target_type) &&
            is_lowered_to_loop(value) &&
            ASRUtils::types_equal(ASRUtils::type_get_past_allocatable_pointer(target_type),
                ASRUtils::expr_type(value), target, value);
    }

    // The value of the accumulator before the first element. It has the
    // type of the elements of `array`, which is not allocatable or a
    // pointer even when `array` is.
    static inline ASR::expr_t* get_initial_value(Allocator& al, const Location& loc,
            ASR::IntrinsicArrayFunction_t* x, ASR::expr_t* array) {
        ASR::ttype_t* element_type = array ? ASRUtils::duplicate_type(
            al, ASRUtils::extract_type(ASRUtils::expr_type(array))) : nullptr;
        switch (static_cast<IntrinsicArrayFunctions>(x->m_arr_intrinsic_id)) {
            case IntrinsicArrayFunctions::Sum: {
                return get_constant_zero_with_given_type(al, element_type);
            }
            case IntrinsicArrayFunctions::Product: {
                return get_constant_one_with_given_type(al, element_type);
            }
            case IntrinsicArrayFunctions::MaxVal: {
                return get_minimum_value_with_given_type(al, element_type);
            }
            case IntrinsicArrayFunctions::MinVal: {
                return get_maximum_value_with_given_type(al, element_type);
            }
            case IntrinsicArrayFunctions::Any:
            case IntrinsicArrayFunctions::All: {
                int kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(array));
                return make_ConstantWithKind(make_LogicalConstant_t, make_Logical_t,
                    x->m_arr_intrinsic_id == static_cast<int64_t>(IntrinsicArrayFunctions::All),
                    kind, loc);
            }
            case IntrinsicArrayFunctions::Count: {
                ASRBuilder b(al, loc);
                return b.i_t(0, x->m_type);
            }
            case IntrinsicArrayFunctions::DotProduct: {
                // 0, (0, 0) or .false.
                return get_constant_zero_with_given_type(al, x->m_type);
            }
            default: {
                LCOMPILERS_ASSERT(false);
                return nullptr;
            }
        }
    }

    // Whether the update of the accumulator (see accumulate) uses the
    // element more than once, so that the element is evaluated into a
    // variable first.
    static inline bool accumulate_uses_element_twice(ASR::IntrinsicArrayFunction_t* x) {
        switch (static_cast<IntrinsicArrayFunctions>(x->m_arr_intrinsic_id)) {
            case IntrinsicArrayFunctions::MaxVal:
            case IntrinsicArrayFunctions::MinVal: {
                return true;
            }
            default: {
                return false;
            }
        }
    }

    // The operation of the reduction `x` as needed by
    // ArrIntrinsic::select_real_extremum, if `x` is MAXVAL or MINVAL of a real
    // array, whose elements are visited again by a second loop when no
    // element replaces the initial value (see
    // ArrIntrinsic::refine_real_extremum). nullptr for other reductions.
    static inline elemental_operation_func get_real_extremum_operation(
            ASR::IntrinsicArrayFunction_t* x) {
        elemental_operation_func operation = nullptr;
        if (x->m_arr_intrinsic_id == static_cast<int64_t>(IntrinsicArrayFunctions::MaxVal)) {
            operation = &ASRBuilder::Max;
        } else if (x->m_arr_intrinsic_id == static_cast<int64_t>(IntrinsicArrayFunctions::MinVal)) {
            operation = &ASRBuilder::Min;
        }
        return operation && ArrIntrinsic::is_real_extremum(operation, x->m_args[0]) ?
            operation : nullptr;
    }

    // The accumulator `acc` updated with the element `element`, and for
    // DOT_PRODUCT with the element `element_b` of its second vector.
    static inline ASR::expr_t* accumulate(Allocator& al, const Location& loc,
            ASR::IntrinsicArrayFunction_t* x, ASR::expr_t* acc, ASR::expr_t* element,
            ASR::expr_t* element_b) {
        ASRBuilder b(al, loc);
        switch (static_cast<IntrinsicArrayFunctions>(x->m_arr_intrinsic_id)) {
            case IntrinsicArrayFunctions::Sum: {
                return b.Add(acc, element);
            }
            case IntrinsicArrayFunctions::Product: {
                return b.Mul(acc, element);
            }
            case IntrinsicArrayFunctions::MaxVal: {
                return ArrIntrinsic::accumulate_element(b, &ASRBuilder::Max, acc, element);
            }
            case IntrinsicArrayFunctions::MinVal: {
                return ArrIntrinsic::accumulate_element(b, &ASRBuilder::Min, acc, element);
            }
            case IntrinsicArrayFunctions::Any: {
                return b.Or(acc, element);
            }
            case IntrinsicArrayFunctions::All: {
                return b.And(acc, element);
            }
            case IntrinsicArrayFunctions::Count: {
                return b.Add(acc, b.i_t(1, x->m_type));
            }
            case IntrinsicArrayFunctions::DotProduct: {
                if (ASRUtils::is_logical(*x->m_type)) {
                    return b.Or(acc, b.And(element, element_b));
                }
                if (ASRUtils::is_complex(*x->m_type)) {
                    Vec<ASR::expr_t*> conjg_args;
                    conjg_args.reserve(al, 1);
                    conjg_args.push_back(al, element);
                    ASR::expr_t* conjg = ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(
                        al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::Conjg),
                        conjg_args.p, conjg_args.size(), 0, x->m_type, nullptr));
                    return b.Add(acc, ASRUtils::EXPR(ASR::make_ComplexBinOp_t(al, loc,
                        conjg, ASR::binopType::Mul, element_b, x->m_type, nullptr)));
                }
                return b.Add(acc, b.Mul(element, element_b));
            }
            default: {
                LCOMPILERS_ASSERT(false);
                return nullptr;
            }
        }
    }

} // namespace ElementwiseReduction

namespace IntrinsicArrayFunctionRegistry {

    inline const std::map<int64_t, std::tuple<impl_function,
            verify_array_function>>& get_intrinsic_function_by_id_db() {
        static const std::map<int64_t, std::tuple<impl_function,
                verify_array_function>> intrinsic_function_by_id_db = {
        {static_cast<int64_t>(IntrinsicArrayFunctions::Any),
            {&Any::instantiate_Any, &Any::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::All),
            {&All::instantiate_All, &All::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Iany),
            {&Iany::instantiate_Iany, &Iany::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Iall),
            {&Iall::instantiate_Iall, &Iall::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Norm2),
            {&Norm2::instantiate_Norm2, &Norm2::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::MatMul),
            {&MatMul::instantiate_MatMul, &MatMul::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::MaxLoc),
            {&MaxLoc::instantiate_MaxLoc, &MaxLoc::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::MaxVal),
            {&MaxVal::instantiate_MaxVal, &MaxVal::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::MinLoc),
            {&MinLoc::instantiate_MinLoc, &MinLoc::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::FindLoc),
            {&FindLoc::instantiate_FindLoc, &FindLoc::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::MinVal),
            {&MinVal::instantiate_MinVal, &MinVal::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Product),
            {&Product::instantiate_Product, &Product::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Shape),
            {&Shape::instantiate_Shape, &Shape::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Coshape),
            {&Coshape::instantiate_Coshape, &Coshape::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::ThisImageCoarray),
            {&ThisImageCoarray::instantiate_ThisImageCoarray, &ThisImageCoarray::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::ImageIndex),
            {&ImageIndex::instantiate_ImageIndex, &ImageIndex::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Sum),
            {&Sum::instantiate_Sum, &Sum::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Iparity),
            {&Iparity::instantiate_Iparity, &Iparity::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Transpose),
            {&Transpose::instantiate_Transpose, &Transpose::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Pack),
            {&Pack::instantiate_Pack, &Pack::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Unpack),
            {&Unpack::instantiate_Unpack, &Unpack::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Count),
            {&Count::instantiate_Count, &Count::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Parity),
            {&Parity::instantiate_Parity, &Parity::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::DotProduct),
            {&DotProduct::instantiate_DotProduct, &DotProduct::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Cshift),
            {&Cshift::instantiate_Cshift, &Cshift::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Eoshift),
            {&Eoshift::instantiate_Eoshift, &Eoshift::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Spread),
            {&Spread::instantiate_Spread, &Spread::verify_args}},
        {static_cast<int64_t>(IntrinsicArrayFunctions::Reduce),
            {&Reduce::instantiate_Reduce, &Reduce::verify_args}},
        };
        return intrinsic_function_by_id_db;
    }

    inline const std::map<std::string, std::tuple<create_intrinsic_function,
            eval_intrinsic_function>>& get_function_by_name_db() {
        static const std::map<std::string, std::tuple<create_intrinsic_function,
                eval_intrinsic_function>> function_by_name_db = {
        {"any", {&Any::create_Any, &Any::eval_Any}},
        {"all", {&All::create_All, &All::eval_All}},
        {"iany", {&Iany::create_Iany, &Iany::eval_Iany}},
        {"iall", {&Iall::create_Iall, &Iall::eval_Iall}},
        {"norm2", {&Norm2::create_Norm2, &Norm2::eval_Norm2}},
        {"matmul", {&MatMul::create_MatMul, &MatMul::eval_MatMul}},
        {"maxloc", {&MaxLoc::create_MaxLoc, nullptr}},
        {"maxval", {&MaxVal::create_MaxVal, &MaxVal::eval_MaxVal}},
        {"minloc", {&MinLoc::create_MinLoc, nullptr}},
        {"findloc", {&FindLoc::create_FindLoc, nullptr}},
        {"minval", {&MinVal::create_MinVal, &MinVal::eval_MinVal}},
        {"product", {&Product::create_Product, &Product::eval_Product}},
        {"shape", {&Shape::create_Shape, &Shape::eval_Shape}},
        {"coshape", {&Coshape::create_Coshape, &Coshape::eval_Coshape}},
        {"image_index", {&ImageIndex::create_ImageIndex, &ImageIndex::eval_ImageIndex}},
        {"sum", {&Sum::create_Sum, &Sum::eval_Sum}},
        {"iparity", {&Iparity::create_Iparity, &Iparity::eval_Iparity}},
        {"cshift", {&Cshift::create_Cshift, &Cshift::eval_Cshift}},
        {"eoshift", {&Eoshift::create_Eoshift, &Eoshift::eval_Eoshift}},
        {"spread", {&Spread::create_Spread, &Spread::eval_Spread}},
        {"transpose", {&Transpose::create_Transpose, &Transpose::eval_Transpose}},
        {"pack", {&Pack::create_Pack, &Pack::eval_Pack}},
        {"unpack", {&Unpack::create_Unpack, &Unpack::eval_Unpack}},
        {"count", {&Count::create_Count, &Count::eval_Count}},
        {"parity", {&Parity::create_Parity, &Parity::eval_Parity}},
        {"dot_product", {&DotProduct::create_DotProduct, &DotProduct::eval_DotProduct}},
        {"reduce", {&Reduce::create_Reduce, &Reduce::eval_Reduce}},
        };
        return function_by_name_db;
    }

    static inline bool is_intrinsic_function(const std::string& name) {
        return get_function_by_name_db().find(name) != get_function_by_name_db().end();
    }

    static inline create_intrinsic_function get_create_function(const std::string& name) {
        return  std::get<0>(get_function_by_name_db().at(name));
    }

    static inline impl_function get_instantiate_function(int64_t id) {
        if( get_intrinsic_function_by_id_db().find(id) == get_intrinsic_function_by_id_db().end() ) {
            return nullptr;
        }
        return std::get<0>(get_intrinsic_function_by_id_db().at(id));
    }

    static inline verify_array_function get_verify_function(int64_t id) {
        return std::get<1>(get_intrinsic_function_by_id_db().at(id));
    }

    /*
        The function gives the index of the dim a.k.a axis argument
        for the intrinsic with the given id. Most of the time
        dim is specified via second argument (i.e., index 1) but
        still its better to encapsulate it in the following
        function and then call it to get the index of the dim
        argument whenever needed. This helps in limiting
        the API changes of the intrinsic to this function only.
    */
    static inline int get_dim_index(IntrinsicArrayFunctions id) {
        if( id == IntrinsicArrayFunctions::Any ||
            id == IntrinsicArrayFunctions::All ||
            id == IntrinsicArrayFunctions::Sum ||
            id == IntrinsicArrayFunctions::Product ||
            id == IntrinsicArrayFunctions::Iparity ||
            id == IntrinsicArrayFunctions::Iany ||
            id == IntrinsicArrayFunctions::Iall ||
            id == IntrinsicArrayFunctions::MaxVal ||
            id == IntrinsicArrayFunctions::MinVal ||
            id == IntrinsicArrayFunctions::Count ||
            id == IntrinsicArrayFunctions::Parity) {
            return 1; // dim argument index
        } else if( id == IntrinsicArrayFunctions::MatMul ||
            id == IntrinsicArrayFunctions::Transpose ||
            id == IntrinsicArrayFunctions::Pack ||
            id == IntrinsicArrayFunctions::Cshift ||
            id == IntrinsicArrayFunctions::Eoshift ||
            id == IntrinsicArrayFunctions::Spread ||
            id == IntrinsicArrayFunctions::Unpack ) {
            return 2; // return variable index
        }
        return -1;
    }

    /*
        Index of the `dim` argument in IntrinsicArrayFunction_t::m_args for
        intrinsics that take an optional dim. For `reduce`, `dim` follows `operation`.
    */
    static inline int get_dim_arg_index(IntrinsicArrayFunctions id) {
        if( id == IntrinsicArrayFunctions::Reduce ) {
            return 2;
        }
        int d = get_dim_index(id);
        if( d == 1 ) {
            return 1;
        }
        return -1;
    }

    static inline bool handle_dim(IntrinsicArrayFunctions id) {
        // Dim argument is already handled for the following
        if( id == IntrinsicArrayFunctions::Shape  ||
            id == IntrinsicArrayFunctions::Coshape ||
            id == IntrinsicArrayFunctions::ThisImageCoarray ||
            id == IntrinsicArrayFunctions::MaxLoc ||
            id == IntrinsicArrayFunctions::MinLoc ||
            id == IntrinsicArrayFunctions::FindLoc ) {
            return false;
        } else {
            return true;
        }
    }

    // The function that computes the compile-time value of the intrinsic
    // `id` from the values of its arguments (`m_args` of its
    // IntrinsicArrayFunction) and its type; nullptr for the intrinsics
    // without one.
    static inline eval_intrinsic_function get_eval_function(int64_t id) {
        switch (static_cast<IntrinsicArrayFunctions>(id)) {
            case IntrinsicArrayFunctions::Any: return &Any::eval_Any;
            case IntrinsicArrayFunctions::All: return &All::eval_All;
            case IntrinsicArrayFunctions::Iany: return &Iany::eval_Iany;
            case IntrinsicArrayFunctions::Iall: return &Iall::eval_Iall;
            case IntrinsicArrayFunctions::Norm2: return &Norm2::eval_Norm2;
            case IntrinsicArrayFunctions::MatMul: return &MatMul::eval_MatMul;
            case IntrinsicArrayFunctions::MaxVal: return &MaxVal::eval_MaxVal;
            case IntrinsicArrayFunctions::MinVal: return &MinVal::eval_MinVal;
            case IntrinsicArrayFunctions::Product: return &Product::eval_Product;
            case IntrinsicArrayFunctions::Shape: return &Shape::eval_Shape;
            case IntrinsicArrayFunctions::Coshape: return &Coshape::eval_Coshape;
            case IntrinsicArrayFunctions::ThisImageCoarray: return &ThisImageCoarray::eval_ThisImageCoarray;
            case IntrinsicArrayFunctions::ImageIndex: return &ImageIndex::eval_ImageIndex;
            case IntrinsicArrayFunctions::Sum: return &Sum::eval_Sum;
            case IntrinsicArrayFunctions::Iparity: return &Iparity::eval_Iparity;
            case IntrinsicArrayFunctions::Transpose: return &Transpose::eval_Transpose;
            case IntrinsicArrayFunctions::Pack: return &Pack::eval_Pack;
            case IntrinsicArrayFunctions::Unpack: return &Unpack::eval_Unpack;
            case IntrinsicArrayFunctions::Count: return &Count::eval_Count;
            case IntrinsicArrayFunctions::Parity: return &Parity::eval_Parity;
            case IntrinsicArrayFunctions::DotProduct: return &DotProduct::eval_DotProduct;
            case IntrinsicArrayFunctions::Cshift: return &Cshift::eval_Cshift;
            case IntrinsicArrayFunctions::Eoshift: return &Eoshift::eval_Eoshift;
            case IntrinsicArrayFunctions::Spread: return &Spread::eval_Spread;
            case IntrinsicArrayFunctions::Reduce: return &Reduce::eval_Reduce;
            case IntrinsicArrayFunctions::MaxLoc:
            case IntrinsicArrayFunctions::MinLoc:
            case IntrinsicArrayFunctions::FindLoc:
                return nullptr;
            default: {
                LCOMPILERS_ASSERT(false);
                return nullptr;
            }
        }
    }

    static inline bool is_elemental(int64_t id) {
        // IntrinsicArrayFunctions id_ = static_cast<IntrinsicArrayFunctions>(id);
        // return (id_ == IntrinsicArrayFunctions::Merge);
        return id == -1;
    }
} // namespace IntrinsicArrayFunctionRegistry

} // namespace ASRUtils

} // namespace LCompilers

#endif // LFORTRAN_PASS_INTRINSIC_ARRAY_FUNCTIONS_H
