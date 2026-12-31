#ifndef LIBASR_PASS_INTRINSIC_FUNCTIONS_H
#define LIBASR_PASS_INTRINSIC_FUNCTIONS_H

#include <libasr/asr_builder.h>
#include <libasr/casting_utils.h>
#include <libasr/runtime/lfortran_erfc_scaled.h>
#include <libasr/runtime/lfortran_trig.h>
#include <math.h>
#include <algorithm>
#include <cstdint>
#include <cstring>
#include <limits>

namespace LCompilers::ASRUtils {

/*
To add a new function implementation,

1. Create a new namespace like, `Sin`, `LogGamma` in this file.
2. In the above created namespace add `eval_*`, `instantiate_*`, and `create_*`.
3. Then register in the maps present in `IntrinsicElementalFunctionRegistry`.

You can use helper macros and define your own helper macros to reduce
the code size.
*/

enum class IntrinsicElementalFunctions : int64_t {
    ObjectType,
    Kind, // if kind is reordered, update `extract_kind` in `asr_utils.h`
    Mod, // if mod is reordered, update `pass/openmp.cpp`
    Sin,
    Cos,
    Tan,
    Asin,
    Acos,
    Atan,
    Sinh,
    Cosh,
    Tanh,
    Atan2,
    Atan2d,
    Asinh,
    Sind,
    Cosd,
    Tand,
    Asind,
    Acosd,
    Atand,
    Acosh,
    Atanh,
    Sinpi,
    Cospi,
    Tanpi,
    Asinpi,
    Acospi,
    Atanpi,
    Atan2pi,
    Erf,
    Erfc,
    ErfcScaled,
    Gamma,
    Log,
    Log10,
    LogGamma,
    Trunc,
    Fix,
    Abs,
    Aimag,
    Dreal,
    Exp,
    Exp2,
    Expm1,
    FMA,
    FlipSign,
    Trailz,
    Isnan,
    Nearest,
    Spacing,
    Modulo,
    BesselJ0,
    BesselJ1,
    BesselJN,
    BesselY0,
    BesselY1,
    BesselYN,
    SameTypeAs,
    ExtendsTypeOf,
    Merge,
    Mergebits,
    Shiftr,
    Rshift,
    Shiftl,
    Dshiftl,
    Dshiftr,
    Ishft,
    OutOfRange,
    Bgt,
    Blt,
    Bge,
    Ble,
    Lgt,
    Llt,
    Lge,
    Lle,
    Exponent,
    Fraction,
    SetExponent,
    Not,
    Iand,
    Ior,
    Ieor,
    Ibclr,
    Ibset,
    Btest,
    Ibits,
    Leadz,
    ToLowerCase,
    Digits,
    Rrspacing,
    Repeat,
    StringContainsSet,
    StringFindSet,
    SubstrIndex,
    Hypot,
    SelectedIntKind,
    SelectedRealKind,
    SelectedCharKind,
    SelectedLogicalKind,
    Adjustl,
    Adjustr,
    StringConcat,
    StringLenTrim,
    StringTrim,
    Ichar,
    Char,
    Achar,
    Iachar,
    MinExponent,
    MaxExponent,
    FloorDiv,
    ListIndex,
    Partition,
    ListReverse,
    ListPop,
    ListReserve,
    DictKeys,
    DictValues,
    SetAdd,
    SetRemove,
    Max,
    Min,
    Radix,
    IsContiguous,
    StorageSize,
    Scale,
    Dprod,
    Range,
    Sign,
    CompilerVersion,
    CommandArgumentCount,
    ThisImage,
    NumImages,
    GetTeam,
    TeamNumber,
    LCoBound,
    UCoBound,
    SignFromValue,
    Logical,
    Nint,
    Idnint,
    Aint,
    Anint,
    Dim,
    Sqrt,
    Sngl,
    Ifix,
    Idint,
    Floor,
    Ceiling,
    Ishftc,
    Maskr,
    Maskl,
    Epsilon,
    Precision,
    Tiny,
    BitSize,
    NewLine,
    Conjg,
    Huge,
    Popcnt,
    Poppar,
    Real,
    Cmplx,
    SymbolicSymbol,
    SymbolicAdd,
    SymbolicSub,
    SymbolicMul,
    SymbolicDiv,
    SymbolicPow,
    SymbolicPi,
    SymbolicE,
    SymbolicInteger,
    SymbolicDiff,
    SymbolicExpand,
    SymbolicSin,
    SymbolicCos,
    SymbolicLog,
    SymbolicExp,
    SymbolicAbs,
    SymbolicHasSymbolQ,
    SymbolicAddQ,
    SymbolicMulQ,
    SymbolicPowQ,
    SymbolicLogQ,
    SymbolicSinQ,
    SymbolicGetArgument,
    Int,
    Present,
    And,
    Or,
    Xor,
    Rand,
    Dble
    // ...
};

typedef ASR::expr_t* (*impl_function)(
    Allocator&, const Location &,
    SymbolTable*, Vec<ASR::ttype_t*>&, ASR::ttype_t *,
    Vec<ASR::call_arg_t>&, int64_t, int);

typedef ASR::expr_t* (*eval_intrinsic_function)(
    Allocator&, const Location &, ASR::ttype_t *,
    Vec<ASR::expr_t*>&, diag::Diagnostics&);

typedef ASR::asr_t* (*create_intrinsic_function)(
    Allocator&, const Location&,
    Vec<ASR::expr_t*>&,
    diag::Diagnostics&);

typedef void (*verify_function)(
    const ASR::IntrinsicElementalFunction_t&,
    diag::Diagnostics&);

typedef ASR::expr_t* (*get_initial_value_func)(Allocator&, ASR::ttype_t*);

// Check if expression contains FunctionCall - used to determine if we need
// FunctionCall wrapper (for proper pass handling) vs direct IntrinsicElementalFunction
static inline bool contains_function_call(ASR::expr_t* expr) {
    if (!expr) return false;
    switch (expr->type) {
        case ASR::exprType::FunctionCall:
            return true;
        case ASR::exprType::IntrinsicElementalFunction: {
            auto* x = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expr);
            for (size_t i = 0; i < x->n_args; i++) {
                if (contains_function_call(x->m_args[i])) return true;
            }
            return false;
        }
        case ASR::exprType::StringLen:
            return contains_function_call(ASR::down_cast<ASR::StringLen_t>(expr)->m_arg);
        case ASR::exprType::Cast:
            return contains_function_call(ASR::down_cast<ASR::Cast_t>(expr)->m_arg);
        case ASR::exprType::IntegerBinOp: {
            auto* x = ASR::down_cast<ASR::IntegerBinOp_t>(expr);
            return contains_function_call(x->m_left) || contains_function_call(x->m_right);
        }
        case ASR::exprType::RealBinOp: {
            auto* x = ASR::down_cast<ASR::RealBinOp_t>(expr);
            return contains_function_call(x->m_left) || contains_function_call(x->m_right);
        }
        case ASR::exprType::IntegerUnaryMinus:
            return contains_function_call(ASR::down_cast<ASR::IntegerUnaryMinus_t>(expr)->m_arg);
        case ASR::exprType::RealUnaryMinus:
            return contains_function_call(ASR::down_cast<ASR::RealUnaryMinus_t>(expr)->m_arg);
        default:
            return false;
    }
}

// The name of the C runtime function computing `name` (e.g. "sin") for a
// real argument of type `type`: `_lfortran_s<name>` for real(4),
// `_lfortran_d<name>` for real(8) and `_lfortran_<name>q` for real(16), the
// binary128 routines of lfortran_float128.c. A function without a binary128
// implementation keeps the `_lfortran_d<name>` name for real(16).
static inline std::string real_c_func_name(const std::string &name,
        ASR::ttype_t *type) {
    int kind = ASRUtils::extract_kind_from_ttype_t(type);
    if (kind == 4) {
        return "_lfortran_s" + name;
    }
    // x87 extended precision uses the C long double libm entry (log10l, ...).
    if (kind == 10) {
        return name + "l";
    }
    if (kind == 16) {
        static const char *const quad_functions[] = {
            "exp", "log", "log10", "sin", "cos", "tan", "asin", "acos",
            "atan", "atan2", "sinh", "cosh", "tanh", "asinh", "acosh",
            "atanh", "sind", "cosd", "tand", "asind", "acosd", "atand",
            "sinpi", "cospi", "tanpi", "erf", "erfc"};
        for (const char *f : quad_functions) {
            if (name == f) return "_lfortran_" + name + "q";
        }
        static const std::pair<const char *, const char *> renamed[] = {
            {"gamma", "_lfortran_tgammaq"}, {"log_gamma", "_lfortran_lgammaq"},
            {"bessel_j0", "_lfortran_j0q"}, {"bessel_j1", "_lfortran_j1q"},
            {"bessel_y0", "_lfortran_y0q"}, {"bessel_y1", "_lfortran_y1q"}};
        for (const auto &r : renamed) {
            if (name == r.first) return r.second;
        }
    }
    return "_lfortran_d" + name;
}

// pi as a constant of the real type `type`, correctly rounded for every kind.
static inline ASR::expr_t* make_pi_constant(Allocator &al, const Location &loc,
        ASR::ttype_t *type) {
    if (ASRUtils::extract_kind_from_ttype_t(type) == 16) {
        return ASRUtils::make_RealConstant_r16(al, loc,
            _lfortran_float128_from_str("3.14159265358979323846264338327950288"),
            type);
    }
    return ASRUtils::make_RealConstant_util(al, loc, 3.14159265358979323846,
        type);
}

namespace UnaryIntrinsicFunction {

static inline ASR::expr_t* instantiate_functions(Allocator &al,
        const Location &loc, SymbolTable *scope, std::string new_name,
        ASR::ttype_t *arg_type, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
    // A pointer actual (for example an ASSOCIATE name) is passed to the
    // generated helper by value: the helper and the C library function it
    // calls both take the target's value type, and codegen loads the pointer
    // when it converts the actual argument to the dummy. Keeping the Pointer
    // wrapper here used to make codegen build an array descriptor for the
    // scalar and pass it where the C function expects a value.
    ASR::ttype_t *value_arg_type = ASRUtils::type_get_past_pointer(arg_type);
    std::string c_func_name;
    // The complex(10) and complex(16) routines of the runtime take and return
    // their value through pointers: the ABI for a pair of x87 or binary128
    // numbers passed by value differs between platforms.
    bool by_reference = false;
    switch (value_arg_type->type) {
        case ASR::ttypeType::Complex : {
            int complex_kind = ASRUtils::extract_kind_from_ttype_t(value_arg_type);
            if (complex_kind == 4) {
                c_func_name = "_lfortran_c" + new_name;
            } else if (complex_kind == 10) {
                c_func_name = "_lfortran_c80_" + new_name;
                by_reference = true;
            } else if (complex_kind == 16) {
                c_func_name = "_lfortran_c128_" + new_name;
                by_reference = true;
            } else {
                c_func_name = "_lfortran_z" + new_name;
            }
            break;
        }
        default : {
            c_func_name = real_c_func_name(new_name, value_arg_type);
        }
    }
    new_name = "_lcompilers_" + new_name + "_" + type_to_str_python_expr(value_arg_type, new_args[0].m_value);

    declare_basic_variables(new_name);
    if (scope->get_symbol(new_name)) {
        ASR::symbol_t *s = scope->get_symbol(new_name);
        ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
        return b.Call(s, new_args, expr_type(f->m_return_var));
    }
    fill_func_arg("x", value_arg_type);
    auto result = declare(new_name, ASRUtils::extract_type(return_type), ReturnVar);

    if (by_reference) {
        SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
        Vec<ASR::expr_t*> args_1;
        args_1.reserve(al, 2);
        args_1.push_back(al, b.Variable(fn_symtab_1, "x", value_arg_type,
            ASR::intentType::In, nullptr, ASR::abiType::BindC, false));
        args_1.push_back(al, b.Variable(fn_symtab_1, "r", return_type,
            ASR::intentType::Out, nullptr, ASR::abiType::BindC, false));
        SetChar dep_1; dep_1.reserve(al, 1);
        Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 1);
        ASR::symbol_t *s = make_Function_Without_ReturnVar_t(c_func_name, fn_symtab_1,
            dep_1, args_1, body_1, ASR::abiType::BindC, ASR::deftypeType::Interface,
            s2c(al, c_func_name));
        fn_symtab->add_symbol(c_func_name, s);
        dep.push_back(al, s2c(al, c_func_name));
        Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 2);
        ASR::call_arg_t arg_x; arg_x.loc = loc; arg_x.m_value = args[0];
        ASR::call_arg_t arg_r; arg_r.loc = loc; arg_r.m_value = result;
        call_args.push_back(al, arg_x);
        call_args.push_back(al, arg_r);
        body.push_back(al, b.SubroutineCall(s, call_args));
    } else {
        SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
        Vec<ASR::expr_t*> args_1;
        {
            args_1.reserve(al, 1);
            ASR::expr_t *arg = b.Variable(fn_symtab_1, "x", value_arg_type,
                ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
            args_1.push_back(al, arg);
        }

        ASR::expr_t *return_var_1 = b.Variable(fn_symtab_1, c_func_name,
            return_type, ASRUtils::intent_return_var, nullptr, ASR::abiType::BindC, false);

        SetChar dep_1; dep_1.reserve(al, 1);
        Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 1);
        ASR::symbol_t *s = make_ASR_Function_t(c_func_name, fn_symtab_1, dep_1, args_1,
            body_1, return_var_1, ASR::abiType::BindC, ASR::deftypeType::Interface, s2c(al, c_func_name));
        fn_symtab->add_symbol(c_func_name, s);
        dep.push_back(al, s2c(al, c_func_name));
        body.push_back(al, b.Assignment(result, b.Call(s, args, return_type)));
    }

    ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
        body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
    scope->add_symbol(fn_name, new_symbol);
    return b.Call(new_symbol, new_args, return_type);
}

// `allow_wide_complex` is true when `eval_function` evaluates complex(10) and
// complex(16) constants without rounding them to a double.
static inline ASR::asr_t* create_UnaryFunction(Allocator& al, const Location& loc,
    Vec<ASR::expr_t*>& args, eval_intrinsic_function eval_function,
    int64_t intrinsic_id, int64_t overload_id, ASR::ttype_t* type, diag::Diagnostics& diag,
    bool allow_wide_complex=false) {
    ASR::expr_t *value = nullptr;
    if (ASRUtils::all_args_evaluated(args, false, allow_wide_complex)) {
        Vec<ASR::expr_t*> arg_values; arg_values.reserve(al, 1);
        arg_values.push_back(al, ASRUtils::expr_value(args[0]));
        value = eval_function(al, loc, type, arg_values, diag);
    }

    return ASRUtils::make_IntrinsicElementalFunction_t_util(al, loc, intrinsic_id,
        args.p, args.n, overload_id, type, value);
}

static inline ASR::symbol_t *create_KMP_function(Allocator &al,
        const Location &loc, SymbolTable *scope)
{
    /*
     * Knuth-Morris-Pratt (KMP) string-matching
     * This function takes two parameters:
     *     the sub-string or pattern string and the target string,
     * then returns the position of the first occurrence of the
     * string in the pattern.
     */
    declare_basic_variables("KMP_string_matching");
    fill_func_arg("target_string", character(-2));
    fill_func_arg("pattern", character(-2));

    auto result = declare("result", int32, ReturnVar);
    auto pi_len = declare("pi_len", int32, Local);
    auto i = declare("i", int32, Local);
    auto j = declare("j", int32, Local);
    auto s_len = declare("s_len", int32, Local);
    auto pat_len = declare("pat_len", int32, Local);
    auto flag = declare("flag", logical, Local);
    auto lps = declare("lps", List(int32), Local);

    body.push_back(al, b.Assignment(s_len, b.StringLen(args[0])));
    body.push_back(al, b.Assignment(pat_len, b.StringLen(args[1])));
    body.push_back(al, b.Assignment(result, b.i_neg(b.i32(-1), int32)));
    body.push_back(al, b.If(b.Eq(pat_len, b.i32(0)), {
            b.Assignment(result, b.i32(0)), b.Return()
        }, {
            b.If(b.Eq(s_len, b.i32(0)), { b.Return() }, {})
        }));
    body.push_back(al, b.Assignment(lps,
        EXPR(ASR::make_ListConstant_t(al, loc, nullptr, 0, List(int32)))));
    body.push_back(al, b.Assignment(i, b.i32(0)));
    body.push_back(al, b.While(b.LtE(i, b.Sub(pat_len, b.i32(1))), {
        b.Assignment(i, b.Add(i, b.i32(1))),
        b.ListAppend(lps, b.i32(0))
    }));
    body.push_back(al, b.Assignment(flag, b.bool_t(0, logical)));
    body.push_back(al, b.Assignment(i, b.i32(1)));
    body.push_back(al, b.Assignment(pi_len, b.i32(0)));
    body.push_back(al, b.While(b.Lt(i, pat_len), {
        b.If(b.Eq(b.StringItem(args[1], b.Add(i, b.i32(1))),
                 b.StringItem(args[1], b.Add(pi_len, b.i32(1)))), {
            b.Assignment(pi_len, b.Add(pi_len, b.i32(1))),
            b.Assignment(b.ListItem(lps, i, int32), pi_len),
            b.Assignment(i, b.Add(i, b.i32(1)))
        }, {
            b.If(b.NotEq(pi_len, b.i32(0)), {
                b.Assignment(pi_len, b.ListItem(lps, b.Sub(pi_len, b.i32(1)), int32))
            }, {
                b.Assignment(i, b.Add(i, b.i32(1)))
            })
        })
    }));
    body.push_back(al, b.Assignment(j, b.i32(0)));
    body.push_back(al, b.Assignment(i, b.i32(0)));
    body.push_back(al, b.While(b.And(b.GtE(b.Sub(s_len, i),
            b.Sub(pat_len, j)), b.Not(flag)), {
        b.If(b.Eq(b.StringItem(args[1], b.Add(j, b.i32(1))),
                b.StringItem(args[0], b.Add(i, b.i32(1)))), {
            b.Assignment(i, b.Add(i, b.i32(1))),
            b.Assignment(j, b.Add(j, b.i32(1)))
        }, {}),
        b.If(b.Eq(j, pat_len), {
            b.Assignment(result, b.Sub(i, j)),
            b.Assignment(flag, b.bool_t(1, logical)),
            b.Assignment(j, b.ListItem(lps, b.Sub(j, b.i32(1)), int32))
        }, {
            b.If(b.And(b.Lt(i, s_len), b.NotEq(b.StringItem(args[1], b.Add(j, b.i32(1))),
                    b.StringItem(args[0], b.Add(i, b.i32(1))))), {
                b.If(b.NotEq(j, b.i32(0)), {
                    b.Assignment(j, b.ListItem(lps, b.Sub(j, b.i32(1)), int32))
                }, {
                    b.Assignment(i, b.Add(i, b.i32(1)))
                })
            }, {})
        })
    }));
    body.push_back(al, b.Return());
    ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
        body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
    scope->add_symbol(fn_name, fn_sym);
    return fn_sym;
}

static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x,
        diag::Diagnostics& diagnostics) {
    const Location& loc = x.base.base.loc;
    ASRUtils::require_impl(x.n_args == 1,
        "Elemental intrinsics must have only 1 input argument",
        loc, diagnostics);

    ASR::ttype_t* input_type = ASRUtils::expr_type(x.m_args[0]);
    ASR::ttype_t* output_type = x.m_type;
    ASRUtils::require_impl(ASRUtils::check_equal_type(input_type, output_type, x.m_args[0],
         const_cast<ASR::expr_t*>(&x.base), true),
        "The input and output type of elemental intrinsic, " +
        std::to_string(static_cast<int64_t>(x.m_intrinsic_id)) +
        " must exactly match, input type: " +
        ASRUtils::get_type_code(input_type) + " output type: " + ASRUtils::get_type_code(output_type),
        loc, diagnostics);
}

static inline ASR::expr_t* instantiate_llvm_real_intrinsic_or_runtime(
        Allocator &al, const Location &loc, SymbolTable *scope,
        IntrinsicElementalFunctions intrinsic_id, const std::string &lc_rt_name,
        ASR::ttype_t *arg_type, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t> &new_args, int64_t overload_id, int index_kind) {
    if (is_real(*arg_type)) {
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
        if (kind == 4 || kind == 8) {
            Vec<ASR::expr_t *> args; args.reserve(al, 1);
            args.push_back(al, new_args[0].m_value);
            return EXPR(ASR::make_IntrinsicElementalFunction_t(al, loc,
                static_cast<int64_t>(intrinsic_id),
                args.p, 1, overload_id, return_type, nullptr));
        }
    }
    return instantiate_functions(al, loc, scope,
        lc_rt_name, arg_type, return_type, new_args, overload_id, index_kind);
}

} // namespace UnaryIntrinsicFunction

// MSVC long double is double and its CRT has no erfl/tgammal/lgammal/log10l.
// real(10) is not that target. Everywhere else these are the C long-double
// entry points, which is the kind-10 fold.
inline long double host_erfl(long double x) {
#if defined(_MSC_VER)
    return static_cast<long double>(std::erf(static_cast<double>(x)));
#else
    return erfl(x);
#endif
}
inline long double host_truncl(long double x) {
#if defined(_MSC_VER)
    return static_cast<long double>(std::trunc(static_cast<double>(x)));
#else
    return truncl(x);
#endif
}
inline long double host_tgammal(long double x) {
#if defined(_MSC_VER)
    return static_cast<long double>(std::tgamma(static_cast<double>(x)));
#else
    return tgammal(x);
#endif
}
inline long double host_lgammal(long double x) {
#if defined(_MSC_VER)
    return static_cast<long double>(std::lgamma(static_cast<double>(x)));
#else
    return lgammal(x);
#endif
}
inline long double host_log10l(long double x) {
#if defined(_MSC_VER)
    return static_cast<long double>(std::log10(static_cast<double>(x)));
#else
    return log10l(x);
#endif
}

// `X` is the name of the function in the IntrinsicElementalFunctions enum and
// we use the same name for `create_X` and other places
// `eval_X` is the name of the function in the `std` namespace for compile
//  numerical time evaluation
// `lc_rt_name` is the name that we use in the C runtime library
#define create_unary_function(X, eval_X, lc_rt_name, use_llvm_intrinsic)        \
namespace X {                                                                   \
    static inline ASR::expr_t *eval_##X(Allocator &al, const Location &loc,     \
            ASR::ttype_t *t, Vec<ASR::expr_t*> &args,                           \
            diag::Diagnostics& /*diag*/) {                                      \
        int kind = ASRUtils::extract_kind_from_ttype_t(t);                      \
        if (kind == 16 && std::string(#X) == "Log10") {                        \
            lf_float128 rv = ASRUtils::real_constant_get_r16(                   \
                ASR::down_cast<ASR::RealConstant_t>(args[0]));                  \
            return ASRUtils::make_RealConstant_r16(al, loc,                     \
                _lfortran_f128_log10(rv), t);                                          \
        }                                                                       \
        if (kind == 16 && std::string(#X) == "Erf") {                           \
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_erf(        \
                ASRUtils::real_constant_get_r16(                                \
                    ASR::down_cast<ASR::RealConstant_t>(args[0]))), t);         \
        }                                                                       \
        if (kind == 16 && std::string(#X) == "Gamma") {                         \
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_tgamma(     \
                ASRUtils::real_constant_get_r16(                                \
                    ASR::down_cast<ASR::RealConstant_t>(args[0]))), t);         \
        }                                                                       \
        if (kind == 16 && std::string(#X) == "LogGamma") {                      \
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_lgamma(     \
                ASRUtils::real_constant_get_r16(                                \
                    ASR::down_cast<ASR::RealConstant_t>(args[0]))), t);         \
        }                                                                       \
        if (kind == 16) {                                                       \
            return nullptr;                                                     \
        }                                                                       \
        if (kind == 10) {                                                       \
            /* Kind 10 stores a pointer in m_r. Fold in long double. */        \
            long double rv = ASRUtils::real_constant_get_r10(                   \
                ASR::down_cast<ASR::RealConstant_t>(args[0]));                  \
            long double result;                                                 \
            if (std::string(#X) == "Erf") {                                     \
                result = host_erfl(rv);                                         \
            } else if (std::string(#X) == "Trunc") {                            \
                result = host_truncl(rv);                                       \
            } else if (std::string(#X) == "Gamma") {                            \
                result = host_tgammal(rv);                                      \
            } else if (std::string(#X) == "LogGamma") {                         \
                result = host_lgammal(rv);                                      \
            } else if (std::string(#X) == "Log10") {                            \
                result = host_log10l(rv);                                       \
            } else {                                                            \
                return nullptr;                                                 \
            }                                                                   \
            return ASRUtils::make_RealConstant_r10(al, loc, result, t);         \
        }                                                                       \
        double rv = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;          \
        ASRUtils::ASRBuilder b(al, loc);                                        \
        return b.f_t(std::eval_X(rv), t);                                       \
    }                                                                           \
    static inline ASR::expr_t* instantiate_##X (Allocator &al,                  \
            const Location &loc, SymbolTable *scope,                            \
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,           \
            Vec<ASR::call_arg_t> &new_args, int64_t overload_id,                \
            int index_kind) {                                                   \
        if constexpr (use_llvm_intrinsic) {                                     \
            return UnaryIntrinsicFunction::instantiate_llvm_real_intrinsic_or_runtime( \
                al, loc, scope, IntrinsicElementalFunctions::X, #lc_rt_name,    \
                arg_types[0], return_type, new_args, overload_id, index_kind);  \
        } else {                                                                \
            return UnaryIntrinsicFunction::instantiate_functions(al, loc, scope,\
                #lc_rt_name, arg_types[0], return_type, new_args, overload_id,  \
                index_kind);                                                    \
        }                                                                       \
    }                                                                           \
} // namespace X

create_unary_function(Trunc, trunc, trunc, true)
create_unary_function(Gamma, tgamma, gamma, false)
create_unary_function(LogGamma, lgamma, log_gamma, false)
create_unary_function(Log10, log10, log10, true)
create_unary_function(Erf, erf, erf, true)

namespace Erfc {
    static inline ASR::expr_t *eval_Erfc(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*> &args,
            diag::Diagnostics& diag) {
        int kind = ASRUtils::extract_kind_from_ttype_t(t);
        if (kind == 16) {
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_erfc(
                ASRUtils::real_constant_get_r16(
                    ASR::down_cast<ASR::RealConstant_t>(args[0]))), t);
        }
        if (kind == 10) {
            // Kind 10 stores a pointer in m_r. Fold erfc in long double.
            long double rv = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            long double val = erfcl(rv);
            if (fabsl(val) < std::numeric_limits<long double>::min()) {
                diag.add(diag::Diagnostic(
                    "Result of `erfc` underflows its kind",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {loc})
                    }));
                return nullptr;
            }
            return ASRUtils::make_RealConstant_r10(al, loc, val, t);
        }
        double rv = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
        double val = std::erfc(rv);
        double tiny = (kind == 4) ? std::numeric_limits<float>::min() : std::numeric_limits<double>::min();
        if (std::abs(val) < tiny) {
             diag.add(diag::Diagnostic(
                "Result of `erfc` underflows its kind",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {loc})
                }));
             return nullptr;
        }
        ASRUtils::ASRBuilder b(al, loc);
        return b.f_t(val, t);
    }
    static inline ASR::expr_t* instantiate_Erfc (Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &new_args, int64_t overload_id,
            int index_kind) {
        return UnaryIntrinsicFunction::instantiate_llvm_real_intrinsic_or_runtime(
            al, loc, scope, IntrinsicElementalFunctions::Erfc, "erfc",
            arg_types[0], return_type, new_args, overload_id, index_kind);
    }
}

namespace Isnan{
    static inline ASR::expr_t *eval_Isnan(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*> &args,
            diag::Diagnostics& /*diag*/) {
        ASRUtils::ASRBuilder b(al, loc);
        if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0])) == 16) {
            return b.bool_t(_lfortran_f128_isnan(ASRUtils::real_expr_get_r16(args[0])) != 0, t);
        }
        double rv = ASRUtils::real_constant_get_double(
            ASR::down_cast<ASR::RealConstant_t>(args[0]));
        return b.bool_t(std::isnan(rv), t);
    }
    static inline ASR::expr_t* instantiate_Isnan(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*> &arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &new_args, int64_t overload_id,
            int index_kind) {
        if (is_real(*arg_types[0]) &&
                extract_kind_from_ttype_t(arg_types[0]) != 16) {
            Vec<ASR::expr_t *> args; args.reserve(al, 1);
            args.push_back(al, new_args[0].m_value);
            return EXPR(ASR::make_IntrinsicElementalFunction_t(al, loc,
                static_cast<int64_t>(IntrinsicElementalFunctions::Isnan),
                args.p, 1, overload_id, return_type, nullptr));
        }
        return UnaryIntrinsicFunction::instantiate_functions(al, loc, scope,
            "is_nan", arg_types[0], return_type, new_args, overload_id,
            index_kind);
    }
}

namespace ObjectType {

     static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args == 1,
            "type() takes only 1 argument `object`",
            x.base.base.loc, diagnostics);
    }

    static ASR::expr_t *eval_ObjectType(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& /*diag*/) {
        ASRBuilder b(al, loc);
        std::string object_type = "<class '";
        switch (t1->type) {
            case ASR::ttypeType::Integer : {
                object_type += "int"; break;
            } case ASR::ttypeType::Real : {
                object_type += "float"; break;
            } case ASR::ttypeType::String : {
                object_type += "str"; break;
            } case ASR::ttypeType::List : {
                object_type += "list"; break;
            } case ASR::ttypeType::Dict : {
               object_type += "dict"; break;
            } default: {
                LCOMPILERS_ASSERT_MSG(false, "Unsupported type");
                break;
            }
        }
        object_type += "'>";
        return b.StringConstant(object_type, character(object_type.length()));
    }

    static inline ASR::asr_t* create_ObjectType(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (args.size() != 1) {
            append_error(diag, "type() takes exactly 1 argument `object` for now", loc);
        }
        ASR::expr_t *m_value = nullptr;
        Vec<ASR::expr_t *> arg_values;


        m_value = eval_ObjectType(al, loc, expr_type(args[0]), arg_values, diag);


        return ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::ObjectType),
            args.p, args.n, 0, ASRUtils::expr_type(m_value), m_value);
    }

} // namespace ObjectType

namespace Fix {
    static inline ASR::expr_t *eval_Fix(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        LCOMPILERS_ASSERT(args.size() == 1);
        if (ASRUtils::extract_kind_from_ttype_t(t) == 16) {
            lf_float128 v = ASRUtils::real_expr_get_r16(args[0]);
            bool positive = _lfortran_f128_cmp(v, _lfortran_f128_from_double(0.0)) > 0;
            return ASRUtils::make_RealConstant_r16(al, loc, positive ? _lfortran_f128_floor(v) : _lfortran_f128_ceiling(v), t);
        }
        if (ASRUtils::extract_kind_from_ttype_t(t) == 10) {
            // Kind 10 stores a pointer in m_r. Truncate toward zero in long double.
            long double rv = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            return ASRUtils::make_RealConstant_r10(al, loc, truncl(rv), t);
        }
        double rv = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
        double val;
        if (rv > 0.0) {
            val = floor(rv);
        } else {
            val = ceil(rv);
        }
        return ASRUtils::make_RealConstant_util(al, loc, val, t);
    }

    static inline ASR::expr_t* instantiate_Fix (Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            ASR::ttype_t *return_type, Vec<ASR::call_arg_t>& new_args,
            int64_t overload_id, int index_kind) {
        ASR::ttype_t* arg_type = arg_types[0];
        return UnaryIntrinsicFunction::instantiate_functions(al, loc, scope,
            "fix", arg_type, return_type, new_args, overload_id, index_kind);
    }

} // namespace Fix

// `X` is the name of the function in the IntrinsicElementalFunctions enum and
// we use the same name for `create_X` and other places
// `stdeval` is the name of the function in the `std` namespace for compile
//  numerical time evaluation
// `lcompilers_name` is the name that we use in the C runtime library
// Kind 10 stores a pointer in RealConstant::m_r: it is folded with the long
// double variant of `stdeval`.
#define create_trig(X, stdeval, lcompilers_name, use_llvm_intrinsic)            \
namespace X {                                                                   \
    static inline ASR::expr_t *eval_##X(Allocator &al, const Location &loc,     \
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args,                           \
            diag::Diagnostics& /*diag*/) {                                      \
        LCOMPILERS_ASSERT(args.size() == 1);                                    \
        if (ASR::is_a<ASR::RealConstant_t>(*args[0]) &&                         \
                ASRUtils::extract_kind_from_ttype_t(t) == 10) {                 \
            long double rv = ASRUtils::real_constant_get_r10(                   \
                ASR::down_cast<ASR::RealConstant_t>(args[0]));                  \
            long double val = ::stdeval##l(rv);                                 \
            return ASRUtils::make_RealConstant_r10(al, loc, val, t);            \
        }                                                                       \
        lf_complex128 c16;                                                      \
        if( ASRUtils::extract_complex_r16(args[0], c16) ) {                     \
            return ASRUtils::make_ComplexConstant_c128(al, loc,                 \
                lf_c128_##stdeval(c16), t);                                     \
        }                                                                       \
        /* Like the runtime, which calls csinl, ..., for complex(10) */         \
        std::complex<long double> c10;                                          \
        if( ASRUtils::extract_complex_r10(args[0], c10) ) {                     \
            return ASRUtils::make_ComplexConstant_r10(al, loc,                  \
                std::stdeval(c10), t);                                          \
        }                                                                       \
        if( ASR::is_a<ASR::RealConstant_t>(*args[0]) &&                         \
                ASRUtils::extract_kind_from_ttype_t(t) == 16 ) {                \
            return ASRUtils::make_RealConstant_r16(al, loc,                     \
                _lfortran_f128_##stdeval(                                       \
                ASRUtils::real_constant_get_r16(                                \
                    ASR::down_cast<ASR::RealConstant_t>(args[0]))), t);         \
        }                                                                       \
        double rv = -1;                                                         \
        if( ASRUtils::extract_value(args[0], rv) ) {                            \
            double val = std::stdeval(rv);                                      \
            return ASRUtils::make_RealConstant_util(al, loc, val, t);     \
        } else {                                                                \
            std::complex<double> crv;                                           \
            if( ASRUtils::extract_value(args[0], crv) ) {                       \
                std::complex<double> val = std::stdeval(crv);                   \
                return ASRUtils::EXPR(ASRUtils::make_ComplexConstant_util(              \
                    al, loc, val.real(), val.imag(), t));                       \
            }                                                                   \
        }                                                                       \
        return nullptr;                                                         \
    }                                                                           \
    static inline ASR::expr_t* instantiate_##X (Allocator &al,                  \
            const Location &loc, SymbolTable *scope,                            \
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,           \
            Vec<ASR::call_arg_t>& new_args,int64_t overload_id,                 \
            int index_kind)  {                                                  \
        ASR::ttype_t* arg_type = arg_types[0];                                  \
        if constexpr (use_llvm_intrinsic) {                                     \
            return UnaryIntrinsicFunction::instantiate_llvm_real_intrinsic_or_runtime( \
                al, loc, scope, IntrinsicElementalFunctions::X, #lcompilers_name, \
                arg_type, return_type, new_args, overload_id, index_kind);      \
        } else {                                                                \
            return UnaryIntrinsicFunction::instantiate_functions(al, loc, scope,\
                #lcompilers_name, arg_type, return_type, new_args, overload_id, \
                index_kind);                                                    \
        }                                                                       \
    }                                                                           \
} // namespace X

create_trig(Sin, sin, sin, true)
create_trig(Cos, cos, cos, true)
create_trig(Tan, tan, tan, true)
create_trig(Asin, asin, asin, true)
create_trig(Acos, acos, acos, true)
create_trig(Atan, atan, atan, true)
create_trig(Sinh, sinh, sinh, true)
create_trig(Cosh, cosh, cosh, true)
create_trig(Tanh, tanh, tanh, true)
create_trig(Asinh, asinh, asinh, false)
create_trig(Acosh, acosh, acosh, false)
create_trig(Atanh, atanh, atanh, false)

namespace Log {
    static inline ASR::expr_t *eval_Log(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
            diag::Diagnostics& diag) {
        LCOMPILERS_ASSERT(args.size() == 1);
        lf_complex128 c16;
        if( ASRUtils::extract_complex_r16(args[0], c16) ) {
            lf_float128 zero = _lfortran_f128_from_double(0.0);
            if (_lfortran_f128_eq(c16.re, zero) && _lfortran_f128_eq(c16.im, zero)) {
                append_error(diag, "Complex argument of `log` cannot be zero", loc);
                return nullptr;
            }
            return ASRUtils::make_ComplexConstant_c128(al, loc, lf_c128_log(c16), t);
        }
        std::complex<long double> c10;
        if( ASRUtils::extract_complex_r10(args[0], c10) ) {
            if (c10 == std::complex<long double>(0.0L, 0.0L)) {
                append_error(diag, "Complex argument of `log` cannot be zero", loc);
                return nullptr;
            }
            return ASRUtils::make_ComplexConstant_r10(al, loc, std::log(c10), t);
        }
        if( ASR::is_a<ASR::RealConstant_t>(*args[0]) &&
                ASRUtils::extract_kind_from_ttype_t(t) == 10 ) {
            // kind=10 m_r is a pointer to the long double bytes
            long double val = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            if (val <= 0.0L) {
                append_error(diag, "Argument of `log` cannot be less than or equal to zero", loc);
                return nullptr;
            }
            return ASRUtils::make_RealConstant_r10(al, loc, ::logl(val), t);
        }
        if( ASR::is_a<ASR::RealConstant_t>(*args[0]) &&
                ASRUtils::extract_kind_from_ttype_t(t) == 16 ) {
            lf_float128 val = ASRUtils::real_constant_get_r16(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            if (_lfortran_f128_cmp(val, _lfortran_f128_from_double(0.0)) <= 0) {
                append_error(diag, "Argument of `log` cannot be less than or equal to zero", loc);
                return nullptr;
            }
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_log(val), t);
        }
        double rv = -1;
        if( ASRUtils::extract_value(args[0], rv) ) {
            if (rv <= 0.0) {
                append_error(diag, "Argument of `log` cannot be less than or equal to zero", loc);
                return nullptr;
            }
            double val = std::log(rv);
            return ASRUtils::make_RealConstant_util(al, loc, val, t);
        } else {
            std::complex<double> crv;
            if( ASRUtils::extract_value(args[0], crv) ) {
                if (crv == std::complex<double>(0.0, 0.0)) {
                    append_error(diag, "Complex argument of `log` cannot be zero", loc);
                    return nullptr;
                }
                std::complex<double> val = std::log(crv);
                return ASRUtils::EXPR(ASRUtils::make_ComplexConstant_util(
                    al, loc, val.real(), val.imag(), t));
            }
        }
        return nullptr;
    }
    static inline ASR::expr_t* instantiate_Log(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args,int64_t overload_id,
            int index_kind)  {
        return UnaryIntrinsicFunction::instantiate_llvm_real_intrinsic_or_runtime(
            al, loc, scope, IntrinsicElementalFunctions::Log, "log",
            arg_types[0], return_type, new_args, overload_id, index_kind);
    }
}

namespace MathIntrinsicFunction{
    static inline ASR::expr_t* instantiate_functions(Allocator &al, const Location &loc,
            SymbolTable *scope, std::string lcompiler_name, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        // See UnaryIntrinsicFunction::instantiate_functions: the helper and
        // its C interface take the value types, with pointer actuals (such as
        // ASSOCIATE names) loaded by codegen at the call.
        Vec<ASR::ttype_t*> value_arg_types;
        value_arg_types.reserve(al, arg_types.size());
        for (size_t i = 0; i < arg_types.size(); i++) {
            value_arg_types.push_back(al, ASRUtils::type_get_past_pointer(arg_types[i]));
        }
        std::string c_func_name = real_c_func_name(lcompiler_name, value_arg_types[0]);
        std::string new_name = "_lcompilers_" + lcompiler_name + "_"+ type_to_str_python_expr(value_arg_types[0], new_args[0].m_value);

        declare_basic_variables(new_name);
        if (scope->get_symbol(new_name)) {
            ASR::symbol_t *s = scope->get_symbol(new_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, expr_type(f->m_return_var));
        }
        fill_func_arg("x", value_arg_types[0]);
        auto result = declare(new_name, return_type, ReturnVar);
        {
            ASR::symbol_t *s = b.create_c_func(c_func_name, fn_symtab, return_type, value_arg_types.size(), value_arg_types);
            fn_symtab->add_symbol(c_func_name, s);
            dep.push_back(al, s2c(al, c_func_name));
            body.push_back(al, b.Assignment(result, b.Call(s, args, return_type)));
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.Call(new_symbol, new_args, return_type);
    }
}

// The host C library's Bessel functions; MSVC only provides them under the
// underscore-prefixed names.
namespace HostBessel {
    inline double j0(double x) {
#ifdef _MSC_VER
        return ::_j0(x);
#else
        return ::j0(x);
#endif
    }
    inline double j1(double x) {
#ifdef _MSC_VER
        return ::_j1(x);
#else
        return ::j1(x);
#endif
    }
    inline double y0(double x) {
#ifdef _MSC_VER
        return ::_y0(x);
#else
        return ::y0(x);
#endif
    }
    inline double y1(double x) {
#ifdef _MSC_VER
        return ::_y1(x);
#else
        return ::y1(x);
#endif
    }
    inline double jn(int n, double x) {
#ifdef _MSC_VER
        return ::_jn(n, x);
#else
        return ::jn(n, x);
#endif
    }
    inline double yn(int n, double x) {
#ifdef _MSC_VER
        return ::_yn(n, x);
#else
        return ::yn(n, x);
#endif
    }
    // glibc provides j0l and the other long-double Bessel entry points.
    // Apple, MSVC, and Emscripten do not. Those hosts fold through the
    // double entry point. real(10) there is not the x87 format.
    inline long double j0l(long double x) {
#if defined(_MSC_VER)
        return static_cast<long double>(::_j0(static_cast<double>(x)));
#elif defined(__GLIBC__)
        return ::j0l(x);
#else
        return static_cast<long double>(::j0(static_cast<double>(x)));
#endif
    }
    inline long double j1l(long double x) {
#if defined(_MSC_VER)
        return static_cast<long double>(::_j1(static_cast<double>(x)));
#elif defined(__GLIBC__)
        return ::j1l(x);
#else
        return static_cast<long double>(::j1(static_cast<double>(x)));
#endif
    }
    inline long double y0l(long double x) {
#if defined(_MSC_VER)
        return static_cast<long double>(::_y0(static_cast<double>(x)));
#elif defined(__GLIBC__)
        return ::y0l(x);
#else
        return static_cast<long double>(::y0(static_cast<double>(x)));
#endif
    }
    inline long double y1l(long double x) {
#if defined(_MSC_VER)
        return static_cast<long double>(::_y1(static_cast<double>(x)));
#elif defined(__GLIBC__)
        return ::y1l(x);
#else
        return static_cast<long double>(::y1(static_cast<double>(x)));
#endif
    }
    inline long double jnl(int n, long double x) {
#if defined(_MSC_VER)
        return static_cast<long double>(::_jn(n, static_cast<double>(x)));
#elif defined(__GLIBC__)
        return ::jnl(n, x);
#else
        return static_cast<long double>(::jn(n, static_cast<double>(x)));
#endif
    }
    inline long double ynl(int n, long double x) {
#if defined(_MSC_VER)
        return static_cast<long double>(::_yn(n, static_cast<double>(x)));
#elif defined(__GLIBC__)
        return ::ynl(n, x);
#else
        return static_cast<long double>(::yn(n, static_cast<double>(x)));
#endif
    }
} // namespace HostBessel

// Folds a trigonometric function whose run-time implementation reduces its
// argument exactly (sind, cosd, tand, sinpi, cospi, tanpi): real(4) and
// real(8) call the run-time functions themselves, so that folding and run
// time agree bit for bit with the same libm; real(10) and real(16) use the
// binary128 implementation.
static inline ASR::expr_t *eval_trig_exact_reduction(Allocator &al,
        const Location &loc, ASR::ttype_t *t, Vec<ASR::expr_t*> &args,
        float (*sp_fn)(float), double (*dp_fn)(double),
        lf_float128 (*qp_fn)(lf_float128)) {
    LCOMPILERS_ASSERT(args.size() == 1);
    if (!ASR::is_a<ASR::RealConstant_t>(*args[0])) return nullptr;
    ASR::RealConstant_t *c = ASR::down_cast<ASR::RealConstant_t>(args[0]);
    int kind = ASRUtils::extract_kind_from_ttype_t(t);
    if (kind == 16) {
        return ASRUtils::make_RealConstant_r16(al, loc,
            qp_fn(ASRUtils::real_constant_get_r16(c)), t);
    }
    if (kind == 10) {
        // Kind 10 stores a pointer in m_r.
        lf_float128 x = _lfortran_f128_from_long_double(
            ASRUtils::real_constant_get_r10(c));
        return ASRUtils::make_RealConstant_r10(al, loc,
            _lfortran_f128_to_long_double(qp_fn(x)), t);
    }
    if (kind == 4) {
        return ASRUtils::make_RealConstant_util(al, loc,
            sp_fn(static_cast<float>(c->m_r)), t);
    }
    return ASRUtils::make_RealConstant_util(al, loc, dp_fn(c->m_r), t);
}

#define create_math_bindc(math_func, stdeval, stdeval_ld, degree, lcompilers_name, quad_eval)           \
namespace math_func {                                                                                   \
    static inline ASR::expr_t *eval_##math_func(Allocator &al, const Location &loc,                     \
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args,                                                   \
            diag::Diagnostics& /*diag*/) {                                                              \
        LCOMPILERS_ASSERT(args.size() == 1);                                                            \
        if (ASRUtils::extract_kind_from_ttype_t(t) == 16) {                                             \
            lf_float128 arg = ASRUtils::real_expr_get_r16(args[0]);                                     \
            lf_float128 y;                                                                              \
            if (std::string(#math_func) == "BesselJ0") {                                                \
                if (!_lfortran_f128_jn_try(0, arg, &y)) return nullptr;                                         \
            } else if (std::string(#math_func) == "BesselJ1") {                                          \
                if (!_lfortran_f128_jn_try(1, arg, &y)) return nullptr;                                         \
            } else {                                                                                    \
                lf_float128 (*quad_fn)(lf_float128) = quad_eval;                                        \
                if (!quad_fn) {                                                                         \
                    return nullptr;                                                                     \
                }                                                                                       \
                y = quad_fn(arg);                                                                       \
            }                                                                                           \
            return ASRUtils::make_RealConstant_r16(al, loc, y, t);                                      \
        }                                                                                               \
        if (ASRUtils::extract_kind_from_ttype_t(t) == 10) {                                             \
            /* Kind 10 stores a pointer in m_r. Fold in long double. */                                 \
            long double rv = ASRUtils::real_constant_get_r10(                                           \
                ASR::down_cast<ASR::RealConstant_t>(args[0]));                                          \
            long double PI = 3.141592653589793238462643383279502884L;                                   \
            long double result = stdeval_ld(rv);                                                        \
            if ( degree == 1 ) {                                                                        \
                result = result * 180.0L / PI;                                                          \
            }                                                                                           \
            return ASRUtils::make_RealConstant_r10(al, loc, result, t);                                 \
        }                                                                                               \
        double rv = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;                                  \
        double result = stdeval(rv);                                                                    \
        if ( degree == 1 ) {                                                                            \
            double PI = 3.14159265358979323846;                                                         \
            result = result * 180.0/PI;                                                                 \
        }                                                                                               \
        return ASRUtils::make_RealConstant_util(al, loc, result, t);                              \
    }                                                                                                   \
    static inline ASR::expr_t* instantiate_##math_func (Allocator &al,                                  \
            const Location &loc, SymbolTable *scope,                                                    \
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,                                   \
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id, int index_kind)  {                     \
        return MathIntrinsicFunction::instantiate_functions(al, loc, scope,                             \
            #lcompilers_name, arg_types, return_type, new_args, overload_id, index_kind);               \
    }                                                                                                   \
} // namespace math_func

/*
    Degree acts as a switch
    - if degree = 1, math function output is in degrees
    - degree = 0, implies no change in input or output ( radians )
*/

create_math_bindc(BesselJ0, HostBessel::j0, HostBessel::j0l, 0, bessel_j0, _lfortran_f128_j0)
create_math_bindc(BesselJ1, HostBessel::j1, HostBessel::j1l, 0, bessel_j1, _lfortran_f128_j1)
create_math_bindc(BesselY0, HostBessel::y0, HostBessel::y0l, 0, bessel_y0, _lfortran_f128_y0)
create_math_bindc(BesselY1, HostBessel::y1, HostBessel::y1l, 0, bessel_y1, _lfortran_f128_y1)
create_math_bindc(Asind, asin, asinl, 1, asind, _lfortran_f128_asind)
create_math_bindc(Acosd, acos, acosl, 1, acosd, _lfortran_f128_acosd)
create_math_bindc(Atand, atan, atanl, 1, atand, _lfortran_f128_atand)

namespace Sind {
    static inline ASR::expr_t *eval_Sind(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
            diag::Diagnostics& /*diag*/) {
        return eval_trig_exact_reduction(al, loc, t, args, _lfortran_ssind,
            _lfortran_dsind, _lfortran_f128_sind);
    }
    static inline ASR::expr_t* instantiate_Sind(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id, int index_kind) {
        return MathIntrinsicFunction::instantiate_functions(al, loc, scope,
            "sind", arg_types, return_type, new_args, overload_id, index_kind);
    }
} // namespace Sind

namespace Cosd {
    static inline ASR::expr_t *eval_Cosd(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
            diag::Diagnostics& /*diag*/) {
        return eval_trig_exact_reduction(al, loc, t, args, _lfortran_scosd,
            _lfortran_dcosd, _lfortran_f128_cosd);
    }
    static inline ASR::expr_t* instantiate_Cosd(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id, int index_kind) {
        return MathIntrinsicFunction::instantiate_functions(al, loc, scope,
            "cosd", arg_types, return_type, new_args, overload_id, index_kind);
    }
} // namespace Cosd

namespace Tand {
    static inline ASR::expr_t *eval_Tand(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
            diag::Diagnostics& /*diag*/) {
        return eval_trig_exact_reduction(al, loc, t, args, _lfortran_stand,
            _lfortran_dtand, _lfortran_f128_tand);
    }
    static inline ASR::expr_t* instantiate_Tand(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id, int index_kind) {
        return MathIntrinsicFunction::instantiate_functions(al, loc, scope,
            "tand", arg_types, return_type, new_args, overload_id, index_kind);
    }
} // namespace Tand

#define create_math_pi_input(math_func, sp_eval, dp_eval, c_name, lcompilers_name, quad_eval)           \
namespace math_func {                                                                                   \
    static inline ASR::expr_t *eval_##math_func(Allocator &al, const Location &loc,                     \
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args,                                                   \
            diag::Diagnostics& /*diag*/) {                                                              \
        return eval_trig_exact_reduction(al, loc, t, args, sp_eval, dp_eval, quad_eval);                \
    }                                                                                                   \
    static inline ASR::expr_t* instantiate_##math_func (Allocator &al,                                  \
            const Location &loc, SymbolTable *scope,                                                    \
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,                                   \
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id, int index_kind)  {                     \
        ASR::ttype_t* arg_type = arg_types[0];                                                          \
        if (ASRUtils::extract_kind_from_ttype_t(arg_type) != 10) {                                      \
            return MathIntrinsicFunction::instantiate_functions(al, loc, scope,                         \
                lcompilers_name, arg_types, return_type, new_args, overload_id, index_kind);            \
        }                                                                                               \
        /* real(10) has no run-time function: evaluate c_name(x*pi). */                                 \
        std::string c_func_name = real_c_func_name(c_name, arg_type);                                   \
        std::string new_name = "_lcompilers_" + std::string(lcompilers_name) + "_" +                    \
            type_to_str_python_expr(arg_type, new_args[0].m_value);                                     \
        declare_basic_variables(new_name);                                                              \
        if (scope->get_symbol(new_name)) {                                                              \
            ASR::symbol_t *s = scope->get_symbol(new_name);                                             \
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);                                    \
            return b.Call(s, new_args, expr_type(f->m_return_var));                                     \
        }                                                                                               \
        fill_func_arg("x", arg_type);                                                                   \
        auto result = declare(new_name, return_type, ReturnVar);                                        \
        {                                                                                               \
            ASR::symbol_t *s = b.create_c_func(c_func_name, fn_symtab, return_type, arg_types.size(),   \
                arg_types);                                                                             \
            fn_symtab->add_symbol(c_func_name, s);                                                      \
            dep.push_back(al, s2c(al, c_func_name));                                                    \
            auto PI = declare("_lcompiler_pi", arg_type, Local);                                        \
            body.push_back(al, b.Assignment(PI, make_pi_constant(al, loc, arg_type)));                  \
            Vec<ASR::expr_t*> call_args; call_args.reserve(al, 1);                                      \
            call_args.push_back(al, b.Mul(args[0], PI));                                                 \
            body.push_back(al, b.Assignment(result, b.Call(s, call_args, return_type)));                \
        }                                                                                               \
        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,                  \
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);            \
        scope->add_symbol(fn_name, new_symbol);                                                         \
        return b.Call(new_symbol, new_args, return_type);                                               \
    }                                                                                                   \
} // namespace math_func

#define create_math_pi_output(math_func, stdeval, c_name, lcompilers_name, quad_eval)                   \
namespace math_func {                                                                                   \
    static inline ASR::expr_t *eval_##math_func(Allocator &al, const Location &loc,                     \
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args,                                                   \
            diag::Diagnostics& /*diag*/) {                                                              \
        LCOMPILERS_ASSERT(args.size() == 1);                                                            \
        if (ASRUtils::extract_kind_from_ttype_t(t) == 16) {                                             \
            if (!ASR::is_a<ASR::RealConstant_t>(*args[0])) return nullptr;                              \
            return ASRUtils::make_RealConstant_r16(al, loc,                                             \
                quad_eval(ASRUtils::real_expr_get_r16(args[0])), t);                                    \
        }                                                                                               \
        if (ASRUtils::extract_kind_from_ttype_t(t) == 10) {                                             \
            /* Kind 10 stores a pointer in m_r. Fold in long double. */                                 \
            if (!ASR::is_a<ASR::RealConstant_t>(*args[0])) return nullptr;                              \
            long double rv = ASRUtils::real_constant_get_r10(                                           \
                ASR::down_cast<ASR::RealConstant_t>(args[0]));                                          \
            long double PI = 3.141592653589793238462643383279502884L;                                   \
            return ASRUtils::make_RealConstant_r10(al, loc, std::stdeval(rv) / PI, t);                  \
        }                                                                                               \
        double rv = -1;                                                                                 \
        if( ASRUtils::extract_value(args[0], rv) ) {                                                    \
            double PI = 3.14159265358979323846;                                                         \
            double result = std::stdeval(rv) / PI;                                                      \
            return ASRUtils::make_RealConstant_util(al, loc, result, t);                          \
        }                                                                                               \
        return nullptr;                                                                                 \
    }                                                                                                   \
    static inline ASR::expr_t* instantiate_##math_func (Allocator &al,                                  \
            const Location &loc, SymbolTable *scope,                                                    \
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,                                   \
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/)  {             \
        ASR::ttype_t* arg_type = arg_types[0];                                                          \
        std::string c_func_name = real_c_func_name(c_name, arg_type);                                   \
        std::string new_name = "_lcompilers_" + std::string(lcompilers_name) + "_" +                    \
            type_to_str_python_expr(arg_type, new_args[0].m_value);                                     \
        declare_basic_variables(new_name);                                                              \
        if (scope->get_symbol(new_name)) {                                                              \
            ASR::symbol_t *s = scope->get_symbol(new_name);                                             \
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);                                    \
            return b.Call(s, new_args, expr_type(f->m_return_var));                                     \
        }                                                                                               \
        fill_func_arg("x", arg_type);                                                                   \
        auto result = declare(new_name, return_type, ReturnVar);                                        \
        {                                                                                               \
            ASR::symbol_t *s = b.create_c_func(c_func_name, fn_symtab, return_type, arg_types.size(),   \
                arg_types);                                                                             \
            fn_symtab->add_symbol(c_func_name, s);                                                      \
            dep.push_back(al, s2c(al, c_func_name));                                                    \
            auto PI = declare("_lcompiler_pi", arg_type, Local);                                        \
            body.push_back(al, b.Assignment(PI, make_pi_constant(al, loc, arg_type)));                  \
            body.push_back(al, b.Assignment(result, b.Div(b.Call(s, args, return_type), PI)));          \
        }                                                                                               \
        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,                  \
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);            \
        scope->add_symbol(fn_name, new_symbol);                                                         \
        return b.Call(new_symbol, new_args, return_type);                                               \
    }                                                                                                   \
} // namespace math_func

create_math_pi_input(Sinpi, _lfortran_ssinpi, _lfortran_dsinpi, "sin", "sinpi", _lfortran_f128_sinpi)
create_math_pi_input(Cospi, _lfortran_scospi, _lfortran_dcospi, "cos", "cospi", _lfortran_f128_cospi)
create_math_pi_input(Tanpi, _lfortran_stanpi, _lfortran_dtanpi, "tan", "tanpi", _lfortran_f128_tanpi)
create_math_pi_output(Asinpi, asin, "asin", "asinpi", _lfortran_f128_asinpi)
create_math_pi_output(Acospi, acos, "acos", "acospi", _lfortran_f128_acospi)
create_math_pi_output(Atanpi, atan, "atan", "atanpi", _lfortran_f128_atanpi)

namespace Aimag {

    static inline ASR::expr_t *eval_Aimag(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        ASRUtils::ASRBuilder b(al, loc);
        std::complex<double> crv;
        std::complex<long double> c10;
        ASR::expr_t* value = ASRUtils::expr_value(args[0]);
        if( value && ASR::is_a<ASR::ComplexConstant_t>(*value) ) {
            return ASRUtils::complex_constant_part_to_real(al, loc,
                ASR::down_cast<ASR::ComplexConstant_t>(value), true, t);
        } else if( ASRUtils::extract_complex_r10(value, c10) ) {
            return ASRUtils::make_RealConstant_r10(al, loc, c10.imag(), t);
        } else if( ASRUtils::extract_value(args[0], crv) ) {
            ASR::ComplexConstant_t *c = ASR::down_cast<ASR::ComplexConstant_t>(ASRUtils::expr_value(args[0]));
            return ASRUtils::make_RealConstant_util(al, loc, c->m_im, t);
        } else {
            return nullptr;
        }
    }

    static inline ASR::expr_t* instantiate_Aimag(Allocator &al,
            const Location &loc, SymbolTable* scope,
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &new_args,int64_t /*overload_id*/, int /*index_kind*/)  {
        declare_basic_variables("_lcompilers_aimag_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        body.push_back(al, b.Assignment(result, EXPR(ASR::make_ComplexIm_t(al, loc,
            args[0], return_type, nullptr))));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Aimag

namespace Atan2 {
    /* Folds atan2(y, x) of kind 10 and 16 constants, which extract_value
       (double) does not read. `quad_eval` gives the kind 16 result; kind 10
       folds in long double as atan2(y, x) * num / den. Returns nullptr for
       other kinds, non-constant arguments and arguments whose kind differs
       from the result kind. */
    static inline ASR::expr_t *eval_atan2_r10_r16(Allocator &al,
            const Location &loc, ASR::ttype_t *t, Vec<ASR::expr_t*>& args,
            lf_float128 (*quad_eval)(lf_float128, lf_float128),
            long double num, long double den) {
        if (!ASR::is_a<ASR::RealConstant_t>(*args[0]) ||
                !ASR::is_a<ASR::RealConstant_t>(*args[1])) {
            return nullptr;
        }
        int kind = ASRUtils::extract_kind_from_ttype_t(t);
        if (ASRUtils::extract_kind_from_ttype_t(
                    ASRUtils::expr_type(args[0])) != kind ||
                ASRUtils::extract_kind_from_ttype_t(
                    ASRUtils::expr_type(args[1])) != kind) {
            return nullptr;
        }
        if (kind == 16) {
            return ASRUtils::make_RealConstant_r16(al, loc, quad_eval(
                ASRUtils::real_expr_get_r16(args[0]),
                ASRUtils::real_expr_get_r16(args[1])), t);
        }
        if (kind == 10) {
            long double y = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            long double x = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[1]));
            long double result = std::atan2(y, x) * num / den;
            return ASRUtils::make_RealConstant_r10(al, loc, result, t);
        }
        return nullptr;
    }

    static inline ASR::expr_t *eval_Atan2(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        LCOMPILERS_ASSERT(args.size() == 2);
        if (ASR::expr_t *r = eval_atan2_r10_r16(al, loc, t, args,
                _lfortran_f128_atan2, 1.0L, 1.0L)) {
            return r;
        }
        double rv = -1, rv2 = -1;
        if( ASRUtils::extract_value(args[0], rv) && ASRUtils::extract_value(args[1], rv2) ) {
            double val = std::atan2(rv,rv2);
            return ASRUtils::make_RealConstant_util(al, loc, val, t);
        }
        return nullptr;
    }
    static inline ASR::expr_t* instantiate_Atan2 (Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args,int64_t /*overload_id*/, int /*index_kind*/) {
        ASR::ttype_t* arg_type = arg_types[0];
        std::string c_func_name;
        std::string new_name = "atan2";
        switch (arg_type->type) {
            case ASR::ttypeType::Complex : {
                if (ASRUtils::extract_kind_from_ttype_t(arg_type) == 4) {
                    c_func_name = "_lfortran_c" + new_name;
                } else {
                    c_func_name = "_lfortran_z" + new_name;
                }
                break;
            }
            default : {
                c_func_name = real_c_func_name(new_name, arg_type);
            }
        }
        new_name = "_lcompilers_" + new_name + "_" + type_to_str_python_expr(arg_type, new_args[0].m_value);

        declare_basic_variables(new_name);
        if (scope->get_symbol(new_name)) {
            ASR::symbol_t *s = scope->get_symbol(new_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, expr_type(f->m_return_var));
        }
        fill_func_arg("x", arg_type);
        fill_func_arg("y", arg_type);
        auto result = declare(new_name, return_type, ReturnVar);
        {
            ASR::symbol_t *s = b.create_c_func(c_func_name, fn_symtab, return_type, arg_types.size(), arg_types);
            fn_symtab->add_symbol(c_func_name, s);
            dep.push_back(al, s2c(al, c_func_name));
            body.push_back(al, b.Assignment(result, b.Call(s, args, return_type)));
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
        body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.Call(new_symbol, new_args, return_type);
    }
}

namespace Atan2d {
    static inline ASR::expr_t *eval_Atan2d(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        LCOMPILERS_ASSERT(args.size() == 2);
        if (ASR::expr_t *r = Atan2::eval_atan2_r10_r16(al, loc, t, args,
                _lfortran_f128_atan2d, 180.0L, 3.141592653589793238462643383279502884L)) {
            return r;
        }
        double rv = -1, rv2 = -1;
        if( ASRUtils::extract_value(args[0], rv) && ASRUtils::extract_value(args[1], rv2) ) {
            double val = std::atan2(rv,rv2);
            double PI = 3.14159265358979323846;
            val = val * 180.0/PI;
            return ASRUtils::make_RealConstant_util(al, loc, val, t);
        }
        return nullptr;
    }
    static inline ASR::expr_t* instantiate_Atan2d(Allocator &al,
        const Location &loc, SymbolTable *scope,
        Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args,int64_t /*overload_id*/, int /*index_kind*/) {
        ASR::ttype_t* arg_type = arg_types[0];
        std::string c_func_name;
        std::string new_name = "atan2";
        switch (arg_type->type) {
            case ASR::ttypeType::Complex : {
                if (ASRUtils::extract_kind_from_ttype_t(arg_type) == 4) {
                    c_func_name = "_lfortran_c" + new_name;
                } else {
                    c_func_name = "_lfortran_z" + new_name;
                }
                break;
            }
            default : {
                c_func_name = real_c_func_name(new_name, arg_type);
            }
        }
        new_name = "_lcompilers_" + new_name + "_" + type_to_str_python_expr(arg_type, new_args[0].m_value) + "_degrees";

        declare_basic_variables(new_name);
        if (scope->get_symbol(new_name)) {
            ASR::symbol_t *s = scope->get_symbol(new_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, expr_type(f->m_return_var));
        }
        fill_func_arg("x", arg_type);
        fill_func_arg("y", arg_type);
        auto result = declare(new_name, return_type, ReturnVar);
        {
            ASR::symbol_t *s = b.create_c_func(c_func_name, fn_symtab, return_type, arg_types.size(), arg_types);
            fn_symtab->add_symbol(c_func_name, s);
            dep.push_back(al, s2c(al, c_func_name));
            auto PI = declare("_lcompiler_pi", arg_type, Local);
            body.push_back(al, b.Assignment(PI, make_pi_constant(al, loc, arg_type)));
            body.push_back(al, b.Assignment(result, b.Call(s, args, return_type)));
            body.push_back(al, b.Assignment(result, b.Mul(result, b.Div(ASRUtils::make_RealConstant_util(al, loc, 180.0, arg_type), PI))));
        }
        
        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
        body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.Call(new_symbol, new_args, return_type);
    }

}

namespace Atan2pi {
    static inline ASR::expr_t *eval_Atan2pi(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        LCOMPILERS_ASSERT(args.size() == 2);
        if (ASR::expr_t *r = Atan2::eval_atan2_r10_r16(al, loc, t, args,
                _lfortran_f128_atan2pi, 1.0L, 3.141592653589793238462643383279502884L)) {
            return r;
        }
        double rv = -1, rv2 = -1;
        if( ASRUtils::extract_value(args[0], rv) && ASRUtils::extract_value(args[1], rv2) ) {
            double val = std::atan2(rv,rv2);
            double PI = 3.14159265358979323846;
            val = val / PI;
            return ASRUtils::make_RealConstant_util(al, loc, val, t);
        }
        return nullptr;
    }
    static inline ASR::expr_t* instantiate_Atan2pi(Allocator &al,
        const Location &loc, SymbolTable *scope,
        Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args,int64_t /*overload_id*/, int /*index_kind*/) {
        ASR::ttype_t* arg_type = arg_types[0];
        std::string c_func_name;
        std::string new_name = "atan2";
        switch (arg_type->type) {
            case ASR::ttypeType::Complex : {
                if (ASRUtils::extract_kind_from_ttype_t(arg_type) == 4) {
                    c_func_name = "_lfortran_c" + new_name;
                } else {
                    c_func_name = "_lfortran_z" + new_name;
                }
                break;
            }
            default : {
                c_func_name = real_c_func_name(new_name, arg_type);
            }
        }
        new_name = "_lcompilers_" + new_name + "_" + type_to_str_python_expr(arg_type, new_args[0].m_value) + "_pi";

        declare_basic_variables(new_name);
        if (scope->get_symbol(new_name)) {
            ASR::symbol_t *s = scope->get_symbol(new_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, expr_type(f->m_return_var));
        }
        fill_func_arg("x", arg_type);
        fill_func_arg("y", arg_type);
        auto result = declare(new_name, return_type, ReturnVar);
        {
            ASR::symbol_t *s = b.create_c_func(c_func_name, fn_symtab, return_type, arg_types.size(), arg_types);
            fn_symtab->add_symbol(c_func_name, s);
            dep.push_back(al, s2c(al, c_func_name));
            auto PI = declare("_lcompiler_pi", arg_type, Local);
            body.push_back(al, b.Assignment(PI, make_pi_constant(al, loc, arg_type)));
            body.push_back(al, b.Assignment(result, b.Div(b.Call(s, args, return_type), PI)));
        }
        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
        body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.Call(new_symbol, new_args, return_type);
    }
};

namespace Hypot {

    static inline ASR::expr_t* instantiate_Hypot(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/);

} // namespace Hypot

namespace Abs {

    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        const Location& loc = x.base.base.loc;
        ASRUtils::require_impl(x.n_args == 1,
            "Elemental intrinsics must have only 1 input argument",
            loc, diagnostics);

        ASR::ttype_t* input_type = ASRUtils::expr_type(x.m_args[0]);
        ASR::ttype_t* output_type = x.m_type;
        std::string input_type_str = ASRUtils::get_type_code(input_type);
        std::string output_type_str = ASRUtils::get_type_code(output_type);
        if (ASRUtils::is_complex(*input_type)) {
            ASRUtils::require_impl(ASRUtils::is_real(*output_type),
                "Abs intrinsic must return output of real for complex input, found: " + output_type_str,
                loc, diagnostics);
            int input_kind = ASRUtils::extract_kind_from_ttype_t(input_type);
            int output_kind = ASRUtils::extract_kind_from_ttype_t(output_type);
            ASRUtils::require_impl(input_kind == output_kind,
                "The input and output type of Abs intrinsic must be of same kind, input kind: " +
                std::to_string(input_kind) + " output kind: " + std::to_string(output_kind),
                loc, diagnostics);
        } else {
            ASRUtils::require_impl(ASRUtils::check_equal_type(input_type, output_type,
                 x.m_args[0], const_cast<ASR::expr_t*>(&x.base), true),
                "The input and output type of Abs intrinsic must exactly match, input type: " +
                input_type_str + " output type: " + output_type_str, loc, diagnostics);
        }
    }

    static ASR::expr_t *eval_Abs(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        LCOMPILERS_ASSERT(ASRUtils::all_args_evaluated(args, false, true));
        ASR::expr_t* arg = args[0];
        lf_complex128 c16;
        if (ASRUtils::extract_complex_r16(arg, c16)) {
            return ASRUtils::make_RealConstant_r16(al, loc, lf_c128_abs(c16), t);
        }
        std::complex<long double> c10;
        if (ASRUtils::extract_complex_r10(arg, c10)) {
            return ASRUtils::make_RealConstant_r10(al, loc,
                hypotl(c10.real(), c10.imag()), t);
        }
        if (ASRUtils::is_real(*expr_type(arg))) {
            int kind = ASRUtils::extract_kind_from_ttype_t(expr_type(arg));
            if (kind == 16) {
                return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_abs(ASRUtils::real_expr_get_r16(arg)), t);
            }
            // Kind 10 stores a pointer in m_r. Reading it as a double folds
            // abs(-1.5_10) to a denormal.
            if (kind == 10) {
                long double rv = ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(arg));
                return ASRUtils::make_RealConstant_r10(al, loc, fabsl(rv), t);
            }
            double rv = ASR::down_cast<ASR::RealConstant_t>(arg)->m_r;
            double val = std::abs(rv);
            return ASRUtils::make_RealConstant_util(al, loc, val, t);
        } else if (ASRUtils::is_integer(*expr_type(arg))) {
            if (ASRUtils::extract_kind_from_ttype_t(t) == 16) {
                return ASRUtils::make_IntegerConstant_i16(al, loc,
                    lf_i128_abs(ASRUtils::extract_int128_value(arg)), t);
            }
            int64_t rv = ASR::down_cast<ASR::IntegerConstant_t>(arg)->m_n;
            int64_t val = std::abs(rv);
            return make_ConstantWithType(make_IntegerConstant_t, val, t, loc);
        } else if (ASRUtils::is_complex(*expr_type(arg))) {
            double re = ASRUtils::complex_constant_re(ASR::down_cast<ASR::ComplexConstant_t>(arg));
            double im = ASRUtils::complex_constant_im(ASR::down_cast<ASR::ComplexConstant_t>(arg));
            std::complex<double> x(re, im);
            double result = std::abs(x);
            return ASRUtils::make_RealConstant_util(al, loc, result, t);
        } else {
            return nullptr;
        }
    }

    static inline ASR::asr_t* create_Abs(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args,
            diag::Diagnostics& diag) {
        if (args.size() != 1) {
            append_error(diag, "Intrinsic abs function accepts exactly 1 argument", loc);
            return nullptr;
        }
        ASR::ttype_t *type = ASRUtils::expr_type(args[0]);
        if (!ASRUtils::is_integer(*type) && !ASRUtils::is_real(*type)
                && !ASRUtils::is_complex(*type)) {
            append_error(diag, "Argument of the abs function must be Integer, Real or Complex",
                args[0]->base.loc);
            return nullptr;
        }
        // if the argument is "complex" (scalar or array or pointer ...)
        // the return argument is of type "real", so we change "type" accordingly
        if (is_complex(*type)) {
            ASR::ttype_t* real_type = TYPE(ASR::make_Real_t(al, type->base.loc,
                                        ASRUtils::extract_kind_from_ttype_t(type)));
            if (ASR::is_a<ASR::Array_t>(*type)) {
                ASR::Array_t* e = ASR::down_cast<ASR::Array_t>(type);
                type = TYPE(ASR::make_Array_t(al, type->base.loc, real_type,
                                    e->m_dims, e->n_dims, e->m_physical_type, e->m_memory_space));
            } else {
                type = real_type;
            }
        }
        // array_struct_temporary: TODO: Calculate type according to input arguments
        return UnaryIntrinsicFunction::create_UnaryFunction(al, loc, args, eval_Abs,
            static_cast<int64_t>(IntrinsicElementalFunctions::Abs), 0,
            ASRUtils::type_get_past_allocatable(type), diag, true);
    }

    static inline ASR::expr_t* instantiate_Abs(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id, int /*index_kind*/) {
        // For integer/real without FunctionCall in args: use IntrinsicElementalFunction
        // which gets lowered to LLVM fabs/select intrinsics
        if ((is_integer(*arg_types[0]) || is_real(*arg_types[0])) &&
            !contains_function_call(new_args[0].m_value)) {
            Vec<ASR::expr_t*> args; args.reserve(al, 1);
            args.push_back(al, new_args[0].m_value);
            return EXPR(ASR::make_IntrinsicElementalFunction_t(al, loc,
                static_cast<int64_t>(IntrinsicElementalFunctions::Abs),
                args.p, 1, overload_id, return_type, nullptr));
        }
        // Complex or args contain FunctionCall: create wrapper function
        std::string func_name = "_lcompilers_abs_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value);
        declare_basic_variables(func_name);
        if (scope->get_symbol(func_name)) {
            ASR::symbol_t *s = scope->get_symbol(func_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, expr_type(f->m_return_var), nullptr);
        }
        fill_func_arg("x", arg_types[0]);
        auto result = declare(func_name, return_type, ReturnVar);
        if (is_integer(*arg_types[0]) || is_real(*arg_types[0])) {
            if (is_integer(*arg_types[0])) {
                body.push_back(al, b.If(b.GtE(args[0], b.i_t(0, arg_types[0])), {
                    b.Assignment(result, args[0])
                }, {
                    b.Assignment(result, b.i_neg(args[0], arg_types[0]))
                }));
            } else {
                // Not `x >= 0`, which keeps the sign of a negative zero
                Vec<ASR::expr_t*> abs_args; abs_args.reserve(al, 1);
                abs_args.push_back(al, args[0]);
                body.push_back(al, b.Assignment(result,
                    EXPR(ASR::make_IntrinsicElementalFunction_t(al, loc,
                        static_cast<int64_t>(IntrinsicElementalFunctions::Abs),
                        abs_args.p, 1, overload_id, arg_types[0], nullptr))));
            }
        } else {
            // Complex type: abs(x) = hypot(real(x), aimag(x))
            ASR::ttype_t *real_type = TYPE(ASR::make_Real_t(al, loc,
                                        ASRUtils::extract_kind_from_ttype_t(arg_types[0])));
            ASR::down_cast<ASR::Variable_t>(ASR::down_cast<ASR::Var_t>(result)->m_v)->m_type = return_type = real_type;

            auto re = declare("_lcompilers_abs_re", real_type, Local);
            auto im = declare("_lcompilers_abs_im", real_type, Local);

            // re = real(x), im = aimag(x)
            body.push_back(al, b.Assignment(re, EXPR(ASR::make_ComplexRe_t(al, loc,
                args[0], real_type, nullptr))));
            body.push_back(al, b.Assignment(im, EXPR(ASR::make_ComplexIm_t(al, loc,
                args[0], real_type, nullptr))));
            body.push_back(al, b.Assignment(result,
                b.CallIntrinsic(scope, { real_type, real_type }, { re, im },
                    real_type, 0, Hypot::instantiate_Hypot)));
        }
        ASR::symbol_t *f_sym = make_ASR_Function_t(func_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(func_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Abs

namespace Radix {

    static ASR::expr_t *eval_Radix(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        ASRUtils::ASRBuilder b(al, loc);
        return b.i32(2);
    }

}  // namespace Radix

namespace StorageSize {

    static ASR::expr_t *eval_StorageSize(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::ttype_t* arg_type = expr_type(args[0]);
        ASR::ttype_t* type = ASRUtils::type_get_past_array(
                                 ASRUtils::type_get_past_allocatable(
                                     ASRUtils::type_get_past_pointer(arg_type)));
        
        if (is_character(*type)) {
            int64_t len;
            //  Directly downcast 'type', as wrappers are already stripped
            if(!ASRUtils::extract_value(ASR::down_cast<ASR::String_t>(type)->m_len, len)){
                // Deferred length: return nullptr so it evaluates at runtime (codegen)
                return nullptr; 
            }
            return ASRUtils::make_IntegerConstant_util(al, loc, 8*len, t1);
            
        } else if (ASR::is_a<ASR::StructType_t>(*type) ||
                   ASR::is_a<ASR::CPtr_t>(*type)) {
            if (ASRUtils::is_class_type(type)) {
                // Polymorphic entity: storage size depends on the dynamic type
                // and must be evaluated at run time.
                return nullptr;
            }
            int64_t size_bytes = -1;
            if (ASR::is_a<ASR::StructType_t>(*type)) {
                // The type alone lists only the components the derived type
                // declares itself, so for an extended type it leaves out the
                // inherited ones. Go through the declared type symbol, which
                // is what the backends build the layout from.
                size_bytes = ASRUtils::get_struct_expr_byte_size(args[0]);
            }
            if (size_bytes <= 0) {
                auto [type_size_bytes, _align] = ASRUtils::compute_type_size_align(type);
                (void)_align;
                size_bytes = type_size_bytes;
            }
            if (size_bytes > 0) {
                return ASRUtils::make_IntegerConstant_util(al, loc, size_bytes * 8, t1);
            }
            return ASRUtils::make_IntegerConstant_util(al, loc, 32, t1);
            
        } else if (is_complex(*type)) { 
            int64_t kind = ASRUtils::extract_kind_from_ttype_t(type);
            if (kind == 4) return ASRUtils::make_IntegerConstant_util(al, loc, 64, t1);
            else if (kind == 8) return ASRUtils::make_IntegerConstant_util(al, loc, 128, t1);
            else if (kind == 10) {
                // The size of the platform's storage of two real(10) parts.
                int64_t bytes = ASRUtils::get_type_byte_size(type);
                if (bytes > 0) {
                    return ASRUtils::make_IntegerConstant_util(al, loc, bytes * 8, t1);
                }
                return ASRUtils::make_IntegerConstant_util(al, loc, -1, t1);
            }
            else if (kind == 16) return ASRUtils::make_IntegerConstant_util(al, loc, 256, t1);
            else return ASRUtils::make_IntegerConstant_util(al, loc, -1, t1);
            
        } else { // Handles Integers, Reals, Logicals
            int64_t kind = ASRUtils::extract_kind_from_ttype_t(type); // FIX: Use 'type'
            // real(10) is not 10 bytes. Its storage is the platform long
            // double (16 bytes on Linux x86-64), the same size c_sizeof uses.
            if (kind == 10 && ASR::is_a<ASR::Real_t>(*type)) {
                int64_t bytes = ASRUtils::get_type_byte_size(type);
                if (bytes > 0) {
                    return ASRUtils::make_IntegerConstant_util(al, loc,
                        bytes * 8, t1);
                }
            }
            if (kind == 1) return ASRUtils::make_IntegerConstant_util(al, loc, 8, t1);
            else if (kind == 2) return ASRUtils::make_IntegerConstant_util(al, loc, 16, t1);
            else if (kind == 4) return ASRUtils::make_IntegerConstant_util(al, loc, 32, t1);
            else if (kind == 8) return ASRUtils::make_IntegerConstant_util(al, loc, 64, t1);
            else if (kind == 16) return ASRUtils::make_IntegerConstant_util(al, loc, 128, t1);
            else return ASRUtils::make_IntegerConstant_util(al, loc, -1, t1);
        }
    }

    // `storage_size` of a character whose length is not a compile-time
    // constant (deferred or assumed length) is its length in bits, which is
    // read from the string at run time. Every other `storage_size` has a
    // compile-time value, see eval_StorageSize.
    static inline ASR::expr_t* instantiate_StorageSize(Allocator &al,
            const Location &loc, SymbolTable* /*scope*/,
            Vec<ASR::ttype_t*>& /*arg_types*/, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/,
            int /*index_kind*/) {
        ASR::expr_t* arg = new_args[0].m_value;
        ASR::ttype_t* arg_elem = ASRUtils::extract_type(expr_type(arg));
        if (ASRUtils::is_class_type(arg_elem)) {
            // Polymorphic storage_size is lowered by the backend from the
            // runtime type info, like SameTypeAs and ExtendsTypeOf.
            return nullptr;
        }
        LCOMPILERS_ASSERT(is_character(*arg_elem));
        ASR::expr_t* len = EXPR(ASR::make_StringLen_t(al, loc,
            get_string_length_source(arg), return_type, nullptr));
        ASR::expr_t* bits_per_char = ASRUtils::make_IntegerConstant_util(al, loc,
            8, return_type, ASR::integerbozType::Decimal);
        return EXPR(ASR::make_IntegerBinOp_t(al, loc, len, ASR::binopType::Mul,
            bits_per_char, return_type, nullptr));
    }

}  // namespace StorageSize

namespace Scale {
    static ASR::expr_t *eval_Scale(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int64_t value_I = 0;
        if (!ASRUtils::extract_int64_from_constant(args[1], value_I)) {
            return nullptr;
        }
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
        if (kind == 16) {
            if (value_I < -32766 || value_I > 32766) {
                return nullptr;
            }
            int first_step = static_cast<int>(value_I / 2);
            int second_step = static_cast<int>(value_I) - first_step;
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_mul(_lfortran_f128_mul(
                ASRUtils::real_expr_get_r16(args[0]), ASRUtils::real16_pow2(first_step)),
                ASRUtils::real16_pow2(second_step)), arg_type);
        }
        // Kind 10 stores a pointer in m_r, not the numeric value.
        if (kind == 10) {
            if (value_I < std::numeric_limits<int>::min()
                    || value_I > std::numeric_limits<int>::max()) {
                return nullptr;
            }
            long double value_X = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            return ASRUtils::make_RealConstant_r10(al, loc,
                ldexpl(value_X, static_cast<int>(value_I)), arg_type);
        }
        double value_X = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
        int clamped_I = (value_I > 100000) ? 100000 : ((value_I < -100000) ? -100000 : static_cast<int>(value_I));
        ASRUtils::ASRBuilder b(al, loc);
        if (kind == 4) {
            float result = std::ldexp(static_cast<float>(value_X), clamped_I);
            return b.f_t(result, arg_type);
        }
        double result = std::ldexp(value_X, clamped_I);
        return b.f_t(result, arg_type);
    }

    static inline ASR::expr_t* instantiate_Scale(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        std::string scale_suffix = type_to_str_python_expr(arg_types[0], new_args[0].m_value);
        if (ASRUtils::extract_kind_from_ttype_t(arg_types[1]) != 4) {
            scale_suffix += "_" + type_to_str_python_expr(arg_types[1], new_args[1].m_value);
        }
        declare_basic_variables("_lcompilers_scale_" + scale_suffix);
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("i", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = scale(x, y)
        * r = x * 2**y
        */
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        if (kind == 4 || kind == 8) {
            ASR::expr_t *i32_arg = args[1];
            int i_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[1]);
            if (i_kind < 4) {
                i32_arg = b.i2i_t(args[1], int32);
            } else if (i_kind > 4) {
                ASR::expr_t *i_clamped = declare("i_clamped", int32, Local);
                body.push_back(al, b.If(b.Gt(args[1], b.i_t(100000, arg_types[1])), {
                    b.Assignment(i_clamped, b.i32(100000))
                }, {
                    b.If(b.Lt(args[1], b.i_t(-100000, arg_types[1])), {
                        b.Assignment(i_clamped, b.i32(-100000))
                    }, {
                        b.Assignment(i_clamped, b.i2i_t(args[1], int32))
                    })
                }));
                i32_arg = i_clamped;
            }
            std::string c_name = (kind == 4) ? "ldexpf" : "ldexp";
            SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
            Vec<ASR::expr_t*> args_1;
            args_1.reserve(al, 2);
            args_1.push_back(al, b.Variable(fn_symtab_1, "x", arg_types[0],
                ASR::intentType::In, nullptr, ASR::abiType::BindC, true));
            args_1.push_back(al, b.Variable(fn_symtab_1, "n", int32,
                ASR::intentType::In, nullptr, ASR::abiType::BindC, true));
            ASR::expr_t *return_var_1 = b.Variable(fn_symtab_1, c_name,
                return_type, ASRUtils::intent_return_var, nullptr, ASR::abiType::BindC, false);
            SetChar dep_1; dep_1.reserve(al, 1);
            Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 1);
            ASR::symbol_t *c_sym = make_ASR_Function_t(c_name, fn_symtab_1, dep_1, args_1,
                body_1, return_var_1, ASR::abiType::BindC, ASR::deftypeType::Interface,
                s2c(al, c_name));
            fn_symtab->add_symbol(c_name, c_sym);
            dep.push_back(al, s2c(al, c_name));
            Vec<ASR::expr_t*> call_args;
            call_args.reserve(al, 2);
            call_args.push_back(al, args[0]);
            call_args.push_back(al, i32_arg);
            body.push_back(al, b.Assignment(result, b.Call(c_sym, call_args, return_type)));
        } else {
            body.push_back(al, b.Assignment(result, b.Mul(args[0], b.Pow(b.f_t(2.0, return_type), b.i2r_t(args[1], return_type)))));
        }
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args, body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }
}  // namespace Scale

namespace Dprod {
    static ASR::expr_t *eval_Dprod(Allocator &al, const Location &loc,
            ASR::ttype_t* return_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        double value_X = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
        double value_Y = ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r;
        LCOMPILERS_ASSERT((ASRUtils::extract_kind_from_ttype_t(expr_type(args[0])) == 4 &&
            ASRUtils::extract_kind_from_ttype_t(expr_type(args[1])) == 4));
        double result = value_X * value_Y;
        ASRUtils::ASRBuilder b(al, loc);
        return b.f_t(result, return_type);
    }

    static inline ASR::expr_t* instantiate_Dprod(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_dprod_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        LCOMPILERS_ASSERT((ASRUtils::extract_kind_from_ttype_t(expr_type(args[0])) == 4 &&
            ASRUtils::extract_kind_from_ttype_t(expr_type(args[1])) == 4));
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = dprod(x, y)
        * r = x * y
        */
        body.push_back(al, b.Assignment(result, b.r2r_t(b.Mul(args[0],args[1]), real64)));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args, body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

}  // namespace Dprod

namespace SameTypeAs {

    // The overload of SAME_TYPE_AS the compiler uses itself, as for the
    // reallocation of a polymorphic variable in an assignment: whether the
    // dynamic types are the same including their kind type parameters,
    // which the intrinsic does not consider (16.9.183).
    static constexpr int64_t exact_dynamic_type = 1;

    static ASR::expr_t *eval_SameTypeAs(Allocator &al, const Location &loc,
            ASR::ttype_t* return_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::ttype_t *arg_type0 = ASRUtils::expr_type(args[0]);
        ASR::ttype_t *arg_type1 = ASRUtils::expr_type(args[1]);
        // If either argument is polymorphic (class(*) or class(T)),
        // we cannot evaluate at compile time
        if (ASRUtils::is_class_type(ASRUtils::extract_type(arg_type0)) ||
            ASRUtils::is_class_type(ASRUtils::extract_type(arg_type1))) {
            return nullptr;
        }
        // Both types are known at compile time, compare them
        ASRUtils::ASRBuilder b(al, loc);
        ASR::ttype_t *t0 = ASRUtils::extract_type(arg_type0);
        ASR::ttype_t *t1 = ASRUtils::extract_type(arg_type1);

        if (ASR::is_a<ASR::StructType_t>(*t0) && ASR::is_a<ASR::StructType_t>(*t1)) {
            ASR::symbol_t *sym0 = ASRUtils::symbol_get_past_external(
                ASRUtils::get_struct_sym_from_struct_expr(args[0]));
            ASR::symbol_t *sym1 = ASRUtils::symbol_get_past_external(
                ASRUtils::get_struct_sym_from_struct_expr(args[1]));
            if (sym0 && sym1 && ASR::is_a<ASR::Struct_t>(*sym0) && ASR::is_a<ASR::Struct_t>(*sym1)) {
                // Kind type parameters are not considered (16.9.183).
                return b.bool_t(ASRUtils::same_type_ignoring_kinds(
                    ASR::down_cast<ASR::Struct_t>(sym0),
                    ASR::down_cast<ASR::Struct_t>(sym1)), return_type);
            }
        }

        bool same = ASRUtils::types_equal(t0, t1, nullptr, nullptr);
        return b.bool_t(same, return_type);
    }

} // namespace SameTypeAs

namespace ExtendsTypeOf {

    static ASR::expr_t *eval_ExtendsTypeOf(Allocator &al, const Location &loc,
            ASR::ttype_t* return_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::ttype_t *arg_type0 = ASRUtils::expr_type(args[0]);
        ASR::ttype_t *arg_type1 = ASRUtils::expr_type(args[1]);
        // If either argument is polymorphic (class(*) or class(T)),
        // we cannot evaluate at compile time
        if (ASRUtils::is_class_type(ASRUtils::extract_type(arg_type0)) ||
            ASRUtils::is_class_type(ASRUtils::extract_type(arg_type1))) {
            return nullptr;
        }
        // Both types are known at compile time
        ASRUtils::ASRBuilder b(al, loc);
        ASR::ttype_t *t0 = ASRUtils::extract_type(arg_type0);
        ASR::ttype_t *t1 = ASRUtils::extract_type(arg_type1);

        if (ASR::is_a<ASR::StructType_t>(*t0) && ASR::is_a<ASR::StructType_t>(*t1)) {
            ASR::symbol_t *sym0 = ASRUtils::symbol_get_past_external(
                ASRUtils::get_struct_sym_from_struct_expr(args[0]));
            ASR::symbol_t *sym1 = ASRUtils::symbol_get_past_external(
                ASRUtils::get_struct_sym_from_struct_expr(args[1]));
            if (sym0 && sym1 &&
                ASR::is_a<ASR::Struct_t>(*sym0) && ASR::is_a<ASR::Struct_t>(*sym1)) {
                // Kind type parameters are not considered (16.9.80).
                return b.bool_t(ASRUtils::extends_type_ignoring_kinds(
                    ASR::down_cast<ASR::Struct_t>(sym0),
                    ASR::down_cast<ASR::Struct_t>(sym1)), return_type);
            }
        }

        if (ASRUtils::types_equal(t0, t1, nullptr, nullptr)) {
            return b.bool_t(true, return_type);
        }
        return b.bool_t(false, return_type);
    }

} // namespace ExtendsTypeOf

namespace Range {

    static ASR::expr_t *eval_Range(Allocator &al, const Location &loc,
            ASR::ttype_t */*return_type*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASRUtils::ASRBuilder b(al, loc);
        int64_t range_val = -1;
        ASR::ttype_t *arg_type = expr_type(args[0]);
        int32_t kind = extract_kind_from_ttype_t(arg_type);
        if ( is_integer(*arg_type) ) {
            switch ( kind ) {
                case 1: {
                    range_val = 2; break;
                } case 2: {
                    range_val = 4; break;
                } case 4: {
                    range_val = 9; break;
                } case 8: {
                    range_val = 18; break;
                } case 16: {
                    range_val = 38; break;
                } default: {
                    break;
                }
            }
        } else if ( is_real(*arg_type) || is_complex(*arg_type) ) {
            switch ( kind ) {
                case 4: {
                    range_val = 37; break;
                } case 8: {
                    range_val = 307; break;
                } case 10: {
                    range_val = 4931; break;
                } case 16: {
                    range_val = 4931; break;
                } default: {
                    break;
                }
            }
        }
        return b.i32(range_val);
    }

}  // namespace Range

namespace OutOfRange
{

    // out_of_range(x, mold[, round]) for a real(10) or real(16) constant `x`
    // (of kind `kind_x`) and a mold of kind `kind_mold`
    static bool extended_real_out_of_range(Vec<ASR::expr_t*>& args,
            int kind_x, int kind_mold) {
        ASR::RealConstant_t* x = ASR::down_cast<ASR::RealConstant_t>(args[0]);
        lf_float128 v = kind_x == 10
            ? _lfortran_f128_from_long_double(ASRUtils::real_constant_get_r10(x))
            : ASRUtils::real_constant_get_r16(x);
        if (is_integer(*expr_type(args[1]))) {
            if (!ASRUtils::real16_is_finite(v)) {
                return true;
            }
            bool round = ASR::down_cast<ASR::LogicalConstant_t>(args[2])->m_value;
            lf_float128 t = round ? ASRUtils::real16_round_half_away(v)
                : _lfortran_f128_signbit(v) ? _lfortran_f128_ceiling(v) : _lfortran_f128_floor(v);
            if (kind_mold == 16) {
                lf_float128 p127 = ASRUtils::real16_pow2(127);
                return _lfortran_f128_cmp(t, _lfortran_f128_neg(p127)) < 0 || _lfortran_f128_cmp(t, p127) >= 0;
            }
            int64_t i;
            return !ASRUtils::real16_integral_to_int64(t, i)
                || !ASRUtils::int64_fits_integer_kind(i, kind_mold);
        }
        // A real mold: a finite `x` whose magnitude exceeds huge(mold)
        if (!ASRUtils::real16_is_finite(v) || kind_mold == 16
                || (kind_mold == 10 && kind_x == 10)) {
            return false;
        }
        lf_float128 huge = kind_mold == 4
            ? _lfortran_f128_from_double(std::numeric_limits<float>::max())
            : kind_mold == 8 ? _lfortran_f128_from_double(std::numeric_limits<double>::max())
            : _lfortran_f128_from_long_double(std::numeric_limits<long double>::max());
        return _lfortran_f128_cmp(_lfortran_f128_abs(v), huge) > 0;
    }

    static ASR::expr_t* eval_OutOfRange(Allocator& al, const Location& loc,
        ASR::ttype_t* return_type, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/){
        ASRUtils::ASRBuilder b(al, loc);
        int64_t max_val_int = 0;
        int64_t min_val_int = 0;

        ASR::ttype_t* arg_type_1 = expr_type(args[0]);
        ASR::ttype_t* arg_type_2 = expr_type(args[1]);
        int32_t kind_2 = extract_kind_from_ttype_t(arg_type_2);
        int32_t kind_1 = extract_kind_from_ttype_t(arg_type_1);
        if (is_real(*arg_type_1) && (kind_1 == 10 || kind_1 == 16)) {
            // Decided exactly in binary128, which holds every real(10) value,
            // not through double
            return b.bool_t(extended_real_out_of_range(args, kind_1, kind_2),
                return_type);
        }
        switch (kind_2) {
            case 1:
                max_val_int = std::numeric_limits<int8_t>::max();
                min_val_int = std::numeric_limits<int8_t>::min();
                break;
            case 2:
                max_val_int = std::numeric_limits<int16_t>::max();
                min_val_int = std::numeric_limits<int16_t>::min();
                break;
            case 4:
                max_val_int = std::numeric_limits<int32_t>::max();
                min_val_int = std::numeric_limits<int32_t>::min();
                break;
            case 8:
                max_val_int = std::numeric_limits<int64_t>::max();
                min_val_int = std::numeric_limits<int64_t>::min();
                break;
        }
        if (is_integer(*arg_type_1)) {
            if (is_real(*arg_type_2)) {
                // Every integer(1/2/4/8/16) value fits within real(4/8/10/16).
                return b.bool_t(0, return_type);
            }
            if (kind_1 == 16 || kind_2 == 16) {
                if (kind_2 == 16) {
                    return b.bool_t(0, return_type);
                }
                lf_int128 v128 = ASRUtils::extract_int128_value(args[0]);
                bool oor = lf_i128_cmp(v128, lf_i128_from_i64(max_val_int)) > 0
                    || lf_i128_cmp(v128, lf_i128_from_i64(min_val_int)) < 0;
                return b.bool_t(oor, return_type);
            }
            int64_t value = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            if (value > max_val_int || value < min_val_int) {
                return b.bool_t(1, return_type);
            }
        } else if (is_real(*arg_type_1)) {
            double value = ASRUtils::real_constant_get_double(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            if (is_integer(*arg_type_2)) {
                if (!std::isfinite(value)) {
                    return b.bool_t(1, return_type);
                }
                bool round = ASR::down_cast<ASR::LogicalConstant_t>(args[2])->m_value;
                double int_value = round ? std::round(value) : std::trunc(value);
                double limit = std::ldexp(1.0, kind_2 * 8 - 1);
                bool oor = int_value < -limit || int_value >= limit;
                return b.bool_t(oor, return_type);
            } else if (is_real(*arg_type_2)) {
                if (!std::isfinite(value) || kind_1 <= kind_2) {
                    return b.bool_t(0, return_type);
                }
                double max_f32 = static_cast<double>(std::numeric_limits<float>::max());
                if (value > max_f32 || value < -max_f32) {
                    return b.bool_t(1, return_type);
                }
            }
        }

        return b.bool_t(0, return_type);
    }

    static inline ASR::expr_t* instantiate_OutOfRange(Allocator& al, const Location& loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t* return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {

        declare_basic_variables("_lcompilers_out_of_range_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));

        fill_func_arg("value", arg_types[0]);
        fill_func_arg("mold", arg_types[1]);
        fill_func_arg("round", arg_types[2]);

        auto result = declare(fn_name, return_type, ReturnVar);

        int kind1 = extract_kind_from_ttype_t(arg_types[0]);
        int kind2 = extract_kind_from_ttype_t(arg_types[1]);

        if (is_integer(*arg_types[1])) {
            if (is_integer(*arg_types[0])) {
                if (kind1 <= kind2) {
                    body.push_back(al, b.Assignment(result, b.bool_t(false, return_type)));
                } else {
                    ASR::expr_t* max_val = nullptr;
                    ASR::expr_t* min_val = nullptr;
                    if (kind2 == 1) {
                        max_val = b.i64(std::numeric_limits<int8_t>::max());
                        min_val = b.i64(std::numeric_limits<int8_t>::min());
                    } else if (kind2 == 2) {
                        max_val = b.i64(std::numeric_limits<int16_t>::max());
                        min_val = b.i64(std::numeric_limits<int16_t>::min());
                    } else if (kind2 == 4) {
                        max_val = b.i64(std::numeric_limits<int32_t>::max());
                        min_val = b.i64(std::numeric_limits<int32_t>::min());
                    } else if (kind2 == 8) {
                        max_val = b.i64(std::numeric_limits<int64_t>::max());
                        min_val = b.i64(std::numeric_limits<int64_t>::min());
                    }
                    if (kind1 == 16) {
                        ASR::ttype_t* i128_t = b.int_type(16);
                        ASR::expr_t* max_v128 = b.i2i_t(max_val, i128_t);
                        ASR::expr_t* min_v128 = b.i2i_t(min_val, i128_t);
                        body.push_back(al,
                            b.If(b.Or(b.Gt(args[0], max_v128), b.Lt(args[0], min_v128)),
                            { b.Assignment(result, b.bool_t(true, return_type)) },
                            { b.Assignment(result, b.bool_t(false, return_type)) }));
                    } else {
                        ASR::expr_t* value = kind1 == 8 ? args[0] : b.i2i_t(args[0], int64);
                        body.push_back(al,
                            b.If(b.Or(b.Gt(value, max_val), b.Lt(value, min_val)),
                            { b.Assignment(result, b.bool_t(true, return_type)) },
                            { b.Assignment(result, b.bool_t(false, return_type)) }));
                    }
                }
            } else {
                // Real X with Integer MOLD:
                // Use ordered in-range checks so NaN and +-Inf evaluate to
                // false (and therefore out_of_range returns true).
                auto emit_in_range = [&](ASR::expr_t* in_range_cond) {
                    return b.If(in_range_cond,
                        { b.Assignment(result, b.bool_t(false, return_type)) },
                        { b.Assignment(result, b.bool_t(true, return_type)) });
                };
                ASR::ttype_t* real_bound_type = arg_types[0];
                int prec = (kind1 == 4) ? 24 : (kind1 == 8) ? 53 : (kind1 == 10) ? 64 : 113;
                int int_bits = kind2 * 8;
                if (int_bits > prec) {
                    // Every real(kind1) value near +-2^(int_bits-1) is already
                    // an exact integer, so truncation and rounding agree.
                    double lim = std::ldexp(1.0, int_bits - 1);
                    ASR::expr_t* lo = b.f_t(-lim, real_bound_type);
                    ASR::expr_t* hi = b.f_t(lim, real_bound_type);
                    body.push_back(al, emit_in_range(
                        b.And(b.GtE(args[0], lo), b.Lt(args[0], hi))));
                } else if (int_bits == prec) {
                    // real(10) (64-bit significand) with integer(8):
                    // -2^63 is the last representable value below 0 (next is -2^63 - 1),
                    // while 2^63 - 0.5 is exact and truncates in-range / rounds out-of-range.
                    double lim = std::ldexp(1.0, 63);
                    ASR::expr_t* lo = b.f_t(-lim, real_bound_type);
                    ASR::expr_t* hi_trunc = b.f_t(lim, real_bound_type);
                    lf_float128 hi_round_128 = _lfortran_f128_sub(
                        ASRUtils::real16_pow2(63), _lfortran_f128_from_double(0.5));
                    ASR::expr_t* hi_round = ASRUtils::make_RealConstant_r10(
                        al, loc, _lfortran_f128_to_long_double(hi_round_128), real_bound_type);
                    body.push_back(al, b.If(args[2],
                        { emit_in_range(b.And(b.GtE(args[0], lo), b.Lt(args[0], hi_round))) },
                        { emit_in_range(b.And(b.GtE(args[0], lo), b.Lt(args[0], hi_trunc))) }));
                } else {
                    // int_bits < prec: all four open-interval bounds
                    // (-(2^(N-1)+1), 2^(N-1)) for trunc and
                    // (-(2^(N-1)+0.5), 2^(N-1)-0.5) for round are exact.
                    ASR::expr_t* lo_trunc = nullptr;
                    ASR::expr_t* hi_trunc = nullptr;
                    ASR::expr_t* lo_round = nullptr;
                    ASR::expr_t* hi_round = nullptr;
                    if (int_bits <= 32) {
                        double lim = std::ldexp(1.0, int_bits - 1);
                        lo_trunc = b.f_t(-(lim + 1.0), real_bound_type);
                        hi_trunc = b.f_t(lim, real_bound_type);
                        lo_round = b.f_t(-(lim + 0.5), real_bound_type);
                        hi_round = b.f_t(lim - 0.5, real_bound_type);
                    } else {
                        // int_bits == 64 with real(16)
                        lf_float128 lim = ASRUtils::real16_pow2(63);
                        lf_float128 one = _lfortran_f128_from_double(1.0);
                        lf_float128 half = _lfortran_f128_from_double(0.5);
                        lo_trunc = ASRUtils::make_RealConstant_r16(al, loc,
                            _lfortran_f128_neg(_lfortran_f128_add(lim, one)), real_bound_type);
                        hi_trunc = ASRUtils::make_RealConstant_r16(al, loc,
                            lim, real_bound_type);
                        lo_round = ASRUtils::make_RealConstant_r16(al, loc,
                            _lfortran_f128_neg(_lfortran_f128_add(lim, half)), real_bound_type);
                        hi_round = ASRUtils::make_RealConstant_r16(al, loc,
                            _lfortran_f128_sub(lim, half), real_bound_type);
                    }
                    body.push_back(al, b.If(args[2],
                        { emit_in_range(b.And(b.Gt(args[0], lo_round), b.Lt(args[0], hi_round))) },
                        { emit_in_range(b.And(b.Gt(args[0], lo_trunc), b.Lt(args[0], hi_trunc))) }));
                }
            }
        } else if (is_real(*arg_types[1])) {
            if (is_integer(*arg_types[0]) || kind1 <= kind2) {
                // Every integer fits in any real, and every real(kind1)
                // (including +-Inf and NaN) fits in real(kind2) when kind1 <= kind2.
                body.push_back(al, b.Assignment(result, b.bool_t(false, return_type)));
            } else {
                // Real X with narrower Real MOLD: out of range iff X is finite
                // and |X| > huge(mold). NaN and +-Inf return .false.
                ASR::ttype_t* x_type = arg_types[0];
                ASR::expr_t* huge_mold = nullptr;
                ASR::expr_t* neg_huge_mold = nullptr;
                if (kind2 == 4) {
                    double m = static_cast<double>(std::numeric_limits<float>::max());
                    huge_mold = b.f_t(m, x_type);
                    neg_huge_mold = b.f_t(-m, x_type);
                } else if (kind2 == 8) {
                    double m = std::numeric_limits<double>::max();
                    huge_mold = b.f_t(m, x_type);
                    neg_huge_mold = b.f_t(-m, x_type);
                } else if (kind2 == 10) {
                    lf_float128 m = _lfortran_f128_from_long_double(
                        std::numeric_limits<long double>::max());
                    huge_mold = ASRUtils::make_RealConstant_r16(al, loc, m, x_type);
                    neg_huge_mold = ASRUtils::make_RealConstant_r16(
                        al, loc, _lfortran_f128_neg(m), x_type);
                }
                ASR::expr_t* huge_x = nullptr;
                ASR::expr_t* neg_huge_x = nullptr;
                if (kind1 == 8) {
                    double hx = std::numeric_limits<double>::max();
                    huge_x = b.f64(hx);
                    neg_huge_x = b.f64(-hx);
                } else if (kind1 == 10) {
                    long double hx = std::numeric_limits<long double>::max();
                    huge_x = ASRUtils::make_RealConstant_r10(al, loc, hx, x_type);
                    neg_huge_x = ASRUtils::make_RealConstant_r10(al, loc, -hx, x_type);
                } else if (kind1 == 16) {
                    lf_float128 hx = _lfortran_float128_from_str(
                        "1.18973149535723176508575932662800702e4932");
                    huge_x = ASRUtils::make_RealConstant_r16(al, loc, hx, x_type);
                    neg_huge_x = ASRUtils::make_RealConstant_r16(
                        al, loc, _lfortran_f128_neg(hx), x_type);
                }
                ASR::expr_t* oor_cond = b.Or(
                    b.And(b.Gt(args[0], huge_mold), b.LtE(args[0], huge_x)),
                    b.And(b.Lt(args[0], neg_huge_mold), b.GtE(args[0], neg_huge_x)));
                body.push_back(al, b.If(oor_cond,
                    { b.Assignment(result, b.bool_t(true, return_type)) },
                    { b.Assignment(result, b.bool_t(false, return_type)) }));
            }
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.Call(new_symbol, new_args, return_type);
    }


}  // namespace OutOfRange

namespace CompilerVersion {

    // Defined in intrinsic_function.cpp: the version changes with every
    // commit, and expanding it in this widely included header would change
    // every including file and defeat compiler caches.
    std::string version_string();

    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args == 0,
            "compiler_version() takes no argument",
            x.base.base.loc, diagnostics);
    }

    static ASR::expr_t *eval_CompilerVersion(Allocator &al, const Location &loc,
            ASR::ttype_t */*t1*/, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        ASRUtils::ASRBuilder b(al, loc);
        std::string version = version_string();
        return b.StringConstant(version, character(version.length()));
    }

    static inline ASR::asr_t* create_CompilerVersion(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        // The version is known at compile time, so the result has its
        // length, as the value does, and can initialize a named constant.
        // The evaluation cannot fail; an error diag already holds is from
        // other code.
        ASR::expr_t *m_value = eval_CompilerVersion(al, loc, nullptr, args, diag);
        ASR::ttype_t *return_type = ASRUtils::duplicate_type(al,
            ASRUtils::expr_type(m_value));
        return ASR::make_IntrinsicElementalFunction_t(al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::CompilerVersion),
                nullptr, 0, 0, return_type, m_value);
    }
} // namespace CompilerVersion

namespace CompilerOptions {

    static inline ASR::asr_t* create_CompilerOptions(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (args.size() != 0) {
            diag.semantic_error_label("compiler_options() takes no arguments", {loc}, "");
            return nullptr;
        }
        // Create CompilerOptions ASR node with the current compiler options string
        char* c_str = s2c(al, lcompilers_commandline_options);
        size_t str_len = lcompilers_commandline_options.length();
        // Create a string type with the actual length of the compiler options string
        ASR::expr_t* len_expr = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc,
            str_len, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), ASR::Decimal));
        ASR::ttype_t *return_type = ASRUtils::TYPE(ASR::make_String_t(al, loc, 
            1, len_expr, ASR::ExpressionLength, ASR::DescriptorString));
        return ASR::make_CompilerOptions_t(al, loc, c_str, return_type);
    }
} // namespace CompilerOptions

namespace CommandArgumentCount {

    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args == 0,
            "command_argument_count() takes no argument",
            x.base.base.loc, diagnostics);
    }

    static inline ASR::asr_t* create_CommandArgumentCount(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& diag) {
        ASR::ttype_t *return_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        ASR::expr_t *m_value = nullptr;
        return_type = ASRUtils::extract_type(return_type);
        m_value = nullptr;
        if (diag.has_error()) {
            return nullptr;
        }
        return ASR::make_IntrinsicElementalFunction_t(al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::CommandArgumentCount),
                nullptr, 0, 0, return_type, m_value);
    }

    static inline ASR::expr_t* instantiate_CommandArgumentCount(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/){
        std::string c_func_name;
        c_func_name = "_lfortran_command_argument_count";
        std::string new_name = "_lcompilers_command_argument_count_";

        declare_basic_variables(new_name);
        if (scope->get_symbol(new_name)) {
            ASR::symbol_t *s = scope->get_symbol(new_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, expr_type(f->m_return_var));
        }
        auto result = declare(new_name, return_type, ReturnVar);
        {
            ASR::symbol_t *s = b.create_c_func(c_func_name, fn_symtab, return_type, 0, arg_types);
            fn_symtab->add_symbol(c_func_name, s);
            dep.push_back(al, s2c(al, c_func_name));
            body.push_back(al, b.Assignment(result, b.Call(s, args, return_type)));
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.Call(new_symbol, new_args, return_type);
    }
} // namespace CommandArgumentCount

namespace Rand {

    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args <= 1,
            "rand() takes at most 1 argument",
            x.base.base.loc, diagnostics);
    }

    static inline ASR::asr_t* create_Rand(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        diag.semantic_warning_label(
                "`rand` is an LFortran extension", { loc }, "Use `random_number` instead");
        ASR::ttype_t *return_type = ASRUtils::TYPE(ASR::make_Real_t(al, loc, 4));
        int overload_id = 0;
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1);
        if (args.n > 0 && args[0] != nullptr) {
            overload_id = 1;
            m_args.push_back(al, args[0]);
        }
        return_type = ASRUtils::extract_type(return_type);
        if (diag.has_error()) {
            return nullptr;
        }
        return ASR::make_IntrinsicElementalFunction_t(al, loc,
                static_cast<int64_t>(IntrinsicElementalFunctions::Rand),
                m_args.p, m_args.n, overload_id, return_type, nullptr);
    }

    static inline ASR::expr_t* instantiate_Rand(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id, int /*index_kind*/) {
        std::string c_func_name = "_lfortran_sp_rand_num";
        std::string new_name = "_lcompilers_rand_" + std::to_string(overload_id) + "_";

        declare_basic_variables(new_name);
        if (scope->get_symbol(new_name)) {
            ASR::symbol_t *s = scope->get_symbol(new_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, expr_type(f->m_return_var));
        }
        auto result = declare(new_name, return_type, ReturnVar);

        if (overload_id == 1) {
            fill_func_arg("flag", arg_types[0]);

            std::string c_seed_name = "_lfortran_init_random_seed";
            SymbolTable *seed_symtab = al.make_new<SymbolTable>(fn_symtab);
            Vec<ASR::expr_t*> seed_args; seed_args.reserve(al, 1);
            ASR::expr_t *seed_arg = b.Variable(seed_symtab, "n", arg_types[0],
                ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
            seed_args.push_back(al, seed_arg);
            ASR::expr_t *seed_ret = b.Variable(seed_symtab, c_seed_name, arg_types[0],
                ASRUtils::intent_return_var, nullptr, ASR::abiType::BindC, false);
            SetChar seed_dep; seed_dep.reserve(al, 1);
            Vec<ASR::stmt_t*> seed_body; seed_body.reserve(al, 1);
            ASR::symbol_t *seed_sym = make_ASR_Function_t(c_seed_name, seed_symtab,
                seed_dep, seed_args, seed_body, seed_ret,
                ASR::abiType::BindC, ASR::deftypeType::Interface, s2c(al, c_seed_name));
            fn_symtab->add_symbol(c_seed_name, seed_sym);
            dep.push_back(al, s2c(al, c_seed_name));

            Vec<ASR::expr_t*> seed_call_args; seed_call_args.reserve(al, 1);
            seed_call_args.push_back(al, args[0]);
            ASR::expr_t *discard = declare("_lcompilers_rand_seed_result", arg_types[0], Local);
            // As in GFortran, `rand(0)` returns the next number of the
            // sequence; any other flag starts a new sequence.
            body.push_back(al, b.If(b.NotEq(args[0], b.i_t(0, arg_types[0])), {
                b.Assignment(discard, b.Call(seed_sym, seed_call_args, arg_types[0]))
            }, {}));
        }

        {
            Vec<ASR::ttype_t*> rand_arg_types; rand_arg_types.reserve(al, 0);
            ASR::symbol_t *s = b.create_c_func(c_func_name, fn_symtab, return_type, 0, rand_arg_types);
            fn_symtab->add_symbol(c_func_name, s);
            dep.push_back(al, s2c(al, c_func_name));
            Vec<ASR::expr_t*> call_args; call_args.reserve(al, 0);
            body.push_back(al, b.Assignment(result, b.Call(s, call_args, return_type)));
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.Call(new_symbol, new_args, return_type);
    }
} // namespace Rand

// Whether `expr` is a scalar of type ISO_FORTRAN_ENV's TEAM_TYPE. Every
// intrinsic that accepts a TEAM_TYPE argument requires it to be a scalar.
static inline bool is_scalar_intrinsic_team_expr(ASR::expr_t *expr) {
    ASR::ttype_t *type = ASRUtils::expr_type(expr);
    if (ASRUtils::is_array(type) || !ASRUtils::is_struct(*type)) {
        return false;
    }
    ASR::symbol_t *team_sym = ASRUtils::symbol_get_past_external(
        ASRUtils::get_struct_sym_from_struct_expr(expr));
    if (team_sym == nullptr || !ASR::is_a<ASR::Struct_t>(*team_sym)) {
        return false;
    }
    ASR::Struct_t *struct_sym = ASR::down_cast<ASR::Struct_t>(team_sym);
    SymbolTable *parent_scope = struct_sym->m_symtab->parent;
    if (parent_scope == nullptr || parent_scope->asr_owner == nullptr
            || !ASR::is_a<ASR::symbol_t>(*parent_scope->asr_owner)) {
        return false;
    }
    ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(parent_scope->asr_owner);
    return ASR::is_a<ASR::Module_t>(*owner)
        && std::string(ASR::down_cast<ASR::Module_t>(owner)->m_name)
            == "lfortran_intrinsic_iso_fortran_env"
        && std::string(struct_sym->m_name) == "team_type";
}

namespace ThisImage {

    // Overloads (the overload id is the number of arguments):
    // 0 = this_image(), 1 = this_image(team),
    // 2 = this_image(coarray, dim), 3 = this_image(coarray, dim, team).
    // this_image(coarray [, team]) is the ThisImageCoarray array function.
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args <= 3,
            "this_image() takes at most three arguments",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_overload_id == static_cast<int64_t>(x.n_args),
            "this_image() overload must match its number of arguments",
            x.base.base.loc, diagnostics);
        if (x.n_args == 1) {
            ASRUtils::require_impl(is_scalar_intrinsic_team_expr(x.m_args[0]),
                "The argument of this_image() must be a scalar of type team_type",
                x.base.base.loc, diagnostics);
        }
        if (x.n_args >= 2) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[1]))
                              && !ASRUtils::is_array(ASRUtils::expr_type(x.m_args[1])),
                "The dim argument of this_image() must be a scalar integer",
                x.base.base.loc, diagnostics);
        }
        if (x.n_args == 3) {
            ASRUtils::require_impl(is_scalar_intrinsic_team_expr(x.m_args[2]),
                "The team argument of this_image() must be a scalar of type team_type",
                x.base.base.loc, diagnostics);
        }
    }

    static ASR::expr_t *eval_ThisImage(Allocator &/*al*/, const Location &/*loc*/,
            ASR::ttype_t */*t1*/, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        // Return nullptr so that the value is not constant-folded.
        // For coarray builds, the coarray pass replaces this with a PRIF runtime call.
        // For non-coarray builds, the LLVM backend emits the constant 1.
        return nullptr;
    }

    static inline int64_t coarray_corank(ASR::expr_t *e) {
        if (ASR::is_a<ASR::Var_t>(*e)) {
            return ASRUtils::symbol_corank(ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(e)->m_v));
        }
        if (ASR::is_a<ASR::StructInstanceMember_t>(*e)) {
            return ASRUtils::symbol_corank(ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_m));
        }
        return ASRUtils::expr_corank(e);
    }

    static inline ASR::asr_t* create_ThisImage(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::ttype_t *return_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        return_type = ASRUtils::extract_type(return_type);
        // Arguments come as (COARRAY, DIM, TEAM). A first argument of type
        // team_type is the TEAM, and so is a second one: this_image(coarray, team)
        ASR::expr_t *a0 = args.size() > 0 ? args[0] : nullptr;
        ASR::expr_t *a1 = args.size() > 1 ? args[1] : nullptr;
        ASR::expr_t *a2 = args.size() > 2 ? args[2] : nullptr;
        ASR::expr_t *coarray = nullptr, *dim = nullptr, *team = nullptr;
        if (a0 != nullptr && is_scalar_intrinsic_team_expr(a0)) {
            if (a1 != nullptr || a2 != nullptr) {
                append_error(diag, "`this_image` with a `team` as its first "
                    "positional argument takes no other argument", loc);
                return nullptr;
            }
            team = a0;
        } else {
            coarray = a0;
            if (a1 != nullptr && is_scalar_intrinsic_team_expr(a1)) {
                if (a2 != nullptr) {
                    append_error(diag, "`this_image` has two `team` arguments", loc);
                    return nullptr;
                }
                team = a1;
            } else {
                dim = a1;
                team = a2;
            }
        }
        if (coarray == nullptr && dim != nullptr) {
            append_error(diag, "The `dim` argument of `this_image` requires "
                "the `coarray` argument", loc);
            return nullptr;
        }
        if (team != nullptr && !is_scalar_intrinsic_team_expr(team)) {
            append_error(diag, "The `team` argument of `this_image` "
                "must be a scalar of type team_type", loc);
            return nullptr;
        }
        int64_t corank = 0;
        if (coarray != nullptr) {
            corank = coarray_corank(coarray);
            if (corank <= 0) {
                append_error(diag, "The first argument of `this_image` must be "
                    "a coarray or a scalar of type team_type", loc);
                return nullptr;
            }
            if (dim != nullptr) {
                if (!ASRUtils::is_integer(*ASRUtils::expr_type(dim))
                        || ASRUtils::is_array(ASRUtils::expr_type(dim))) {
                    append_error(diag, "The `dim` argument of `this_image` "
                        "must be a scalar integer", loc);
                    return nullptr;
                }
                ASR::expr_t *dim_value = ASRUtils::expr_value(dim);
                int64_t dim_const = 0;
                if (dim_value && ASRUtils::is_value_constant(dim_value)
                        && ASRUtils::extract_value(dim_value, dim_const)
                        && (dim_const < 1 || dim_const > corank)) {
                    append_error(diag, "The `dim` argument of `this_image` must be "
                        "between 1 and the corank of `coarray` ("
                        + std::to_string(corank) + ")", loc);
                    return nullptr;
                }
            }
        }
        if (coarray != nullptr && dim == nullptr) {
            ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            Vec<ASR::expr_t*> arr_args;
            arr_args.reserve(al, 2);
            arr_args.push_back(al, coarray);
            if (team != nullptr) {
                arr_args.push_back(al, team);
            }
            ASR::dimension_t d; d.loc = loc;
            d.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1, int_type));
            d.m_length = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, corank, int_type));
            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            dims.push_back(al, d);
            ASR::ttype_t *arr_type = ASRUtils::make_Array_t_util(al, loc, return_type, dims.p, dims.n);
            return ASRUtils::make_ThisImageCoarray_t_util(al, loc, arr_args.p, arr_args.size(), arr_type);
        }
        ASR::expr_t *m_value = eval_ThisImage(al, loc, return_type, args, diag);
        if (diag.has_error()) {
            return nullptr;
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 3);
        if (coarray != nullptr) {
            m_args.push_back(al, coarray);
            m_args.push_back(al, dim);
        }
        if (team != nullptr) {
            m_args.push_back(al, team);
        }
        return ASR::make_IntrinsicElementalFunction_t(al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::ThisImage),
                m_args.p, m_args.n, m_args.n, return_type, m_value);
    }

} // namespace ThisImage

namespace LCoBound {
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args >= 1 && x.n_args <= 3, "lcobound() takes 1 to 3 arguments", x.base.base.loc, diagnostics);
    }
    static ASR::expr_t *eval_LCoBound(Allocator &/*al*/, const Location &/*loc*/, ASR::ttype_t */*t1*/, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        return nullptr;
    }
    static inline ASR::asr_t* create_LCoBound(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        ASR::expr_t *dim = nullptr;
        ASR::expr_t *kind = nullptr;
        if (args.size() >= 2) dim = args[1];
        if (args.size() == 3) kind = args[2];
        int64_t kind_const = 4; // Default integer kind
        if (kind) {
            ASR::expr_t* kind_value = ASRUtils::expr_value(kind);
            if( kind_value && ASRUtils::is_value_constant(kind_value) ) {
                if (!ASRUtils::extract_value(kind_value, kind_const)) {
                    LCOMPILERS_ASSERT(false);
                }
            }
        }
        ASR::ttype_t *return_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind_const));
        if (!dim) {
            int64_t n_dims = 0;
            if (ASR::is_a<ASR::Var_t>(*args[0])) {
                ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(args[0])->m_v);
                n_dims = ASRUtils::symbol_corank(sym);
            } else if (ASR::is_a<ASR::StructInstanceMember_t>(*args[0])) {
                ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::StructInstanceMember_t>(args[0])->m_m);
                n_dims = ASRUtils::symbol_corank(sym);
            }
            Vec<ASR::expr_t*> arr_args;
            arr_args.reserve(al, n_dims);
            ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            for (int i = 1; i <= n_dims; i++) {
                ASR::expr_t* dim_ = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, i, int_type));
                Vec<ASR::expr_t*> elem_args;
                elem_args.reserve(al, 2);
                elem_args.push_back(al, args[0]);
                elem_args.push_back(al, dim_);
                arr_args.push_back(al, ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(
                    al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::LCoBound),
                    elem_args.p, elem_args.n, 0, return_type, nullptr)));
            }
            return ASRUtils::make_ArrayConstructor_t_util(al, loc, arr_args.p,
                arr_args.size(), return_type, ASR::arraystorageType::ColMajor);
        }

        Vec<ASR::expr_t*> final_args;
        final_args.reserve(al, 2);
        final_args.push_back(al, args[0]);
        if (dim) {
            final_args.push_back(al, dim);
        }

        return ASR::make_IntrinsicElementalFunction_t(al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::LCoBound), final_args.p, final_args.n, 0, return_type, nullptr);
    }
}

namespace UCoBound {
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args >= 1 && x.n_args <= 3, "ucobound() takes 1 to 3 arguments", x.base.base.loc, diagnostics);
    }
    static ASR::expr_t *eval_UCoBound(Allocator &/*al*/, const Location &/*loc*/, ASR::ttype_t */*t1*/, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        return nullptr;
    }
    static inline ASR::asr_t* create_UCoBound(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        ASR::expr_t *dim = nullptr;
        ASR::expr_t *kind = nullptr;
        if (args.size() >= 2) dim = args[1];
        if (args.size() == 3) kind = args[2];
        int64_t kind_const = 4; // Default integer kind
        if (kind) {
            ASR::expr_t* kind_value = ASRUtils::expr_value(kind);
            if( kind_value && ASRUtils::is_value_constant(kind_value) ) {
                if (!ASRUtils::extract_value(kind_value, kind_const)) {
                    LCOMPILERS_ASSERT(false);
                }
            }
        }
        ASR::ttype_t *return_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind_const));
        if (!dim) {
            int64_t n_dims = 0;
            if (ASR::is_a<ASR::Var_t>(*args[0])) {
                ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(args[0])->m_v);
                n_dims = ASRUtils::symbol_corank(sym);
            } else if (ASR::is_a<ASR::StructInstanceMember_t>(*args[0])) {
                ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::StructInstanceMember_t>(args[0])->m_m);
                n_dims = ASRUtils::symbol_corank(sym);
            }
            Vec<ASR::expr_t*> arr_args;
            arr_args.reserve(al, n_dims);
            ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            for (int i = 1; i <= n_dims; i++) {
                ASR::expr_t* dim_ = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, i, int_type));
                Vec<ASR::expr_t*> elem_args;
                elem_args.reserve(al, 2);
                elem_args.push_back(al, args[0]);
                elem_args.push_back(al, dim_);
                arr_args.push_back(al, ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(
                    al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::UCoBound),
                    elem_args.p, elem_args.n, 0, return_type, nullptr)));
            }
            return ASRUtils::make_ArrayConstructor_t_util(al, loc, arr_args.p,
                arr_args.size(), return_type, ASR::arraystorageType::ColMajor);
        }

        Vec<ASR::expr_t*> final_args;
        final_args.reserve(al, 2);
        final_args.push_back(al, args[0]);
        if (dim) {
            final_args.push_back(al, dim);
        }

        return ASR::make_IntrinsicElementalFunction_t(al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::UCoBound), final_args.p, final_args.n, 0, return_type, nullptr);
    }
}
namespace NumImages {

    // Overloads: 0 = num_images(), 1 = num_images(team),
    // 2 = num_images(team_number)
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args <= 1,
            "num_images() takes at most one argument",
            x.base.base.loc, diagnostics);
        if (x.n_args == 0) {
            ASRUtils::require_impl(x.m_overload_id == 0,
                "num_images() without an argument must be overload 0",
                x.base.base.loc, diagnostics);
        } else if (x.m_overload_id == 1) {
            ASRUtils::require_impl(is_scalar_intrinsic_team_expr(x.m_args[0]),
                "The team argument of num_images() must be a scalar of type team_type",
                x.base.base.loc, diagnostics);
        } else {
            ASRUtils::require_impl(x.m_overload_id == 2
                    && ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0]))
                    && !ASRUtils::is_array(ASRUtils::expr_type(x.m_args[0])),
                "The team_number argument of num_images() must be an integer scalar",
                x.base.base.loc, diagnostics);
        }
    }

    static ASR::expr_t *eval_NumImages(Allocator &/*al*/, const Location &/*loc*/,
            ASR::ttype_t */*t1*/, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        // Return nullptr so that the value is not constant-folded.
        // For coarray builds, the coarray pass replaces this with a PRIF runtime call.
        // For non-coarray builds, the LLVM backend emits the constant 1.
        return nullptr;
    }

    static inline ASR::asr_t* create_NumImages(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::ttype_t *return_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        ASR::expr_t *m_value = nullptr;
        return_type = ASRUtils::extract_type(return_type);
        // Arguments come as (TEAM, TEAM_NUMBER); a lone positional argument
        // is in the TEAM slot, so its type tells the form
        ASR::expr_t *arg = nullptr;
        int64_t overload_id = 0;
        for (size_t i = 0; i < args.size(); i++) {
            if (args[i] == nullptr) continue;
            if (arg != nullptr) {
                append_error(diag, "`num_images` accepts either a `team` or "
                    "a `team_number` argument, not both", loc);
                return nullptr;
            }
            arg = args[i];
            ASR::ttype_t *arg_type = ASRUtils::expr_type(arg);
            if (i == 0 && is_scalar_intrinsic_team_expr(arg)) {
                overload_id = 1;
            } else if (ASRUtils::is_integer(*arg_type) && !ASRUtils::is_array(arg_type)) {
                overload_id = 2;
            } else if (i == 0) {
                append_error(diag, "The argument of `num_images` must be a "
                    "scalar of type team_type or an integer scalar", loc);
                return nullptr;
            } else {
                append_error(diag, "The `team_number` argument of "
                    "`num_images` must be an integer scalar", loc);
                return nullptr;
            }
        }
        m_value = eval_NumImages(al, loc, return_type, args, diag);
        if (diag.has_error()) {
            return nullptr;
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1);
        if (arg != nullptr) {
            m_args.push_back(al, arg);
        }
        return ASR::make_IntrinsicElementalFunction_t(al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::NumImages),
                m_args.p, m_args.n, overload_id, return_type, m_value);
    }

} // namespace NumImages

namespace GetTeam {
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args >= 1 && x.n_args <= 2,
            "get_team() expects a hidden team_type argument and an optional level",
            x.base.base.loc, diagnostics);
        // The semantics replaces the placeholder type of create_GetTeam() with
        // iso_fortran_env's team_type; make sure it never leaks out.
        ASRUtils::require_impl(ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(x.m_type)),
            "get_team() must return iso_fortran_env's team_type",
            x.base.base.loc, diagnostics);
        if (x.n_args == 2) {
            ASR::ttype_t *lt = ASRUtils::expr_type(x.m_args[1]);
            ASRUtils::require_impl(ASRUtils::is_integer(*lt) && !ASRUtils::is_array(lt),
                "get_team() level must be a scalar integer",
                x.base.base.loc, diagnostics);
        }
    }
    static ASR::expr_t *eval_GetTeam(Allocator &, const Location &,
            ASR::ttype_t *, Vec<ASR::expr_t*> &, diag::Diagnostics &) {
        return nullptr; // never constant-folded; lowered to a PRIF call
    }
    // TODO: the return type (iso_fortran_env team_type) needs a scope, which
    // this signature does not carry; the node is built in the semantics.
    static inline ASR::asr_t* create_GetTeam(Allocator &al, const Location &loc,
            Vec<ASR::expr_t*> &args, diag::Diagnostics &diag) {
        for (size_t i = 0; i < args.n; i++) {
            if (args[i] == nullptr) continue; // absent optional `level`
            ASR::ttype_t *t = ASRUtils::expr_type(args[i]);
            if (!ASRUtils::is_integer(*t) || ASRUtils::is_array(t)) {
                diag.add(diag::Diagnostic(
                    "The `level` argument of `get_team` must be a scalar integer",
                    diag::Level::Error, diag::Stage::Semantic,
                    {diag::Label("", {args[i]->base.loc})}));
                return nullptr;
            }
        }
        // Placeholder type: the semantics replaces it with the team_type
        // of iso_fortran_env (this signature has no scope to look it up).
        ASR::ttype_t *return_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        return ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::GetTeam),
            args.p, args.n, 0, return_type, nullptr);
    }
} // namespace GetTeam

namespace TeamNumber {

    // Overloads: 0 = team_number(), 1 = team_number(team)
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args <= 1,
            "team_number() takes at most one argument",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.m_overload_id == static_cast<int64_t>(x.n_args),
            "team_number() overload must match its number of arguments",
            x.base.base.loc, diagnostics);
        if (x.n_args == 1) {
            ASRUtils::require_impl(is_scalar_intrinsic_team_expr(x.m_args[0]),
                "The argument of team_number() must be a scalar of type team_type",
                x.base.base.loc, diagnostics);
        }
    }

    static ASR::expr_t *eval_TeamNumber(Allocator &/*al*/, const Location &/*loc*/,
            ASR::ttype_t */*t1*/, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        // Return nullptr so that the value is not constant-folded.
        // For coarray builds, the coarray pass replaces this with a PRIF runtime call.
        // Non-coarray builds do not support teams yet: the LLVM backend reports an error.
        return nullptr;
    }

    static inline ASR::asr_t* create_TeamNumber(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::ttype_t *return_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        ASR::expr_t *team = nullptr;
        for (size_t i = 0; i < args.size(); i++) {
            if (args[i] == nullptr) continue;
            if (!is_scalar_intrinsic_team_expr(args[i])) {
                append_error(diag, "The `team` argument of `team_number` "
                    "must be a scalar of type team_type", args[i]->base.loc);
                return nullptr;
            }
            team = args[i];
        }
        ASR::expr_t *m_value = eval_TeamNumber(al, loc, return_type, args, diag);
        if (diag.has_error()) {
            return nullptr;
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1);
        if (team != nullptr) {
            m_args.push_back(al, team);
        }
        return ASR::make_IntrinsicElementalFunction_t(al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::TeamNumber),
                m_args.p, m_args.n, m_args.n, return_type, m_value);
    }

} // namespace TeamNumber

namespace Sign {

    static ASR::expr_t *eval_Sign(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        if (ASRUtils::is_real(*t1)) {
            int kind = ASRUtils::extract_kind_from_ttype_t(t1);
            if (kind == 16) {
                lf_float128 mag = _lfortran_f128_abs(ASRUtils::real_expr_get_r16(args[0]));
                lf_float128 sgn = ASRUtils::real_expr_get_r16(args[1]);
                return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_signbit(sgn) ? _lfortran_f128_neg(mag) : mag, t1);
            }
            // Kind 10 stores a pointer in m_r, not the numeric value.
            if (kind == 10) {
                long double mag = fabsl(ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[0])));
                long double sgn = ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[1]));
                return ASRUtils::make_RealConstant_r10(al, loc, copysignl(mag, sgn), t1);
            }
            double rv1 = std::abs(ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r);
            double rv2 = ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r;
            rv1 = copysign(rv1, rv2);
            return ASRUtils::make_RealConstant_util(al, loc, rv1, t1);
        } else {
            if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
                lf_int128 mag = lf_i128_abs(ASRUtils::extract_int128_value(args[0]));
                if (lf_i128_is_neg(ASRUtils::extract_int128_value(args[1]))) {
                    mag = lf_i128_neg(mag);
                }
                return ASRUtils::make_IntegerConstant_i16(al, loc, mag, t1);
            }
            int64_t iv1 = std::abs(ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n);
            int64_t iv2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
            if (iv2 < 0) iv1 = -iv1;
            return make_ConstantWithType(make_IntegerConstant_t, iv1, t1, loc);
        }
    }

    static inline ASR::expr_t* instantiate_Sign(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_sign_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        if (is_real(*arg_types[0])) {
            Vec<ASR::expr_t*> args; args.reserve(al, 2);
            visit_expr_list(al, new_args, args);
            return ASRUtils::EXPR(ASR::make_RealCopySign_t(al, loc, args[0], args[1], arg_types[0], nullptr));
        } else {
            /*
            * r = abs(x)
            * if (y < 0) then
            *     r = -r
            * end if
            */
            body.push_back(al, b.If(b.GtE(args[0], b.i_t(0, arg_types[0])), {
                b.Assignment(result, args[0])
            }, {
                b.Assignment(result, b.i_neg(args[0], arg_types[0]))
            }));
            body.push_back(al, b.If(b.Lt(args[1], b.i_t(0, arg_types[0])), {
                b.Assignment(result, b.i_neg(result, arg_types[0]))
            }, {}));

            ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, f_sym);
            return b.Call(f_sym, new_args, return_type, nullptr);
        }
    }

} // namespace Sign

static inline uint64_t mask_to_kind(int64_t val, int kind) {
    switch (kind) {
        case 1: return static_cast<uint8_t>(val);
        case 2: return static_cast<uint16_t>(val);
        case 4: return static_cast<uint32_t>(val);
        case 8: return static_cast<uint64_t>(val);
        default: LCOMPILERS_ASSERT(false); return static_cast<uint64_t>(val);
    }
}

static inline int64_t sign_extend_to_kind(uint64_t val, int kind) {
    switch (kind) {
        case 1: return static_cast<int8_t>(val);
        case 2: return static_cast<int16_t>(val);
        case 4: return static_cast<int32_t>(val);
        case 8: return static_cast<int64_t>(val);
        default: LCOMPILERS_ASSERT(false); return static_cast<int64_t>(val);
    }
}

namespace Shiftr {

    static ASR::expr_t *eval_Shiftr(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int kind = ASRUtils::extract_kind_from_ttype_t(ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_type);
        int64_t val2 = 0;
        if (!ASRUtils::extract_int64_from_constant(args[1], val2)) {
            append_error(diag, "The shift argument of 'shiftr' intrinsic is out of range", args[1]->base.loc);
            return nullptr;
        }
        if(val2 < 0) {
            append_error(diag, "The shift argument of 'shiftr' intrinsic must be non-negative integer", args[1]->base.loc);
            return nullptr;
        }
        int k_val = kind * 8;
        if (val2 > k_val) {
            diag.add(diag::Diagnostic("The shift argument of 'shiftr' intrinsic must be less than or equal to the bit size of the integer", diag::Level::Error,
            diag::Stage::Semantic, {diag::Label("Shift value is " + std::to_string(val2) +
            ", but bit size of integer is " + std::to_string(k_val), { args[1]->base.loc })}));
            return nullptr;
        }
        if (kind == 16) {
            lf_int128 v1 = ASRUtils::extract_int128_value(args[0]);
            lf_int128 res = (val2 == 128) ? lf_i128_zero() : lf_i128_lshr(v1, static_cast<int>(val2));
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        }
        int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t val = (val2 == k_val)
            ? 0
            : sign_extend_to_kind(mask_to_kind(val1, kind) >> val2, kind);
        return make_ConstantWithType(make_IntegerConstant_t, val, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Shiftr(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_shiftr_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = shiftr(x, y)
        * r = x >> y, or 0 if y == bit_size(x)
        */
        int64_t bit_size = 8 * extract_kind_from_ttype_t(arg_types[0]);
        ASR::expr_t *shift = b.i2i_t(args[1], arg_types[0]);
        body.push_back(al, b.If(b.GtE(shift, b.i_t(bit_size, arg_types[0])), {
            b.Assignment(result, b.i_t(0, return_type))
        }, {
            b.Assignment(result, b.LBitRshift(args[0], shift, arg_types[0]))
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);

    }

    static inline ASR::expr_t* SHIFTR(ASRBuilder& b, ASR::expr_t* i, ASR::expr_t* shift, SymbolTable* scope) {
        return b.CallIntrinsic(scope, {expr_type(i), expr_type(shift)}, {i, shift}, expr_type(i), 0, Shiftr::instantiate_Shiftr);
    }

} // namespace Shiftr

namespace Rshift {

    static ASR::expr_t *eval_Rshift(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        if (!ASR::is_a<ASR::IntegerConstant_t>(*args[0]) ||
                !ASR::is_a<ASR::IntegerConstant_t>(*args[1])) {
            return nullptr;
        }
        int kind = ASRUtils::extract_kind_from_ttype_t(ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_type);
        int64_t val2 = 0;
        if (!ASRUtils::extract_int64_from_constant(args[1], val2)) {
            append_error(diag, "The shift argument of 'rshift' intrinsic is out of range", args[1]->base.loc);
            return nullptr;
        }
        if(val2 < 0) {
            append_error(diag, "The shift argument of 'rshift' intrinsic must be non-negative integer", args[1]->base.loc);
            return nullptr;
        }
        int k_val = kind * 8;
        if (val2 > k_val) {
            diag.add(diag::Diagnostic("The shift argument of 'rshift' intrinsic must be less than or equal to the bit size of the integer", diag::Level::Error,
            diag::Stage::Semantic, {diag::Label("Shift value is " + std::to_string(val2) +
            ", but bit size of integer is " + std::to_string(k_val), { args[1]->base.loc })}));
            return nullptr;
        }
        if (kind == 16) {
            lf_int128 v1 = ASRUtils::extract_int128_value(args[0]);
            lf_int128 res = lf_i128_ashr(v1, static_cast<int>(std::min<int64_t>(val2, 127)));
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        }
        int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        // val1 is sign-extended to 64 bits, so shifting by 63 gives all
        // sign bits for every kind
        int64_t val = val1 >> std::min<int64_t>(val2, 63);
        return make_ConstantWithType(make_IntegerConstant_t, val, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Rshift(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_rshift_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = rshift(x, y)
        * r = x >> y, or x >> (bit_size(x) - 1) if y == bit_size(x)
        */
        int64_t bit_size = 8 * extract_kind_from_ttype_t(arg_types[0]);
        ASR::expr_t *shift = b.i2i_t(args[1], arg_types[0]);
        body.push_back(al, b.If(b.GtE(shift, b.i_t(bit_size, arg_types[0])), {
            b.Assignment(result, b.BitRshift(args[0], b.i_t(bit_size - 1, arg_types[0]), arg_types[0]))
        }, {
            b.Assignment(result, b.BitRshift(args[0], shift, arg_types[0]))
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);

    }

} // namespace Rshift

namespace Shiftl {

    static ASR::expr_t *eval_Shiftl(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int kind = ASRUtils::extract_kind_from_ttype_t(ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_type);
        int64_t val2 = 0;
        if (!ASRUtils::extract_int64_from_constant(args[1], val2)) {
            append_error(diag, "The shift argument of 'shiftl' intrinsic is out of range", args[1]->base.loc);
            return nullptr;
        }
        if(val2 < 0) {
            append_error(diag, "The shift argument of 'shiftl' intrinsic must be non-negative integer", args[1]->base.loc);
            return nullptr;
        }
        int k_val = kind * 8;
        if (val2 > k_val) {
            diag.add(diag::Diagnostic("The shift argument of 'shiftl' intrinsic must be less than or equal to the bit size of the integer", diag::Level::Error,
            diag::Stage::Semantic, {diag::Label("Shift value is " + std::to_string(val2) +
            ", but bit size of integer is " + std::to_string(k_val), { args[1]->base.loc })}));
            return nullptr;
        }
        if (kind == 16) {
            lf_int128 v1 = ASRUtils::extract_int128_value(args[0]);
            lf_int128 res = (val2 == 128) ? lf_i128_zero() : lf_i128_shl(v1, static_cast<int>(val2));
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        }
        int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t val = (val2 == k_val)
            ? 0
            : sign_extend_to_kind(mask_to_kind(val1, kind) << val2, kind);
        return make_ConstantWithType(make_IntegerConstant_t, val, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Shiftl(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_shiftl_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = shiftl(x, y)
        * r = x << y, or 0 if y == bit_size(x)
        */
        int64_t bit_size = 8 * extract_kind_from_ttype_t(arg_types[0]);
        ASR::expr_t *shift = b.i2i_t(args[1], arg_types[0]);
        body.push_back(al, b.If(b.GtE(shift, b.i_t(bit_size, arg_types[0])), {
            b.Assignment(result, b.i_t(0, return_type))
        }, {
            b.Assignment(result, b.BitLshift(args[0], shift, arg_types[0]))
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);

    }

    static inline ASR::expr_t* SHIFTL(ASRBuilder& b, ASR::expr_t* i, ASR::expr_t* shift, SymbolTable* scope) {
        return b.CallIntrinsic(scope, {expr_type(i), expr_type(shift)}, {i, shift}, expr_type(i), 0, Shiftl::instantiate_Shiftl);
    }

} // namespace Shiftl

namespace Dshiftl {

    static ASR::expr_t *eval_Dshiftl(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int kind = ASRUtils::extract_kind_from_ttype_t(ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_type);
        int64_t shift = 0;
        if (!ASRUtils::extract_int64_from_constant(args[2], shift)) {
            append_error(diag, "The shift argument of 'dshiftl' intrinsic is out of range", args[2]->base.loc);
            return nullptr;
        }
        if(shift < 0){
            append_error(diag, "The shift argument of 'dshiftl' intrinsic must be non-negative integer", args[2]->base.loc);
            return nullptr;
        }
        int k_val = kind * 8;
        if (shift > k_val) {
            append_error(diag, "The shift argument of 'dshiftl' intrinsic must be less than or equal to the bit size of the integer", args[2]->base.loc);
            return nullptr;
        }
        if (kind == 16) {
            lf_int128 v1 = ASRUtils::extract_int128_value(args[0]);
            lf_int128 v2 = ASRUtils::extract_int128_value(args[1]);
            lf_int128 res;
            if (shift == 0) {
                res = v1;
            } else if (shift == 128) {
                res = v2;
            } else {
                res = lf_i128_or(lf_i128_shl(v1, static_cast<int>(shift)),
                                 lf_i128_lshr(v2, 128 - static_cast<int>(shift)));
            }
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        }
        int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t val2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
        uint64_t u1 = mask_to_kind(val1, kind);
        uint64_t u2 = mask_to_kind(val2, kind);
        uint64_t res;
        if (shift == 0) {
            res = u1;
        } else if (shift == k_val) {
            res = u2;
        } else {
            res = (u1 << shift) | (u2 >> (k_val - shift));
        }
        int64_t val = sign_extend_to_kind(res, kind);
        return make_ConstantWithType(make_IntegerConstant_t, val, t1, loc);
    }


    static inline ASR::expr_t* instantiate_Dshiftl(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_dshiftl_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("i", arg_types[0]);
        fill_func_arg("j", arg_types[1]);
        fill_func_arg("shift", arg_types[2]);
        auto result = declare(fn_name, return_type, ReturnVar);
        int64_t bit_size = 8 * extract_kind_from_ttype_t(arg_types[0]);
        ASR::expr_t* shift_expr = b.i2i_t(args[2], return_type);
        body.push_back(al, b.If(b.Eq(shift_expr, b.i_t(0, return_type)), {
            b.Assignment(result, args[0])
        }, {
            b.If(b.Eq(shift_expr, b.i_t(bit_size, return_type)), {
                b.Assignment(result, args[1])
            }, {
                b.Assignment(result, b.Or(
                    b.BitLshift(args[0], shift_expr, return_type),
                    b.LBitRshift(args[1], b.Sub(b.i_t(bit_size, return_type), shift_expr), return_type)))
            })
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);

    }

} // namespace Dshiftl

namespace Dshiftr {

    static ASR::expr_t *eval_Dshiftr(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int kind1 = ASRUtils::extract_kind_from_ttype_t(ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_type);
        int kind2 = ASRUtils::extract_kind_from_ttype_t(ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_type);
        if(kind1 != kind2) {
            append_error(diag, "The kind of first argument of 'dshiftr' intrinsic must be the same as second argument", loc);
            return nullptr;
        }
        int64_t shift = 0;
        if (!ASRUtils::extract_int64_from_constant(args[2], shift)) {
            append_error(diag, "The shift argument of 'dshiftr' intrinsic is out of range", args[2]->base.loc);
            return nullptr;
        }
        if(shift < 0){
            append_error(diag, "The shift argument of 'dshiftr' intrinsic must be non-negative integer", args[2]->base.loc);
            return nullptr;
        }
        int64_t k_val = kind1 * 8;
        if (shift > k_val) {
            append_error(diag, "The shift argument of 'dshiftr' intrinsic must be less than or equal to the bit size of the integer", args[2]->base.loc);
            return nullptr;
        }
        if (kind1 == 16) {
            lf_int128 v1 = ASRUtils::extract_int128_value(args[0]);
            lf_int128 v2 = ASRUtils::extract_int128_value(args[1]);
            lf_int128 res;
            if (shift == 0) {
                res = v2;
            } else if (shift == 128) {
                res = v1;
            } else {
                res = lf_i128_or(lf_i128_shl(v1, 128 - static_cast<int>(shift)),
                                 lf_i128_lshr(v2, static_cast<int>(shift)));
            }
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        }
        int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t val2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
        uint64_t u1 = mask_to_kind(val1, kind1);
        uint64_t u2 = mask_to_kind(val2, kind1);
        uint64_t res;
        if (shift == 0) {
            res = u2;
        } else if (shift == k_val) {
            res = u1;
        } else {
            res = (u1 << (k_val - shift)) | (u2 >> shift);
        }
        int64_t result = sign_extend_to_kind(res, kind1);
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }


    static inline ASR::expr_t* instantiate_Dshiftr(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_dshiftr_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("i", arg_types[0]);
        fill_func_arg("j", arg_types[1]);
        fill_func_arg("shift", arg_types[2]);
        auto result = declare(fn_name , return_type, ReturnVar);
        int64_t bit_size = 8 * extract_kind_from_ttype_t(arg_types[0]);
        ASR::expr_t* shift_expr = b.i2i_t(args[2], return_type);
        body.push_back(al, b.If(b.Eq(shift_expr, b.i_t(0, return_type)), {
            b.Assignment(result, args[1])
        }, {
            b.If(b.Eq(shift_expr, b.i_t(bit_size, return_type)), {
                b.Assignment(result, args[0])
            }, {
                b.Assignment(result, b.Or(
                    b.BitLshift(args[0], b.Sub(b.i_t(bit_size, return_type), shift_expr), return_type),
                    b.LBitRshift(args[1], shift_expr, return_type)))
            })
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);

    }

} // namespace Dshiftr

namespace Dreal {

    static inline ASR::expr_t *eval_Dreal(Allocator &al, const Location &loc,
        ASR::ttype_t *t, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASRUtils::ASRBuilder b(al, loc);
        std::complex<double> crv;
        int kind = ASRUtils::extract_kind_from_ttype_t(ASR::down_cast<ASR::ComplexConstant_t>(args[0])->m_type);
        if(kind == 4){
            append_error(diag, "The argument of 'dreal' intrinsic must be of kind 8", loc);
            return nullptr;
        }
        if( ASRUtils::extract_value(args[0], crv) ) {
            double result = std::real(crv);
            return ASRUtils::make_RealConstant_util(al, loc, result, t);
        } else {
            return nullptr;
        }
    }

    static inline ASR::expr_t* instantiate_Dreal(Allocator &al, const Location &loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t> &new_args,int64_t /*overload_id*/, int /*index_kind*/)  {
        declare_basic_variables("_lcompilers_dreal_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        body.push_back(al, b.Assignment(result, b.c2r_t(args[0], real64)));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Dreal


namespace Ishft {

    static ASR::expr_t *eval_Ishft(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int kind = ASRUtils::extract_kind_from_ttype_t(t1);
        int64_t val2 = 0;
        if (!ASRUtils::extract_int64_from_constant(args[1], val2)) {
            append_error(diag, "The absolute value of SHIFT argument must be less than or equal to BIT_SIZE('I')", loc);
            return nullptr;
        }
        int64_t bit_size = 8 * (int64_t)kind;
        if (val2 > bit_size || val2 < -bit_size) {
            append_error(diag, "The absolute value of SHIFT argument must be less than or equal to BIT_SIZE('I')", loc);
            return nullptr;
        }
        if (kind == 16) {
            lf_int128 v1 = ASRUtils::extract_int128_value(args[0]);
            lf_int128 res;
            if (val2 == bit_size || val2 == -bit_size) {
                res = lf_i128_zero();
            } else if (val2 < 0) {
                res = lf_i128_lshr(v1, static_cast<int>(-val2));
            } else if (val2 > 0) {
                res = lf_i128_shl(v1, static_cast<int>(val2));
            } else {
                res = v1;
            }
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        }
        int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t val;
        if (val2 == bit_size || val2 == -bit_size) {
            val = 0;
        } else if (val2 <= 0) {        // For logical shift val1 is treated as unsigned
            val = sign_extend_to_kind(mask_to_kind(val1, kind) >> (-val2), kind);
        } else {
            val = sign_extend_to_kind(mask_to_kind(val1, kind) << val2, kind);
        }
        return make_ConstantWithType(make_IntegerConstant_t, val, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Ishft(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_ishft_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = ishft(x, y)
        * if (y >= bit_size(x) .or. y <= -bit_size(x)) {
        *   r = 0
        * } else if ( y <= 0) {
        *   r = x >> ( -1 * y)
        * } else {
        *   r = x << y
        * }
        */
        ASR::expr_t *arg_2, *if_shift, *else_shift;
        if (ASRUtils::extract_kind_from_ttype_t(arg_types[0]) != ASRUtils::extract_kind_from_ttype_t(arg_types[1])) {
            arg_2 = b.i2i_t(args[1], arg_types[0]);
        } else {
            arg_2 = args[1];
        }
        if (ASRUtils::extract_kind_from_ttype_t(return_type) != ASRUtils::extract_kind_from_ttype_t(arg_types[0])) {
            if_shift = b.i2i_t(b.LBitRshift(args[0], b.Mul(b.i_t(-1, arg_types[0]), arg_2), arg_types[0]), return_type);
            else_shift = b.i2i_t(b.BitLshift(args[0], arg_2, arg_types[0]), return_type);
        } else {
            if_shift = b.LBitRshift(args[0], b.Mul(b.i_t(-1, arg_types[0]), arg_2), arg_types[0]);
            else_shift = b.BitLshift(args[0], arg_2, arg_types[0]);
        }
        int64_t bit_size = 8 * ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        body.push_back(al, b.If(b.Or(b.GtE(arg_2, b.i_t(bit_size, arg_types[0])),
                b.LtE(arg_2, b.i_t(-bit_size, arg_types[0]))), {
            b.Assignment(result, b.i_t(0, return_type))
        }, {
            b.If(b.LtE(arg_2, b.i_t(0, arg_types[0])), {
                b.Assignment(result, if_shift)
            }, {
                b.Assignment(result, else_shift)
            })
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Ishft

namespace Bgt {

    static ASR::expr_t *eval_Bgt(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        bool result;
        if (ASRUtils::extract_kind_from_ttype_t(expr_type(args[0])) == 16 ||
                ASRUtils::extract_kind_from_ttype_t(expr_type(args[1])) == 16) {
            result = lf_i128_ucmp(ASRUtils::extract_int128_value(args[0]),
                                  ASRUtils::extract_int128_value(args[1])) > 0;
        } else {
            int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            int64_t val2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
            result = static_cast<uint64_t>(val1) > static_cast<uint64_t>(val2);
        }
        return make_ConstantWithType(make_LogicalConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Bgt(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t */*return_type*/,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_bgt_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, logical, ReturnVar);
        body.push_back(al, b.Assignment(result, b.bool_t(0, logical)));
        body.push_back(al, b.If(b.Or(
            b.And(b.GtE(args[0], b.i_t(0, arg_types[0])), b.GtE(args[1], b.i_t(0, arg_types[0]))),
            b.And(b.Lt(args[0], b.i_t(0, arg_types[0])), b.Lt(args[1], b.i_t(0, arg_types[0])))), {
            b.If(b.Gt(args[0], args[1]), {
                b.Assignment(result, b.bool_t(1, logical))
            }, {})
        }, {
            b.If(b.Lt(args[0], b.i_t(0, arg_types[0])), {
                b.Assignment(result, b.bool_t(1, logical))
            }, {})
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, logical, nullptr);
    }

} // namespace Bgt

namespace Blt {

    static ASR::expr_t *eval_Blt(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        bool result;
        if (ASRUtils::extract_kind_from_ttype_t(expr_type(args[0])) == 16 ||
                ASRUtils::extract_kind_from_ttype_t(expr_type(args[1])) == 16) {
            result = lf_i128_ucmp(ASRUtils::extract_int128_value(args[0]),
                                  ASRUtils::extract_int128_value(args[1])) < 0;
        } else {
            int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            int64_t val2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
            result = static_cast<uint64_t>(val1) < static_cast<uint64_t>(val2);
        }
        return make_ConstantWithType(make_LogicalConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Blt(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t */*return_type*/,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_blt_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, logical, ReturnVar);
        body.push_back(al, b.Assignment(result, b.bool_t(0, logical)));
        body.push_back(al, b.If(b.Or(
            b.And(b.GtE(args[0], b.i_t(0, arg_types[0])), b.GtE(args[1], b.i_t(0, arg_types[0]))),
            b.And(b.Lt(args[0], b.i_t(0, arg_types[0])), b.Lt(args[1], b.i_t(0, arg_types[0])))), {
            b.If(b.Lt(args[0], args[1]), {
                b.Assignment(result, b.bool_t(1, logical))
            }, {})
        }, {
            b.If(b.GtE(args[0], b.i_t(0, arg_types[0])), {
                b.Assignment(result, b.bool_t(1, logical))
            }, {})
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, logical, nullptr);
    }

} // namespace Blt

namespace Bge {

    static ASR::expr_t *eval_Bge(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        bool result;
        if (ASRUtils::extract_kind_from_ttype_t(expr_type(args[0])) == 16 ||
                ASRUtils::extract_kind_from_ttype_t(expr_type(args[1])) == 16) {
            result = lf_i128_ucmp(ASRUtils::extract_int128_value(args[0]),
                                  ASRUtils::extract_int128_value(args[1])) >= 0;
        } else {
            int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            int64_t val2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
            result = static_cast<uint64_t>(val1) >= static_cast<uint64_t>(val2);
        }
        return make_ConstantWithType(make_LogicalConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Bge(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t */*return_type*/,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_bge_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, logical, ReturnVar);
        body.push_back(al, b.Assignment(result, b.bool_t(0, logical)));
        body.push_back(al, b.If(b.Or(
            b.And(b.GtE(args[0], b.i_t(0, arg_types[0])), b.GtE(args[1], b.i_t(0, arg_types[0]))),
            b.And(b.Lt(args[0], b.i_t(0, arg_types[0])), b.Lt(args[1], b.i_t(0, arg_types[0])))), {
            b.If(b.GtE(args[0], args[1]), {
                b.Assignment(result, b.bool_t(1, logical))
            }, {})
        }, {
            b.If(b.Lt(args[0], b.i_t(0, arg_types[0])), {
                b.Assignment(result, b.bool_t(1, logical))
            }, {})
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, logical, nullptr);
    }

} // namespace Bge

namespace Present {

    static ASR::expr_t *eval_Present(Allocator &/*al*/, const Location &/*loc*/,
        ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) { return nullptr; }

    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        if (x.n_args != 1)  {
            ASRUtils::require_impl(false, "Unexpected number of args, Present takes 1 arguments, found " + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_Present(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::expr_t* arg = args[0];
        if (!ASR::is_a<ASR::Var_t>(*arg)) {
            diag.semantic_error_label(
                "Argument to 'present' must be a variable, but got an expression",
                {arg->base.loc},
                "Expected a variable here"
            );

            return nullptr;
        }

        ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(arg)->m_v);
        if (!sym) {
            diag.semantic_error_label(
                "Argument to 'present' must be an optional dummy argument",
                {arg->base.loc},
                "Could not resolve symbol"
            );
            return nullptr;
        }

        if (ASR::is_a<ASR::Variable_t>(*sym)) {
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            if (var->m_presence != ASR::presenceType::Optional) {
                diag.semantic_error_label(
                    "Argument to 'present' must be an optional dummy argument",
                    {arg->base.loc},
                    "This variable is not 'optional'"
                );

                return nullptr;
            }
        } else if (!ASR::is_a<ASR::Function_t>(*sym)) {
            diag.semantic_error_label(
                "Argument to 'present' must be an optional dummy argument",
                {arg->base.loc},
                "Expected an optional variable or procedure here"
            );
            return nullptr;
        }

        ASRUtils::ExprStmtDuplicator expr_duplicator(al);
        expr_duplicator.allow_procedure_calls = true;

        ASR::ttype_t* type_ = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
        ASR::ttype_t *return_type = type_;
        ASR::expr_t *m_value = nullptr;

        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1);
        m_args.push_back(al, args[0]);

        return ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::Present),
            m_args.p, m_args.n, 0, return_type, m_value);
    }

    static inline ASR::expr_t* instantiate_Present(Allocator &/*al*/, const Location &/*loc*/,
            SymbolTable */*scope*/, Vec<ASR::ttype_t*>& /*arg_types*/, ASR::ttype_t */*return_type*/,
            Vec<ASR::call_arg_t>& /*new_args*/, int64_t /*overload_id*/, int /*index_kind*/) { return nullptr;}
}

namespace Ble {

    static ASR::expr_t *eval_Ble(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        bool result;
        if (ASRUtils::extract_kind_from_ttype_t(expr_type(args[0])) == 16 ||
                ASRUtils::extract_kind_from_ttype_t(expr_type(args[1])) == 16) {
            result = lf_i128_ucmp(ASRUtils::extract_int128_value(args[0]),
                                  ASRUtils::extract_int128_value(args[1])) <= 0;
        } else {
            int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            int64_t val2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
            result = static_cast<uint64_t>(val1) <= static_cast<uint64_t>(val2);
        }
        return make_ConstantWithType(make_LogicalConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Ble(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t */*return_type*/,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_ble_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, logical, ReturnVar);
        body.push_back(al, b.Assignment(result, b.bool_t(0, logical)));
        body.push_back(al, b.If(b.Or(
            b.And(b.GtE(args[0], b.i_t(0, arg_types[0])), b.GtE(args[1], b.i_t(0, arg_types[0]))),
            b.And(b.Lt(args[0], b.i_t(0, arg_types[0])), b.Lt(args[1], b.i_t(0, arg_types[0])))), {
            b.If(b.LtE(args[0], args[1]), {
                b.Assignment(result, b.bool_t(1, logical))
            }, {})
        }, {
            b.If(b.GtE(args[0], b.i_t(0, arg_types[0])), {
                b.Assignment(result, b.bool_t(1, logical))
            }, {})
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, logical, nullptr);
    }

} // namespace Ble

// Compares the compile-time character arguments of LGT/LLT/LGE/LLE
static inline int compare_string_args(const Vec<ASR::expr_t*>& args) {
    return compare_string_values(
        ASR::down_cast<ASR::StringConstant_t>(args[0]),
        ASR::down_cast<ASR::StringConstant_t>(args[1]));
}

namespace Lgt {

    static ASR::expr_t *eval_Lgt(Allocator &al, const Location &loc,
        ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        return make_ConstantWithType(make_LogicalConstant_t,
            compare_string_args(args) > 0, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Lgt(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_lgt_" + type_to_str_python_expr(type_get_past_allocatable(arg_types[0]), new_args[0].m_value));
        fill_func_arg("x", ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        fill_func_arg("y", ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        auto result = declare(fn_name, return_type, ReturnVar);
        body.push_back(al, b.Assignment(result, b.Gt(args[0], args[1])));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Lgt

namespace Llt {

    static ASR::expr_t *eval_Llt(Allocator &al, const Location &loc,
        ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        return make_ConstantWithType(make_LogicalConstant_t,
            compare_string_args(args) < 0, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Llt(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_llt_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        fill_func_arg("y", ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        auto result = declare(fn_name, return_type, ReturnVar);
        body.push_back(al, b.Assignment(result, b.Lt(args[0], args[1])));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, logical, nullptr);
    }

} // namespace Llt

namespace Lge {

    static ASR::expr_t *eval_Lge(Allocator &al, const Location &loc,
        ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        return make_ConstantWithType(make_LogicalConstant_t,
            compare_string_args(args) >= 0, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Lge(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_lge_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        fill_func_arg("y", ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        auto result = declare(fn_name, return_type, ReturnVar);
        body.push_back(al, b.Assignment(result, b.GtE(args[0], args[1])));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, logical, nullptr);
    }

} // namespace Lge

namespace Lle {

    static ASR::expr_t *eval_Lle(Allocator &al, const Location &loc,
        ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        return make_ConstantWithType(make_LogicalConstant_t,
            compare_string_args(args) <= 0, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Lle(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_lle_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        fill_func_arg("y", ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        auto result = declare(fn_name, return_type, ReturnVar);
        body.push_back(al, b.Assignment(result, b.LtE(args[0], args[1])));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, logical, nullptr);
    }

} // namespace Lle

namespace Int {

    static ASR::expr_t *eval_Int(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int64_t i = -1;
        int dest_kind = ASRUtils::extract_kind_from_ttype_t(t1);
        if (ASR::is_a<ASR::IntegerConstant_t>(*args[0])) {
            ASR::expr_t* arg_val = ASRUtils::expr_value(args[0]);
            if (dest_kind == 16) {
                return ASRUtils::make_IntegerConstant_i16(al, loc,
                    ASRUtils::extract_int128_value(arg_val), t1);
            }
            i = lf_i128_to_i64(ASRUtils::extract_int128_value(arg_val));
            return make_ConstantWithType(make_IntegerConstant_t, i, t1, loc);
        } else if (ASR::is_a<ASR::RealConstant_t>(*args[0])) {
            ASR::RealConstant_t* real_constant = ASR::down_cast<ASR::RealConstant_t>(
                ASRUtils::expr_value(args[0]));
            int arg_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
            if (dest_kind == 16) {
                lf_int128 v128 = arg_kind == 16
                    ? lf_i128_from_f128(ASRUtils::real_constant_get_r16(real_constant))
                    : arg_kind == 10
                    ? lf_i128_from_ld(ASRUtils::real_constant_get_r10(real_constant))
                    : arg_kind == 4
                    ? lf_i128_from_f32(static_cast<float>(real_constant->m_r))
                    : lf_i128_from_f64(real_constant->m_r);
                return ASRUtils::make_IntegerConstant_i16(al, loc, v128, t1);
            }
            if (arg_kind == 10 || arg_kind == 16) {
                // Truncated in the precision of the argument, not through
                // double
                bool exact;
                if (arg_kind == 10) {
                    exact = ASRUtils::real10_integral_to_int64(truncl(
                        ASRUtils::real_constant_get_r10(real_constant)), i);
                } else {
                    lf_float128 v = ASRUtils::real_constant_get_r16(real_constant);
                    exact = ASRUtils::real16_integral_to_int64(_lfortran_f128_signbit(v)
                        ? _lfortran_f128_ceiling(v) : _lfortran_f128_floor(v), i);
                }
                if (!exact || !ASRUtils::int64_fits_integer_kind(i, dest_kind)) {
                    diag.semantic_error_label("Result of `int` overflows its kind("
                        + std::to_string(dest_kind) + ")", {loc}, "");
                    return nullptr;
                }
            } else {
                i = static_cast<int64_t>(ASRUtils::real_constant_get_double(real_constant));
            }
            return make_ConstantWithType(make_IntegerConstant_t, i, t1, loc);
        } else if (ASR::is_a<ASR::ComplexConstant_t>(*args[0])) {
            ASR::ComplexConstant_t* cc = ASR::down_cast<ASR::ComplexConstant_t>(ASRUtils::expr_value(args[0]));
            if (dest_kind == 16) {
                lf_int128 v128 = ASRUtils::complex_constant_is_r16(cc)
                    ? lf_i128_from_f128(ASRUtils::complex_constant_re_r16(cc))
                    : lf_i128_from_f64(ASRUtils::complex_constant_re(cc));
                return ASRUtils::make_IntegerConstant_i16(al, loc, v128, t1);
            }
            i = static_cast<int64_t>(ASRUtils::complex_constant_re(cc));
            return make_ConstantWithType(make_IntegerConstant_t, i, t1, loc);
        } else {
            append_error(diag, "Invalid argument to `int` intrinsic", loc);
            return nullptr;
        }
    }

    static inline ASR::expr_t* instantiate_Int(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_int_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("a", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        if (is_integer(*arg_types[0])) {
            body.push_back(al,b.Assignment(result, b.i2i_t(args[0], return_type)));
        } else if (is_real(*arg_types[0])) {
            body.push_back(al,b.Assignment(result, b.r2i_t(args[0], return_type)));
        } else if (is_complex(*arg_types[0])) {
            body.push_back(al,b.Assignment(result, b.c2i_t(args[0], return_type)));
        } else {
            return nullptr;
        }

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

}  // namespace Int

namespace Not {

    static ASR::expr_t *eval_Not(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            return ASRUtils::make_IntegerConstant_i16(al, loc,
                lf_i128_not(ASRUtils::extract_int128_value(args[0])), t1);
        }
        int64_t val = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t result = ~val;
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Not(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_not_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = not(x)
        * r = ~x
        */
        body.push_back(al, b.Assignment(result, b.Not(args[0])));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

    static inline ASR::expr_t* NOT(ASRBuilder &b, ASR::expr_t* x, SymbolTable* scope) {
        return b.CallIntrinsic(scope, {expr_type(x)}, {x}, expr_type(x), 0, Not::instantiate_Not);
    }

} // namespace Not

namespace Iand {

    static ASR::expr_t *eval_Iand(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            return ASRUtils::make_IntegerConstant_i16(al, loc,
                lf_i128_and(ASRUtils::extract_int128_value(args[0]),
                            ASRUtils::extract_int128_value(args[1])), t1);
        }
        int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t val2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
        int64_t result;
        result = val1 & val2;
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Iand(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_iand_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = iand(x, y)
        * r = x & y
        */
        body.push_back(al, b.Assignment(result, b.And(args[0], args[1])));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

    static inline ASR::expr_t* IAND(ASRBuilder &b, ASR::expr_t* i, ASR::expr_t* j, SymbolTable* scope) {
        return b.CallIntrinsic(scope, {expr_type(i), expr_type(j)}, {i, j}, expr_type(i), 0, Iand::instantiate_Iand);
    }

} // namespace Iand

namespace And {

    static ASR::expr_t *eval_And(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        if(ASR::is_a<ASR::IntegerConstant_t>(*args[0])){
            if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
                return ASRUtils::make_IntegerConstant_i16(al, loc,
                    lf_i128_and(ASRUtils::extract_int128_value(args[0]),
                                ASRUtils::extract_int128_value(args[1])), t1);
            }
            int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            int64_t val2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
            int64_t result;
            result = val1 & val2;
            return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
        } else {
            bool val1 = ASR::down_cast<ASR::LogicalConstant_t>(args[0])->m_value;
            bool val2 = ASR::down_cast<ASR::LogicalConstant_t>(args[1])->m_value;
            bool result;
            result = val1 & val2;
            return make_ConstantWithType(make_LogicalConstant_t, result, t1, loc);
        }
    }

    static inline ASR::expr_t* instantiate_And(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_and_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = and(x, y)
        * r = x & y
        */
        body.push_back(al, b.Assignment(result, b.And(args[0], args[1])));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace And

namespace Ior {

    static ASR::expr_t *eval_Ior(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            return ASRUtils::make_IntegerConstant_i16(al, loc,
                lf_i128_or(ASRUtils::extract_int128_value(args[0]),
                           ASRUtils::extract_int128_value(args[1])), t1);
        }
        int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t val2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
        int64_t result;
        result = val1 | val2;
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Ior(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_ior_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = ior(x, y)
        * r = x | y
        */
        body.push_back(al, b.Assignment(result, b.Or(args[0], args[1])));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

    static inline ASR::expr_t* IOR(ASRBuilder& b, ASR::expr_t* i, ASR::expr_t* j, SymbolTable* scope) {
        return b.CallIntrinsic(scope, {expr_type(i), expr_type(j)}, {i, j}, expr_type(i), 0, Ior::instantiate_Ior);
    }

} // namespace Ior

namespace Or {

    static ASR::expr_t *eval_Or(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        if(ASR::is_a<ASR::IntegerConstant_t>(*args[0])){
            if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
                return ASRUtils::make_IntegerConstant_i16(al, loc,
                    lf_i128_or(ASRUtils::extract_int128_value(args[0]),
                               ASRUtils::extract_int128_value(args[1])), t1);
            }
            int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            int64_t val2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
            int64_t result;
            result = val1 | val2;
            return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
        } else {
            bool val1 = ASR::down_cast<ASR::LogicalConstant_t>(args[0])->m_value;
            bool val2 = ASR::down_cast<ASR::LogicalConstant_t>(args[1])->m_value;
            bool result;
            result = val1 || val2;
            return make_ConstantWithType(make_LogicalConstant_t, result, t1, loc);
        }
    }

    static inline ASR::expr_t* instantiate_Or(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_or_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = or(x, y)
        * r = x | y
        */
        body.push_back(al, b.Assignment(result, b.Or(args[0], args[1])));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Or

namespace Ieor {

    static ASR::expr_t *eval_Ieor(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            return ASRUtils::make_IntegerConstant_i16(al, loc,
                lf_i128_xor(ASRUtils::extract_int128_value(args[0]),
                            ASRUtils::extract_int128_value(args[1])), t1);
        }
        int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t val2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
        int64_t result;
        result = val1 ^ val2;
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Ieor(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_ieor_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = ieor(x, y)
        * r = x ^ y
        */
        body.push_back(al, b.Assignment(result, b.Xor(args[0], args[1])));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Ieor

namespace Xor {

    static ASR::expr_t *eval_Xor(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        if(ASR::is_a<ASR::IntegerConstant_t>(*args[0])){
            if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
                return ASRUtils::make_IntegerConstant_i16(al, loc,
                    lf_i128_xor(ASRUtils::extract_int128_value(args[0]),
                                ASRUtils::extract_int128_value(args[1])), t1);
            }
            int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            int64_t val2 = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
            int64_t result;
            result = val1 ^ val2;
            return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
        } else {
            bool val1 = ASR::down_cast<ASR::LogicalConstant_t>(args[0])->m_value;
            bool val2 = ASR::down_cast<ASR::LogicalConstant_t>(args[1])->m_value;
            bool result;
            result = val1 ^ val2;
            return make_ConstantWithType(make_LogicalConstant_t, result, t1, loc);
        }
    }

    static inline ASR::expr_t* instantiate_Xor(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_xor_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = xor(x, y)
        * r = x ^ y
        */
        body.push_back(al, b.Assignment(result, b.Xor(args[0], args[1])));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Xor

namespace Ibits {

    static ASR::expr_t *eval_Ibits(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int64_t val2 = 0, val3 = 0;
        if (!ASRUtils::extract_int64_from_constant(args[1], val2) || val2 < 0) {
            diag.semantic_error_label("`pos` argument of `ibits` intrinsic must be non-negative", {loc}, "");
            return nullptr;
        }
        if (!ASRUtils::extract_int64_from_constant(args[2], val3) || val3 < 0) {
            diag.semantic_error_label("`len` argument of `ibits` intrinsic must be non-negative", {loc}, "");
            return nullptr;
        }
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            lf_int128 v1 = ASRUtils::extract_int128_value(args[0]);
            lf_int128 shifted = (val2 >= 128) ? lf_i128_zero() : lf_i128_lshr(v1, static_cast<int>(val2));
            lf_int128 res;
            if (val3 == 0) {
                res = lf_i128_zero();
            } else if (val3 >= 128) {
                res = shifted;
            } else {
                lf_int128 mask = lf_i128_sub(lf_i128_shl(lf_i128_one(), static_cast<int>(val3)), lf_i128_one());
                res = lf_i128_and(shifted, mask);
            }
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        }
        int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t result = val1 >> std::min(val2, int64_t{63});
        // A field of all bits (`pos` is 0) is the value itself
        if (val3 < 8 * ASRUtils::extract_kind_from_ttype_t(t1)) {
            result &= static_cast<int64_t>((uint64_t{1} << val3) - 1);
        }
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Ibits(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_ibits_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        fill_func_arg("z", arg_types[2]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = ibits(x, y, z)
        * if (z == bit_size(x)) then   ! y is 0; a shift by z is not defined
        *     r = x
        * else if (z == 0) then        ! y may be bit_size(x); a shift by y is not defined
        *     r = 0
        * else
        *     r = ( x >> y ) & ~( -1 << z )   ! ( 1 << z ) - 1 overflows for z = bit_size(x) - 1
        * end if
        */
        int bit_size = 8 * ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        body.push_back(al, b.If(b.Eq(args[2], b.i_t(bit_size, arg_types[2])), {
            b.Assignment(result, args[0])
        }, {
            b.If(b.Eq(args[2], b.i_t(0, arg_types[2])), {
                b.Assignment(result, b.i_t(0, return_type))
            }, {
                b.Assignment(result, b.And(
                    b.BitRshift(args[0], b.i2i_t(args[1], arg_types[0]), return_type),
                    b.Not(b.BitLshift(b.i_t(-1, arg_types[0]), b.i2i_t(args[2], arg_types[0]), return_type))))
            })
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Ibits

namespace Aint {

    static ASR::expr_t *eval_Aint(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        // Truncated in the precision of the argument, then converted to the
        // result kind
        if (kind == 16) {
            lf_float128 v = ASRUtils::real_expr_get_r16(args[0]);
            return ASRUtils::make_RealConstant_from_r16(al, loc, _lfortran_f128_signbit(v) ? _lfortran_f128_ceiling(v) : _lfortran_f128_floor(v), arg_type);
        }
        // Kind 10 stores a pointer in m_r, not the numeric value.
        if (kind == 10) {
            long double rv = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            return ASRUtils::make_RealConstant_from_r10(al, loc, truncl(rv), arg_type);
        }
        double rv = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
        ASRUtils::ASRBuilder b(al, loc);
        return b.f_t(std::trunc(rv), arg_type);
    }

    static inline ASR::expr_t* instantiate_Aint(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_aint_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("a", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);

        // int(a, 8) is undefined for |a| >= 2**63, inf and NaN; aint(a) is a itself there
        body.push_back(al, b.If(b.Lt(b.CallIntrinsic(scope, {arg_types[0]}, {args[0]},
                arg_types[0], 0, Abs::instantiate_Abs), b.f_t(9223372036854775808.0, arg_types[0])), {
            b.Assignment(result, b.i2r_t(b.r2i_t(args[0], int64), return_type))
        }, {
            b.Assignment(result, b.r2r_t(args[0], return_type))
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

}  // namespace Aint

namespace Anint {

    static ASR::expr_t *eval_Anint(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        // Rounded in the precision of the argument, then converted to the
        // result kind
        if (kind == 16) {
            return ASRUtils::make_RealConstant_from_r16(al, loc, ASRUtils::real16_round_half_away(ASRUtils::real_expr_get_r16(args[0])), arg_type);
        }
        // Kind 10 stores a pointer in m_r, not the numeric value.
        if (kind == 10) {
            long double rv = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            return ASRUtils::make_RealConstant_from_r10(al, loc, roundl(rv), arg_type);
        }
        double rv = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
        ASRUtils::ASRBuilder b(al, loc);
        return b.f_t(std::round(rv), arg_type);
    }

    static inline ASR::expr_t* instantiate_Anint(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_anint_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("a", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        // The type of the argument, so that a result of another kind is rounded only once
        auto t = declare("t", arg_types[0], Local);
        /*
        * t = aint(a)
        * if (abs(a - t) >= 0.5) then   ! a - t is exact, a + 0.5 is not
        *     if (a > 0) then
        *         t = t + 1
        *     else
        *         t = t - 1
        *     end if
        * end if
        * r = t
        */
        body.push_back(al, b.Assignment(t, b.CallIntrinsic(scope, {arg_types[0]}, {args[0]},
            arg_types[0], 0, Aint::instantiate_Aint)));
        body.push_back(al, b.If(b.GtE(b.CallIntrinsic(scope, {arg_types[0]}, {b.Sub(args[0], t)},
                arg_types[0], 0, Abs::instantiate_Abs), b.f_t(0.5, arg_types[0])), {
            b.If(b.Gt(args[0], b.f_t(0, arg_types[0])), {
                b.Assignment(t, b.Add(t, b.f_t(1, arg_types[0])))
            }, {
                b.Assignment(t, b.Sub(t, b.f_t(1, arg_types[0])))
            })
        }, {}));
        body.push_back(al, b.Assignment(result, b.r2r_t(t, return_type)));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

}  // namespace Anint

namespace Nint {

    static ASR::expr_t *eval_Nint(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
        if (kind == 16) {
            int arg_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
            lf_float128 v128 = arg_kind == 16
                ? ASRUtils::real_expr_get_r16(args[0])
                : arg_kind == 10
                ? _lfortran_f128_from_long_double(ASRUtils::real_constant_get_r10(ASR::down_cast<ASR::RealConstant_t>(args[0])))
                : _lfortran_f128_from_double(ASRUtils::real_constant_get_double(ASR::down_cast<ASR::RealConstant_t>(args[0])));
            lf_float128 r128 = ASRUtils::real16_round_half_away(v128);
            lf_float128 p127 = ASRUtils::real16_pow2(127);
            if (!ASRUtils::real16_is_finite(r128) || _lfortran_f128_cmp(r128, _lfortran_f128_neg(p127)) < 0 || _lfortran_f128_cmp(r128, p127) >= 0) {
                diag.semantic_error_label("Result of `nint` overflows its kind(16)", {loc}, "");
                return nullptr;
            }
            return ASRUtils::make_IntegerConstant_i16(al, loc, lf_i128_from_f128(r128), arg_type);
        }
        if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0])) == 16) {
            int64_t near_int;
            if (!ASRUtils::real16_integral_to_int64(
                    ASRUtils::real16_round_half_away(ASRUtils::real_expr_get_r16(args[0])), near_int)
                    || !ASRUtils::int64_fits_integer_kind(near_int, kind)) {
                diag.semantic_error_label("Result of `nint` overflows its kind(" + std::to_string(kind) + ")", {loc}, "");
                return nullptr;
            }
            return make_ConstantWithType(make_IntegerConstant_t, near_int, arg_type, loc);
        }
        // Kind 10 stores a pointer in m_r: round in long double, not double
        if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0])) == 10) {
            int64_t near_int;
            if (!ASRUtils::real10_integral_to_int64(roundl(ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[0]))), near_int)
                    || !ASRUtils::int64_fits_integer_kind(near_int, kind)) {
                diag.semantic_error_label("Result of `nint` overflows its kind(" + std::to_string(kind) + ")", {loc}, "");
                return nullptr;
            }
            return make_ConstantWithType(make_IntegerConstant_t, near_int, arg_type, loc);
        }
        double rv = ASRUtils::real_constant_get_double(
            ASR::down_cast<ASR::RealConstant_t>(args[0]));
        double near_integer = std::round(rv);

        if (kind == 4) {
            if (near_integer < static_cast<double>(std::numeric_limits<int32_t>::min()) ||
                near_integer > static_cast<double>(std::numeric_limits<int32_t>::max())) {
                diag.semantic_error_label("Result of `nint` overflows its kind(" + std::to_string(kind) + ")", {loc}, "");
            }
        } else if (kind == 8) {
            if (near_integer < static_cast<double>(std::numeric_limits<int64_t>::min()) ||
                near_integer > static_cast<double>(std::numeric_limits<int64_t>::max())) {
                diag.semantic_error_label("Result of `nint` overflows its kind(" + std::to_string(kind) + ")", {loc}, "");
            }
        } else {
            diag.semantic_error_label("Unsupported integer kind", {loc}, "");
        }

        int64_t result = int64_t(near_integer);
        return make_ConstantWithType(make_IntegerConstant_t, result, arg_type, loc);
    }

    static inline ASR::expr_t* instantiate_Nint(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_nint_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = nint(x)
        * r = int(anint(x))
        */
        body.push_back(al,b.Assignment(result, b.r2i_t(b.CallIntrinsic(scope, {arg_types[0]}, {args[0]}, arg_types[0], 0, Anint::instantiate_Anint), return_type)));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }
} // namespace Nint

namespace Idnint {

    static ASR::expr_t *eval_Idnint(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        LCOMPILERS_ASSERT(ASRUtils::extract_kind_from_ttype_t(expr_type(args[0])) == 8);
        double rv = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
        double near_integer = std::round(rv);

        if (near_integer < static_cast<double>(std::numeric_limits<int32_t>::min()) ||
            near_integer > static_cast<double>(std::numeric_limits<int32_t>::max())) {
            diag.semantic_error_label("Result of `idnint` overflows its kind 4", {loc}, "");
        }

        int32_t result = int32_t(near_integer);
        return make_ConstantWithType(make_IntegerConstant_t, result, arg_type, loc);
    }

    static inline ASR::expr_t* instantiate_Idnint(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_idnint_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        LCOMPILERS_ASSERT(ASRUtils::extract_kind_from_ttype_t(arg_types[0]) == 8);
        /*
        * r = idnint(x)
        * r = int(anint(x))
        */
        body.push_back(al,b.Assignment(result, b.r2i_t(b.CallIntrinsic(scope, {arg_types[0]}, {args[0]}, arg_types[0], 0, Anint::instantiate_Anint), return_type)));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }
} // namespace Idnint

namespace Logical {

    static ASR::expr_t *eval_Logical(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        bool result = ASR::down_cast<ASR::LogicalConstant_t>(args[0])->m_value;
        return make_ConstantWithType(make_LogicalConstant_t, result, arg_type, loc);
    }

    static inline ASR::expr_t* instantiate_Logical(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_logical_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        body.push_back(al, b.Assignment(result,
            CastingUtil::perform_casting(args[0], return_type, al, loc)));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }
} // namespace Logical

namespace Floor {

    static ASR::expr_t *eval_Floor(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int kind = ASRUtils::extract_kind_from_ttype_t(t1);
        if (kind == 16) {
            int arg_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
            lf_float128 v128 = arg_kind == 16
                ? ASRUtils::real_expr_get_r16(args[0])
                : arg_kind == 10
                ? _lfortran_f128_from_long_double(ASRUtils::real_constant_get_r10(ASR::down_cast<ASR::RealConstant_t>(args[0])))
                : _lfortran_f128_from_double(ASRUtils::real_constant_get_double(ASR::down_cast<ASR::RealConstant_t>(args[0])));
            lf_float128 f128 = _lfortran_f128_floor(v128);
            lf_float128 p127 = ASRUtils::real16_pow2(127);
            if (!ASRUtils::real16_is_finite(f128) || _lfortran_f128_cmp(f128, _lfortran_f128_neg(p127)) < 0 || _lfortran_f128_cmp(f128, p127) >= 0) {
                diag.semantic_error_label("Result of `floor` overflows its kind(16)", {loc}, "");
                return nullptr;
            }
            return ASRUtils::make_IntegerConstant_i16(al, loc, lf_i128_from_f128(f128), t1);
        }
        if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0])) == 16) {
            int64_t floored;
            if (!ASRUtils::real16_integral_to_int64(_lfortran_f128_floor(ASRUtils::real_expr_get_r16(args[0])), floored)
                    || !ASRUtils::int64_fits_integer_kind(floored, kind)) {
                diag.semantic_error_label("Result of `floor` overflows its kind(" + std::to_string(kind) + ")", {loc}, "");
                return nullptr;
            }
            return make_ConstantWithType(make_IntegerConstant_t, floored, t1, loc);
        }
        // Kind 10 stores a pointer in m_r: round in long double, not double
        if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0])) == 10) {
            int64_t floored;
            if (!ASRUtils::real10_integral_to_int64(floorl(ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[0]))), floored)
                    || !ASRUtils::int64_fits_integer_kind(floored, kind)) {
                diag.semantic_error_label("Result of `floor` overflows its kind(" + std::to_string(kind) + ")", {loc}, "");
                return nullptr;
            }
            return make_ConstantWithType(make_IntegerConstant_t, floored, t1, loc);
        }
        float val = static_cast<float>(ASRUtils::real_constant_get_double(
            ASR::down_cast<ASR::RealConstant_t>(args[0])));
        int64_t result = int64_t(val);
        if(val<=0.0 && val!=result) {
            result = result-1;
        }
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Floor(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_floor_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = floor(x)
        * r = int(x)
        * if(x <= 0.00 && x != r){
        *  r = int(x) - 1
        * }
        */
        body.push_back(al, b.Assignment(result, b.r2i_t(args[0], return_type)));
        body.push_back(al, b.If(b.And(b.LtE(args[0], b.f_t(0, arg_types[0])), b.NotEq(b.i2r_t(b.r2i_t(args[0], return_type), arg_types[0]), args[0])),
        {
            b.Assignment(result, b.Sub(b.r2i_t(args[0], return_type), b.i_t(1, return_type)))
        }, {}));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);

    }
    static inline ASR::expr_t* FLOOR(ASRBuilder &b, ASR::expr_t* x, ASR::ttype_t* t, SymbolTable* scope) {
        return b.CallIntrinsic(scope, {expr_type(x)}, {x}, t, 0, Floor::instantiate_Floor);
    }

} // namespace Floor

namespace Ceiling {

    static ASR::expr_t *eval_Ceiling(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int kind = ASRUtils::extract_kind_from_ttype_t(t1);
        if (kind == 16) {
            int arg_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
            lf_float128 v128 = arg_kind == 16
                ? ASRUtils::real_expr_get_r16(args[0])
                : arg_kind == 10
                ? _lfortran_f128_from_long_double(ASRUtils::real_constant_get_r10(ASR::down_cast<ASR::RealConstant_t>(args[0])))
                : _lfortran_f128_from_double(ASRUtils::real_constant_get_double(ASR::down_cast<ASR::RealConstant_t>(args[0])));
            lf_float128 c128 = _lfortran_f128_ceiling(v128);
            lf_float128 p127 = ASRUtils::real16_pow2(127);
            if (!ASRUtils::real16_is_finite(c128) || _lfortran_f128_cmp(c128, _lfortran_f128_neg(p127)) < 0 || _lfortran_f128_cmp(c128, p127) >= 0) {
                diag.semantic_error_label("Result of `ceiling` overflows its kind(16)", {loc}, "");
                return nullptr;
            }
            return ASRUtils::make_IntegerConstant_i16(al, loc, lf_i128_from_f128(c128), t1);
        }
        if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0])) == 16) {
            int64_t ceiled;
            if (!ASRUtils::real16_integral_to_int64(_lfortran_f128_ceiling(ASRUtils::real_expr_get_r16(args[0])), ceiled)
                    || !ASRUtils::int64_fits_integer_kind(ceiled, kind)) {
                diag.semantic_error_label("Result of `ceiling` overflows its kind(" + std::to_string(kind) + ")", {loc}, "");
                return nullptr;
            }
            return make_ConstantWithType(make_IntegerConstant_t, ceiled, t1, loc);
        }
        // Kind 10 stores a pointer in m_r: round in long double, not double
        if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0])) == 10) {
            int64_t ceiled;
            if (!ASRUtils::real10_integral_to_int64(ceill(ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[0]))), ceiled)
                    || !ASRUtils::int64_fits_integer_kind(ceiled, kind)) {
                diag.semantic_error_label("Result of `ceiling` overflows its kind(" + std::to_string(kind) + ")", {loc}, "");
                return nullptr;
            }
            return make_ConstantWithType(make_IntegerConstant_t, ceiled, t1, loc);
        }
        double val = ASRUtils::real_constant_get_double(
            ASR::down_cast<ASR::RealConstant_t>(args[0]));
        double difference = val - double(int(val));
        int64_t result;
        if (difference == 0.0) {
            result = int(val);
        } else if(val <= 0.0){
            result = int(val);
        } else{
            result = int(val) + 1;
        }
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Ceiling(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_ceiling_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = Ceiling(x)
        * if(x >= 0.00){
        *   if(x == int(x)){
        *       r = int(x)
        *   } else {
        *       r = int(x) + 1
        *   }
        * } else {
        *   r = int(x)
        * }
        */
        body.push_back(al, b.If(b.GtE(args[0], b.f_t(0, arg_types[0])),
        {
            b.If(b.Eq(args[0],
                b.i2r_t(b.r2i_t(args[0], return_type), arg_types[0])
                ),
            {
                b.Assignment(result, b.r2i_t(args[0], return_type))
            }, {
                b.Assignment(result, b.Add(b.r2i_t(args[0], return_type), b.i_t(1, return_type)))
            })
        }, {
            b.Assignment(result, b.r2i_t(args[0], return_type))
        }));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);

    }

} // namespace Ceiling

namespace Dim {

    static ASR::expr_t *eval_Dim(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        if (is_real(*t1)) {
            int kind = ASRUtils::extract_kind_from_ttype_t(t1);
            if (kind == 16) {
                lf_float128 a = ASRUtils::real_expr_get_r16(args[0]);
                lf_float128 b = ASRUtils::real_expr_get_r16(args[1]);
                return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_cmp(a, b) > 0 ? _lfortran_f128_sub(a, b)
                    : _lfortran_f128_from_double(0.0), t1);
            }
            // Kind 10 stores a pointer in m_r, not the numeric value.
            if (kind == 10) {
                long double a = ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[0]));
                long double b = ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[1]));
                long double result = (a > b) ? (a - b) : 0.0L;
                return ASRUtils::make_RealConstant_r10(al, loc, result, t1);
            }
            double a = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            double b = ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r;
            double result;
            double zero = 0.0;
            if (a > b) {
                result = a - b;
            } else {
                result = zero;
            }
            return ASRUtils::make_RealConstant_util(al, loc, result, t1);
        }
        LCOMPILERS_ASSERT(is_integer(*t1));
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            lf_int128 a = ASRUtils::extract_int128_value(args[0]);
            lf_int128 b = ASRUtils::extract_int128_value(args[1]);
            lf_int128 res = lf_i128_cmp(a, b) > 0 ? lf_i128_sub(a, b) : lf_i128_zero();
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        }
        int64_t a = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t b = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
        int64_t result;
        if (a > b) {
            result = a - b;
        } else {
            result = 0;
        }
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Dim(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_dim_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = Dim(x)
        * if (x > y) {
        *   r = x - y
        * } else {
        *   r = 0
        * }
        */
        if (is_real(*arg_types[0])) {
            body.push_back(al, b.If(b.Gt(args[0], b.r2r_t(args[1], arg_types[0])), {
                b.Assignment(result, b.Sub(args[0], b.r2r_t(args[1], arg_types[0])))
            }, {
                b.Assignment(result, b.f_t(0.0, arg_types[0]))
            }));
        } else {
            body.push_back(al, b.If(b.Gt(args[0], b.i2i_t(args[1], arg_types[0])), {
                b.Assignment(result, b.Sub(args[0], b.i2i_t(args[1], arg_types[0])))
            }, {
                b.Assignment(result, b.i_t(0, arg_types[0]))
            }));
        }

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);

    }

} // namespace Dim

namespace Sqrt {

    static ASR::expr_t *eval_Sqrt(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        ASRUtils::ASRBuilder b(al, loc);
        if (is_real(*arg_type) && ASRUtils::extract_kind_from_ttype_t(arg_type) == 16) {
            lf_float128 val = ASRUtils::real_constant_get_r16(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            if (_lfortran_f128_cmp(val, _lfortran_f128_from_double(0.0)) < 0) {
                append_error(diag, "Argument of `sqrt` has a negative argument", loc);
                return nullptr;
            }
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_sqrt(val), arg_type);
        } else if (is_real(*arg_type) &&
                ASRUtils::extract_kind_from_ttype_t(arg_type) == 10) {
            // Kind 10 stores a pointer in m_r. Reading it as a double folds
            // sqrt(2.0_10) to a denormal that prints as zero.
            long double val = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            if (val < 0.0L) {
                append_error(diag, "Argument of `sqrt` has a negative argument", loc);
                return nullptr;
            }
            return ASRUtils::make_RealConstant_r10(al, loc, std::sqrt(val), arg_type);
        } else if (is_real(*arg_type)) {
            double val = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            if (val < 0.0) {
                append_error(diag, "Argument of `sqrt` has a negative argument", loc);
                return nullptr;
            }
            return b.f_t(std::sqrt(val), arg_type);
        } else {
            lf_complex128 c16;
            if( ASRUtils::extract_complex_r16(args[0], c16) ) {
                return ASRUtils::make_ComplexConstant_c128(al, loc,
                    lf_c128_sqrt(c16), arg_type);
            }
            std::complex<long double> c10;
            if( ASRUtils::extract_complex_r10(args[0], c10) ) {
                return ASRUtils::make_ComplexConstant_r10(al, loc,
                    std::sqrt(c10), arg_type);
            }
            std::complex<double> crv;
            if( ASRUtils::extract_value(args[0], crv) ) {
                std::complex<double> val = std::sqrt(crv);
                return ASRUtils::EXPR(ASRUtils::make_ComplexConstant_util(
                    al, loc, val.real(), val.imag(), arg_type));
            } else {
                return nullptr;
            }
        }
    }

    static inline ASR::expr_t* instantiate_Sqrt(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id, int index_kind) {
        ASR::ttype_t* arg_type = arg_types[0];
        if (is_real(*arg_type)) {
            return EXPR(ASR::make_RealSqrt_t(al, loc,
                new_args[0].m_value, return_type, nullptr));
        } else {
            return UnaryIntrinsicFunction::instantiate_functions(al, loc, scope,
                "sqrt", arg_type, return_type, new_args, overload_id, index_kind);
        }
    }

}  // namespace Sqrt

// Calls a binary128 runtime routine of lfortran_intrinsics.c that takes its
// inputs by reference and writes `result` through its last argument.
static inline void call_real16_runtime(Allocator &al, const Location &loc,
        SymbolTable *fn_symtab, SetChar &dep, Vec<ASR::stmt_t*> &body,
        ASRBuilder &b, const std::string &c_name,
        const std::vector<ASR::expr_t*> &inputs, ASR::expr_t *result) {
    SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
    Vec<ASR::expr_t*> args_1;
    args_1.reserve(al, inputs.size() + 1);
    Vec<ASR::call_arg_t> call_args;
    call_args.reserve(al, inputs.size() + 1);
    for (size_t i = 0; i < inputs.size(); i++) {
        args_1.push_back(al, b.Variable(fn_symtab_1, "a" + std::to_string(i),
            ASRUtils::expr_type(inputs[i]), ASR::intentType::In, nullptr,
            ASR::abiType::BindC, false));
        ASR::call_arg_t call_arg; call_arg.loc = loc; call_arg.m_value = inputs[i];
        call_args.push_back(al, call_arg);
    }
    args_1.push_back(al, b.Variable(fn_symtab_1, "r", ASRUtils::expr_type(result),
        ASR::intentType::Out, nullptr, ASR::abiType::BindC, false));
    ASR::call_arg_t result_arg; result_arg.loc = loc; result_arg.m_value = result;
    call_args.push_back(al, result_arg);
    SetChar dep_1; dep_1.reserve(al, 1);
    Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 1);
    ASR::symbol_t *c_sym = make_Function_Without_ReturnVar_t(c_name, fn_symtab_1,
        dep_1, args_1, body_1, ASR::abiType::BindC, ASR::deftypeType::Interface,
        s2c(al, c_name));
    fn_symtab->add_symbol(c_name, c_sym);
    dep.push_back(al, s2c(al, c_name));
    body.push_back(al, b.SubroutineCall(c_sym, call_args));
}

namespace Exponent {

    static ASR::expr_t* eval_Exponent(Allocator& al, const Location& loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        ASR::ttype_t* argument_type = expr_type(args[0]);
        int32_t kind = extract_kind_from_ttype_t(argument_type);

        if (kind == 16) {
            lf_float128 x = ASRUtils::real_expr_get_r16(args[0]);
            if (!ASRUtils::real16_is_finite(x)) {
                return make_ConstantWithType(make_IntegerConstant_t,
                    std::numeric_limits<int32_t>::max(), arg_type, loc);
            }
            if (ASRUtils::real16_is_zero(x)) {
                return make_ConstantWithType(make_IntegerConstant_t, 0, arg_type, loc);
            }
            lf_float128 fraction;
            int exponent;
            ASRUtils::real16_frexp(x, fraction, exponent);
            return make_ConstantWithType(make_IntegerConstant_t, exponent, arg_type, loc);
        }
        if (kind == 4) {
            float x = static_cast<float>(ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r);
            if (x == 0.0f) {
                return make_ConstantWithType(make_IntegerConstant_t, 0, arg_type, loc);
            }
            if (!std::isfinite(x)) {
                return make_ConstantWithType(make_IntegerConstant_t,
                    std::numeric_limits<int32_t>::max(), arg_type, loc);
            }
            int exponent = 0;
            std::frexp(x, &exponent);
            return make_ConstantWithType(make_IntegerConstant_t, exponent, arg_type, loc);
        }
        else if (kind == 8) {
            double x = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            if (x == 0.0) {
                return make_ConstantWithType(make_IntegerConstant_t, 0, arg_type, loc);
            }
            if (!std::isfinite(x)) {
                return make_ConstantWithType(make_IntegerConstant_t,
                    std::numeric_limits<int32_t>::max(), arg_type, loc);
            }
            int exponent = 0;
            std::frexp(x, &exponent);
            return make_ConstantWithType(make_IntegerConstant_t, exponent, arg_type, loc);
        }
        return nullptr;
    }


    static inline ASR::expr_t* instantiate_Exponent(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompiler_optimization_exponent_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        int32_t kind = extract_kind_from_ttype_t(arg_types[0]);
        if (kind == 16) {
            call_real16_runtime(al, loc, fn_symtab, dep, body, b,
                "_lfortran_exponent_f128", {args[0]}, result);
            ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, f_sym);
            return b.Call(f_sym, new_args, return_type, nullptr);
        }
        if (kind == 8) {
            ASR::expr_t *exp_bits = declare("exp_bits", int64, Local);
            ASR::expr_t *x_norm = declare("x_norm", arg_types[0], Local);
            body.push_back(al, b.If(b.Eq(args[0], b.f_t(0.0, arg_types[0])), {
                b.Assignment(result, b.i32(0))
            }, {
                b.Assignment(exp_bits, b.And(b.BitRshift(ASRUtils::EXPR(ASR::make_BitCast_t(al, loc, args[0], b.i64(0), nullptr, int64, nullptr)),
                    b.i64(52), int64), b.i64(0x7FF))),
                b.If(b.Eq(exp_bits, b.i64(0x7FF)), {
                    b.Assignment(result, b.i32(std::numeric_limits<int32_t>::max()))
                }, {
                    b.If(b.Eq(exp_bits, b.i64(0)), {
                        b.Assignment(x_norm, b.Mul(args[0], b.f_t(18014398509481984.0, arg_types[0]))),
                        b.Assignment(exp_bits, b.And(b.BitRshift(ASRUtils::EXPR(ASR::make_BitCast_t(al, loc, x_norm, b.i64(0), nullptr, int64, nullptr)),
                            b.i64(52), int64), b.i64(0x7FF))),
                        b.Assignment(result, b.i2i_t(b.Sub(exp_bits, b.i64(1076)), int32))
                    }, {
                        b.Assignment(result, b.i2i_t(b.Sub(exp_bits, b.i64(1022)), int32))
                    })
                })
            }));
#if !defined(__APPLE__)
        } else if (kind == 10) {
            // x87 binary80. The exponent is the low 15 bits of the 16-bit
            // word after the 64-bit significand, not the binary32 or
            // binary64 field. _lfortran_exponent_f80 reads those bits.
            std::string c_name = "_lfortran_exponent_f80";
            SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
            Vec<ASR::expr_t*> args_1;
            args_1.reserve(al, 1);
            args_1.push_back(al, b.Variable(fn_symtab_1, "x", arg_types[0],
                ASR::intentType::In, nullptr, ASR::abiType::BindC, false));
            ASR::expr_t *return_var_1 = b.Variable(fn_symtab_1, c_name,
                int32, ASRUtils::intent_return_var, nullptr, ASR::abiType::BindC, false);
            SetChar dep_1; dep_1.reserve(al, 1);
            Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 1);
            ASR::symbol_t *c_sym = make_ASR_Function_t(c_name, fn_symtab_1, dep_1, args_1,
                body_1, return_var_1, ASR::abiType::BindC, ASR::deftypeType::Interface,
                s2c(al, c_name));
            fn_symtab->add_symbol(c_name, c_sym);
            dep.push_back(al, s2c(al, c_name));
            Vec<ASR::expr_t*> call_args;
            call_args.reserve(al, 1);
            call_args.push_back(al, args[0]);
            body.push_back(al, b.Assignment(result, b.Call(c_sym, call_args, int32)));
#endif
        } else {
            ASR::expr_t *exp_bits = declare("exp_bits", int32, Local);
            ASR::expr_t *x_norm = declare("x_norm", arg_types[0], Local);
            body.push_back(al, b.If(b.Eq(args[0], b.f_t(0.0, arg_types[0])), {
                b.Assignment(result, b.i32(0))
            }, {
                b.Assignment(exp_bits, b.And(b.BitRshift(ASRUtils::EXPR(ASR::make_BitCast_t(al, loc, args[0], b.i32(0), nullptr, int32, nullptr)),
                    b.i32(23), int32), b.i32(0x0FF))),
                b.If(b.Eq(exp_bits, b.i32(0x0FF)), {
                    b.Assignment(result, b.i32(std::numeric_limits<int32_t>::max()))
                }, {
                    b.If(b.Eq(exp_bits, b.i32(0)), {
                        b.Assignment(x_norm, b.Mul(args[0], b.f_t(33554432.0, arg_types[0]))),
                        b.Assignment(exp_bits, b.And(b.BitRshift(ASRUtils::EXPR(ASR::make_BitCast_t(al, loc, x_norm, b.i32(0), nullptr, int32, nullptr)),
                            b.i32(23), int32), b.i32(0x0FF))),
                        b.Assignment(result, b.Sub(exp_bits, b.i32(151)))
                    }, {
                        b.Assignment(result, b.Sub(exp_bits, b.i32(126)))
                    })
                })
            }));
        }

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }
}  // namespace Exponent

namespace Fraction {
    static ASR::expr_t *eval_Fraction(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::ttype_t* argument_type = expr_type(args[0]);
        int32_t kind = extract_kind_from_ttype_t(argument_type);
        if (kind == 16) {
            lf_float128 x = ASRUtils::real_expr_get_r16(args[0]);
            if (!ASRUtils::real16_is_finite(x)) {
                return nullptr;
            }
            if (ASRUtils::real16_is_zero(x)) {
                return ASRUtils::make_RealConstant_r16(al, loc, x, arg_type);
            }
            lf_float128 fraction;
            int exponent;
            ASRUtils::real16_frexp(x, fraction, exponent);
            return ASRUtils::make_RealConstant_r16(al, loc, fraction, arg_type);
        }
        if (kind == 4) {
            float x = static_cast<float>(ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r);
            if (!std::isfinite(x)) {
                return nullptr;
            }
            if (x == 0.0f) {
                return ASRUtils::make_RealConstant_util(al, loc, x, arg_type);
            }
            int exponent = 0;
            float result = std::frexp(x, &exponent);
            return ASRUtils::make_RealConstant_util(al, loc, result, arg_type);
        }
        else if (kind == 8) {
            double x = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            if (!std::isfinite(x)) {
                return nullptr;
            }
            if (x == 0.0) {
                return ASRUtils::make_RealConstant_util(al, loc, x, arg_type);
            }
            int exponent = 0;
            double result = std::frexp(x, &exponent);
            return ASRUtils::make_RealConstant_util(al, loc, result, arg_type);
        }
        return nullptr;
    }

    static inline ASR::expr_t* instantiate_Fraction(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_fraction_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        if (ASRUtils::extract_kind_from_ttype_t(arg_types[0]) == 16) {
            call_real16_runtime(al, loc, fn_symtab, dep, body, b,
                "_lfortran_fraction_f128", {args[0]}, result);
            ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, f_sym);
            return b.Call(f_sym, new_args, return_type, nullptr);
        }
        /*
        * r = fraction(x)
        * r = scale(x, -exponent(x))
        */
        ASR::expr_t *exp_x = declare("exp_x", int32, Local);
        ASR::expr_t* func_call_exponent = b.CallIntrinsic(scope, {arg_types[0]}, {args[0]}, int32, 0, Exponent::instantiate_Exponent);
        ASR::expr_t* func_call_scale = b.CallIntrinsic(scope, {arg_types[0], int32}, {args[0], b.Sub(b.i32(0), exp_x)}, return_type, 0, Scale::instantiate_Scale);
        body.push_back(al, b.If(b.Eq(args[0], b.f_t(0.0, arg_types[0])), {
            b.Assignment(result, args[0])
        }, {
            b.Assignment(exp_x, func_call_exponent),
            b.If(b.Eq(exp_x, b.i32(std::numeric_limits<int32_t>::max())), {
                b.Assignment(result, b.Sub(args[0], args[0]))
            }, {
                b.Assignment(result, func_call_scale)
            })
        }));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args, body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }
}  // namespace Fraction

namespace SetExponent {
    static ASR::expr_t *eval_SetExponent(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::ttype_t* argument_type = expr_type(args[0]);
        int32_t kind = extract_kind_from_ttype_t(argument_type);
        int64_t I = 0;
        if (!ASRUtils::extract_int64_from_constant(args[1], I)) {
            return nullptr;
        }
        if (kind == 16) {
            lf_float128 x = ASRUtils::real_expr_get_r16(args[0]);
            if (!ASRUtils::real16_is_finite(x) || I < -16382 || I > 16383) {
                return nullptr;
            }
            if (ASRUtils::real16_is_zero(x)) {
                return ASRUtils::make_RealConstant_r16(al, loc, x, arg_type);
            }
            lf_float128 fraction;
            int exponent;
            ASRUtils::real16_frexp(x, fraction, exponent);
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_mul(fraction,
                ASRUtils::real16_pow2(static_cast<int>(I))), arg_type);
        }
        if (kind == 4) {
            float x = static_cast<float>(ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r);
            if (!std::isfinite(x)) {
                return nullptr;
            }
            if (x == 0.0f) {
                return ASRUtils::make_RealConstant_util(al, loc, x, arg_type);
            }
            int exponent = 0;
            float frac = std::frexp(x, &exponent);
            int clamped_I = (I > 100000) ? 100000 : ((I < -100000) ? -100000 : static_cast<int>(I));
            float result = std::ldexp(frac, clamped_I);
            return ASRUtils::make_RealConstant_util(al, loc, result, arg_type);
        }
        else if (kind == 8) {
            double x = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            if (!std::isfinite(x)) {
                return nullptr;
            }
            if (x == 0.0) {
                return ASRUtils::make_RealConstant_util(al, loc, x, arg_type);
            }
            int exponent = 0;
            double frac = std::frexp(x, &exponent);
            int clamped_I = (I > 100000) ? 100000 : ((I < -100000) ? -100000 : static_cast<int>(I));
            double result = std::ldexp(frac, clamped_I);
            return ASRUtils::make_RealConstant_util(al, loc, result, arg_type);
        }
        return nullptr;
    }

    static inline ASR::expr_t* instantiate_SetExponent(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        std::string se_suffix = type_to_str_python_expr(arg_types[0], new_args[0].m_value);
        if (ASRUtils::extract_kind_from_ttype_t(arg_types[1]) != 4) {
            se_suffix += "_" + type_to_str_python_expr(arg_types[1], new_args[1].m_value);
        }
        declare_basic_variables("_lcompilers_setexponent_" + se_suffix);
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("i", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);

        if (ASRUtils::extract_kind_from_ttype_t(arg_types[0]) == 16) {
            ASR::expr_t *i64 = declare("i64", int64, Local);
            body.push_back(al, b.Assignment(i64, b.i2i_t(args[1], int64)));
            call_real16_runtime(al, loc, fn_symtab, dep, body, b,
                "_lfortran_set_exponent_f128", {args[0], i64}, result);
            ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, f_sym);
            return b.Call(f_sym, new_args, return_type, nullptr);
        }
        /*
        * r = set_exponent(x, I)
        * r = scale(fraction(x), I)
        */
        ASR::expr_t* func_call_fraction = b.CallIntrinsic(scope, {arg_types[0]}, {args[0]}, return_type, 0, Fraction::instantiate_Fraction);
        ASR::expr_t* func_call_scale = b.CallIntrinsic(scope, {return_type, arg_types[1]}, {func_call_fraction, args[1]}, return_type, 0, Scale::instantiate_Scale);
        body.push_back(al, b.Assignment(result, func_call_scale));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args, body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }
}  // namespace SetExponent

namespace Sngl {

    static ASR::expr_t *eval_Sngl(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASRUtils::ASRBuilder b(al, loc);
        double val = ASRUtils::real_constant_get_double(
            ASR::down_cast<ASR::RealConstant_t>(expr_value(args[0])));
        return b.f_t(val, arg_type);
    }

    static inline ASR::expr_t* instantiate_Sngl(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_sngl_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("a", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        // The result kind is the default real kind, not always real32.
        body.push_back(al, b.Assignment(result,
            b.r2r_t(args[0], ASRUtils::extract_type(return_type))));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

}  // namespace Sngl

namespace Dble {

    // DBLE(A) is an elemental value of the default double kind. A same-kind
    // argument is not returned and is not a same-kind cast: that cast does
    // not copy, so the call would alias a modifiable actual.
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x,
            diag::Diagnostics& diagnostics) {
        if (x.n_args == 1) {
            ASRUtils::require_impl(x.m_overload_id == 0,
                "Overload Id for Dble expected to be 0, found "
                    + std::to_string(x.m_overload_id),
                x.base.base.loc, diagnostics);
            ASRUtils::require_impl(is_real(*ASRUtils::expr_type(x.m_args[0])),
                "Unexpected args, Dble expects (real) as arguments",
                x.base.base.loc, diagnostics);
        } else {
            ASRUtils::require_impl(false,
                "Unexpected number of args, Dble takes 1 arguments, found "
                    + std::to_string(x.n_args),
                x.base.base.loc, diagnostics);
        }
    }

    static ASR::expr_t *eval_Dble(Allocator &al, const Location &loc,
            ASR::ttype_t *return_type, Vec<ASR::expr_t*> &args,
            diag::Diagnostics& /*diag*/) {
        if (args.n != 1 || args[0] == nullptr) {
            return nullptr;
        }
        ASR::expr_t *arg = expr_value(args[0]);
        if (arg == nullptr) {
            return nullptr;
        }
        ASR::ttype_t *elem = type_get_past_array(return_type);
        if (ASR::is_a<ASR::RealConstant_t>(*arg)) {
            if (is_array(return_type)) {
                return nullptr;
            }
            return make_RealConstant_util(al, loc, real_constant_get_double(
                ASR::down_cast<ASR::RealConstant_t>(arg)), elem);
        }
        if (!ASR::is_a<ASR::ArrayConstant_t>(*arg) || !is_array(return_type)) {
            return nullptr;
        }
        ASR::ArrayConstant_t *array = ASR::down_cast<ASR::ArrayConstant_t>(arg);
        int64_t n = get_fixed_size_of_array(array->m_type);
        if (n < 0) {
            return nullptr;
        }
        Vec<ASR::expr_t*> elements;
        elements.reserve(al, static_cast<size_t>(n));
        for (int64_t i = 0; i < n; i++) {
            ASR::expr_t *element = fetch_ArrayConstant_value(al, array, i);
            if (element == nullptr || !ASR::is_a<ASR::RealConstant_t>(*element)) {
                return nullptr;
            }
            elements.push_back(al, make_RealConstant_util(al, loc,
                real_constant_get_double(
                    ASR::down_cast<ASR::RealConstant_t>(element)), elem));
        }
        ASR::ttype_t *src_type = type_get_past_allocatable(
            type_get_past_pointer(array->m_type));
        if (!ASR::is_a<ASR::Array_t>(*src_type)) {
            return nullptr;
        }
        ASR::Array_t *src = ASR::down_cast<ASR::Array_t>(src_type);
        ASR::ttype_t *const_type = TYPE(ASR::make_Array_t(al, loc, elem,
            src->m_dims, src->n_dims,
            ASR::array_physical_typeType::FixedSizeArray,
            ASR::memory_spaceType::Global));
        void *data = nullptr;
        if (n > 0) {
            data = set_ArrayConstant_data(elements.p, elements.n, elem);
        }
        return EXPR(make_ArrayConstant_t_util(al, loc, data, const_type,
            array->m_storage_format));
    }

    static inline ASR::expr_t* instantiate_Dble(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_dble_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("a", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        // Assignment into the result copies. A same-kind RealToReal does not.
        body.push_back(al, b.Assignment(result,
            b.r2r_t(args[0], ASRUtils::extract_type(return_type))));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

    // Not used for Fortran `dble`: the frontend builds the node so the
    // result kind is default_double_kind. This keeps the id registered.
    static inline ASR::asr_t* create_Dble(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (args.size() != 1 || args[0] == nullptr
                || !is_real(*expr_type(args[0]))) {
            append_error(diag, "Unexpected args, Dble expects (real) as arguments", loc);
            return nullptr;
        }
        ASR::ttype_t *return_type = real64;
        ASR::ttype_t *arg_type = expr_type(args[0]);
        if (is_array(arg_type)) {
            ASR::dimension_t* m_dims = nullptr;
            size_t n_dims = extract_dimensions_from_ttype(arg_type, m_dims);
            return_type = make_Array_t_util(al, arg_type->base.loc, return_type,
                m_dims, n_dims, ASR::abiType::Source, false,
                ASR::array_physical_typeType::DescriptorArray);
        }
        Vec<ASR::expr_t*> m_args;
        m_args.reserve(al, 1);
        m_args.push_back(al, args[0]);
        ASR::expr_t *m_value = nullptr;
        if (all_args_evaluated(m_args)) {
            Vec<ASR::expr_t*> args_values;
            args_values.reserve(al, 1);
            args_values.push_back(al, expr_value(m_args[0]));
            m_value = eval_Dble(al, loc, return_type, args_values, diag);
        }
        return ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::Dble),
            m_args.p, m_args.n, 0, return_type, m_value);
    }

}  // namespace Dble

namespace Ifix {

    static ASR::expr_t *eval_Ifix(Allocator &al, const Location &loc,
            ASR::ttype_t* /*arg_type*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int val = static_cast<int>(ASRUtils::real_constant_get_double(
            ASR::down_cast<ASR::RealConstant_t>(expr_value(args[0]))));
        // Only the real kinds that can be the default real kind.
        LCOMPILERS_ASSERT(ASRUtils::extract_kind_from_ttype_t(expr_type(args[0])) == 4
            || ASRUtils::extract_kind_from_ttype_t(expr_type(args[0])) == 8);
        return make_ConstantWithType(make_IntegerConstant_t, val, int32, loc);
    }

    static inline ASR::expr_t* instantiate_Ifix(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_ifix_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        LCOMPILERS_ASSERT(ASRUtils::extract_kind_from_ttype_t(arg_types[0]) == 4
            || ASRUtils::extract_kind_from_ttype_t(arg_types[0]) == 8);
        fill_func_arg("a", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        body.push_back(al, b.Assignment(result, b.r2i_t(args[0], int32)));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

}  // namespace Ifix

namespace Idint {

    static ASR::expr_t *eval_Idint(Allocator &al, const Location &loc,
            ASR::ttype_t* /*arg_type*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int val = static_cast<int>(ASRUtils::real_constant_get_double(
            ASR::down_cast<ASR::RealConstant_t>(expr_value(args[0]))));
        return make_ConstantWithType(make_IntegerConstant_t, val, int32, loc);
    }

    static inline ASR::expr_t* instantiate_Idint(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_idint_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("a", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);

        body.push_back(al, b.Assignment(result, b.r2i_t(args[0], int32)));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

}

namespace FMA {

    static ASR::expr_t *eval_FMA(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_add(ASRUtils::real_expr_get_r16(args[0]),
                _lfortran_f128_mul(ASRUtils::real_expr_get_r16(args[1]), ASRUtils::real_expr_get_r16(args[2]))), t1);
        }
        double a = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
        double b = ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r;
        double c = ASR::down_cast<ASR::RealConstant_t>(args[2])->m_r;
        return ASRUtils::make_RealConstant_util(al, loc, a + b*c, t1);
    }

    static inline ASR::expr_t* instantiate_FMA(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_optimization_fma_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("a", arg_types[0]);
        fill_func_arg("b", arg_types[0]);
        fill_func_arg("c", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
         * result = a + b*c
        */
        body.push_back(al, b.Assignment(result,
        b.Add(args[0], b.Mul(args[1], args[2]))));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace FMA


namespace SignFromValue {

    static ASR::expr_t *eval_SignFromValue(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        if (is_real(*t1)) {
            if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
                lf_float128 a16 = ASRUtils::real_expr_get_r16(args[0]);
                bool negative = _lfortran_f128_cmp(ASRUtils::real_expr_get_r16(args[1]), _lfortran_f128_from_double(0.0)) < 0;
                return ASRUtils::make_RealConstant_r16(al, loc, negative ? _lfortran_f128_neg(a16) : a16, t1);
            }
            double a = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            double b = ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r;
            a = (b < 0 ? -a : a);
            return ASRUtils::make_RealConstant_util(al, loc, a, t1);
        }
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            lf_int128 a = ASRUtils::extract_int128_value(args[0]);
            lf_int128 b = ASRUtils::extract_int128_value(args[1]);
            return ASRUtils::make_IntegerConstant_i16(
                al, loc, lf_i128_is_neg(b) ? lf_i128_neg(a) : a, t1);
        }
        int64_t a = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t b = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
        a = (b < 0 ? -a : a);
        return make_ConstantWithType(make_IntegerConstant_t, a, t1, loc);

    }

    static inline ASR::expr_t* instantiate_SignFromValue(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_optimization_signfromvalue_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("a", arg_types[0]);
        fill_func_arg("b", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        elemental real(real32) function signfromvaluer32r32(a, b) result(d)
            real(real32), intent(in) :: a, b
            d = a * asignr32(1.0_real32, b)
        end function
        */
        if (is_real(*arg_types[0])) {
            body.push_back(al, b.If(b.Lt(args[1], b.f_t(0.0, arg_types[1])), {
                b.Assignment(result, b.f_neg(args[0], arg_types[0]))
            }, {
                b.Assignment(result, args[0])
            }));
        } else {
            body.push_back(al, b.If(b.Lt(args[1], b.i_t(0, arg_types[1])), {
                b.Assignment(result, b.i_neg(args[0], arg_types[0]))
            }, {
                b.Assignment(result, args[0])
            }));
        }
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace SignFromValue


namespace FlipSign {

    static ASR::expr_t *eval_FlipSign(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        lf_int128 a128 = ASRUtils::extract_int128_value(args[0]);
        bool is_odd_pos = lf_i128_eq(
            lf_i128_mod(a128, lf_i128_from_i64(2)), lf_i128_one());
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            lf_float128 b16 = ASRUtils::real_expr_get_r16(args[1]);
            return ASRUtils::make_RealConstant_r16(al, loc, is_odd_pos ? _lfortran_f128_neg(b16) : b16, t1);
        }
        double b = ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r;
        if (is_odd_pos) b = -b;
        return ASRUtils::make_RealConstant_util(al, loc, b, t1);
    }

    static inline ASR::expr_t* instantiate_FlipSign(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_optimization_flipsign_" + type_to_str_python_expr(arg_types[1], new_args[1].m_value));
        fill_func_arg("signal", arg_types[0]);
        fill_func_arg("variable", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        real(real32) function flipsigni32r32(signal, variable)
            integer(int32), intent(in) :: signal
            real(real32), intent(out) :: variable
            integer(int32) :: q
            q = signal/2
            flipsigni32r32 = variable
            if (signal - 2*q == 1 ) flipsigni32r32 = -variable
        end subroutine
        */

        body.push_back(al, b.If(b.Eq(b.Sub(args[0], b.Mul(b.i_t(2, arg_types[0]), b.Div(args[0], b.i_t(2, arg_types[0])))), b.i_t(1, arg_types[0])), {
            b.Assignment(result, b.f_neg(args[1], arg_types[1]))
        }, {
            b.Assignment(result, args[1])
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace FlipSign

namespace FloorDiv {

    static ASR::expr_t *eval_FloorDiv(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        ASR::ttype_t *type1 = ASRUtils::expr_type(args[0]);
        ASR::ttype_t *type2 = ASRUtils::expr_type(args[1]);
        bool is_real1 = is_real(*type1);
        bool is_real2 = is_real(*type2);
        bool is_int1 = is_integer(*type1);
        bool is_int2 = is_integer(*type2);
        bool is_unsigned_int1 = is_unsigned_integer(*type1);
        bool is_unsigned_int2 = is_unsigned_integer(*type2);
        bool is_logical1 = is_logical(*type1);
        bool is_logical2 = is_logical(*type2);


        if (is_int1 && is_int2) {
            if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
                lf_int128 a = ASRUtils::extract_int128_value(args[0]);
                lf_int128 b = ASRUtils::extract_int128_value(args[1]);
                if (lf_i128_is_zero(b)) {
                    append_error(diag, "Division by `0` is not allowed", loc);
                    return nullptr;
                }
                return ASRUtils::make_IntegerConstant_i16(al, loc, lf_i128_sdiv(a, b), t1);
            }
            int64_t a = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            int64_t b = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
            if (b == 0) {
                append_error(diag, "Division by `0` is not allowed", loc);
                return nullptr;
            }
            return make_ConstantWithType(make_IntegerConstant_t, a / b, t1, loc);
        } else if (is_unsigned_int1 && is_unsigned_int2) {
            int64_t a = ASR::down_cast<ASR::UnsignedIntegerConstant_t>(args[0])->m_n;
            int64_t b = ASR::down_cast<ASR::UnsignedIntegerConstant_t>(args[1])->m_n;
            if (b == 0) {
                append_error(diag, "Division by `0` is not allowed", loc);
                return nullptr;
            }
            return make_ConstantWithType(make_UnsignedIntegerConstant_t, a / b, t1, loc);
        } else if (is_logical1 && is_logical2) {
            bool a = ASR::down_cast<ASR::LogicalConstant_t>(args[0])->m_value;
            bool b = ASR::down_cast<ASR::LogicalConstant_t>(args[1])->m_value;
            if (b == 0) {
                append_error(diag, "Division by `0` is not allowed", loc);
                return nullptr;
            }
            // `b` is .true. here, so `a / b` is `a`.
            return make_ConstantWithType(make_LogicalConstant_t, a, t1, loc);
        } else if (is_real1 && is_real2) {
            if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
                lf_float128 b16 = ASRUtils::real_expr_get_r16(args[1]);
                if (_lfortran_f128_cmp(b16, _lfortran_f128_from_double(0.0)) == 0) {
                    append_error(diag, "Division by `0` is not allowed", loc);
                    return nullptr;
                }
                return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_floor(_lfortran_f128_div(ASRUtils::real_expr_get_r16(args[0]), b16)), t1);
            }
            double a = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            double b = ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r;
            if (b == 0.0) {
                append_error(diag, "Division by `0` is not allowed", loc);
                return nullptr;
            }
            double r = a / b;
            int64_t result = (int64_t)r;
            if ( r >= 0.0 || (double)result == r) {
                return ASRUtils::make_RealConstant_util(al, loc, (double)result, t1);
            }
            return ASRUtils::make_RealConstant_util(al, loc, (double)(result - 1), t1);
        }
        return nullptr;
    }

    static inline ASR::expr_t* instantiate_FloorDiv(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_optimization_floordiv_" + type_to_str_python_expr(arg_types[1], new_args[1].m_value));
        fill_func_arg("a", arg_types[0]);
        fill_func_arg("b", arg_types[1]);
        auto r = declare("r", real64, Local);
        auto tmp = declare("tmp", int64, Local);
        auto result = declare("result", return_type, ReturnVar);
        /*
        @overload
        def _lpython_floordiv(a: i32, b: i32) -> i32:
            r: f64 # f32 rounds things up and gives incorrect tmps
            tmp: i64
            result: i32
            r = float(a)/float(b)
            tmp = i64(r)
            if r < 0.0 and f64(tmp) != r:
                tmp = tmp - 1
            result = i32(tmp)
            return result
        */
        body.push_back(al, b.Assignment(r, b.Div(CastingUtil::perform_casting(args[0], real64, al, loc),
            CastingUtil::perform_casting(args[1], real64, al, loc))));
        body.push_back(al, b.Assignment(tmp, b.r2i_t(r, int64)));
        body.push_back(al, b.If(b.And(b.Lt(r, b.f_t(0.0, real64)), b.NotEq(b.i2r_t(tmp, real64), r)), {
                b.Assignment(tmp, b.Sub(tmp, b.i64(1)))
            }, {}));
        body.push_back(al, b.Assignment(result, CastingUtil::perform_casting(tmp, return_type, al, loc)));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace FloorDiv

namespace Mod {

    static ASR::expr_t *eval_Mod(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        bool is_real1 = is_real(*ASRUtils::expr_type(args[0]));
        bool is_real2 = is_real(*ASRUtils::expr_type(args[1]));
        bool is_int1 = is_integer(*ASRUtils::expr_type(args[0]));
        bool is_int2 = is_integer(*ASRUtils::expr_type(args[1]));

        if (is_int1 && is_int2) {
            if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
                lf_int128 a = ASRUtils::extract_int128_value(args[0]);
                lf_int128 b = ASRUtils::extract_int128_value(args[1]);
                if (lf_i128_is_zero(b)) {
                    return nullptr;
                }
                return ASRUtils::make_IntegerConstant_i16(al, loc, lf_i128_mod(a, b), t1);
            }
            int64_t a = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            int64_t b = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
            return make_ConstantWithType(make_IntegerConstant_t, a % b, t1, loc);
        } else if (is_real1 && is_real2) {
            int kind = ASRUtils::extract_kind_from_ttype_t(t1);
            if (kind == 16) {
                lf_float128 a16 = ASRUtils::real_expr_get_r16(args[0]);
                lf_float128 b16 = ASRUtils::real_expr_get_r16(args[1]);
                if (!ASRUtils::real16_is_finite(a16) || !ASRUtils::real16_is_finite(b16)
                        || ASRUtils::real16_is_zero(b16)) {
                    return nullptr;
                }
                return ASRUtils::make_RealConstant_r16(al, loc,
                    ASRUtils::real16_fmod(a16, b16), t1);
            }
            // Kind 10 stores a pointer in m_r, not the numeric value.
            if (kind == 10) {
                long double a = ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[0]));
                long double b = ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[1]));
                return ASRUtils::make_RealConstant_r10(al, loc, fmodl(a, b), t1);
            }
            double a = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            double b = ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r;
            return ASRUtils::make_RealConstant_util(al, loc, std::fmod(a, b), t1);
        }
        return nullptr;
    }

    static inline ASR::expr_t* instantiate_Mod(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_optimization_mod_" + type_to_str_python_expr(arg_types[1], new_args[1].m_value));
        fill_func_arg("a", arg_types[0]);
        fill_func_arg("p", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        function modi32i32(a, p) result(d)
            integer(int32), intent(in) :: a, p
            integer(int32) :: q
            q = a/p
            d = a - p*q
        end function
        */
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_types[1]);
        int kind2 = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        int upper_kind = std::max(kind, kind2);
        if (is_real(*arg_types[1])) {
            ASR::ttype_t* new_type = ASRUtils::TYPE(ASR::make_Real_t(al, loc, upper_kind));
            ASR::expr_t* arg0 = b.r2r_t(args[0], new_type);
            ASR::expr_t* arg1 = b.r2r_t(args[1], new_type);

            if (upper_kind != 16) {
                // The remainder of two floating-point numbers is exactly
                // representable, so the C library `fmod` is exact, while
                // `a - p*int(a/p)` rounds twice and overflows for large quotients.
                std::string c_func_name = real_c_func_name("fmod", new_type);
                Vec<ASR::ttype_t*> c_arg_types;
                c_arg_types.reserve(al, 2);
                c_arg_types.push_back(al, new_type);
                c_arg_types.push_back(al, new_type);
                ASR::symbol_t *c_sym = b.create_c_func(c_func_name, fn_symtab, new_type, 2, c_arg_types);
                fn_symtab->add_symbol(c_func_name, c_sym);
                dep.push_back(al, s2c(al, c_func_name));
                Vec<ASR::expr_t*> c_args;
                c_args.reserve(al, 2);
                c_args.push_back(al, arg0);
                c_args.push_back(al, arg1);
                body.push_back(al, b.Assignment(result,
                    b.r2r_t(b.Call(c_sym, c_args, new_type), return_type)));
            } else {
                // real(16): cast through int64 (int128 not available in ASR yet)
                body.push_back(al, b.Assignment(result,
                    b.Sub(arg0, b.Mul(arg1,
                        b.i2r_t(b.r2i_t(b.Div(arg0, arg1), int64), new_type)))));
            }
        } else {
            ASR::ttype_t* new_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, upper_kind));
            ASR::expr_t* arg0 = b.i2i_t(args[0], new_type);
            ASR::expr_t* arg1 = b.i2i_t(args[1], new_type);

            body.push_back(al, b.Assignment(result, b.Sub(arg0, b.Mul(arg1, b.Div(arg0, arg1)))));
        }

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }
    static inline ASR::expr_t* MOD(ASRBuilder &b, ASR::expr_t* a, ASR::expr_t* p, SymbolTable* scope) {
        return b.CallIntrinsic(scope, {expr_type(a), expr_type(p)}, {a, p}, expr_type(a), 0, Mod::instantiate_Mod);
    }

} // namespace Mod

namespace Ibclr {

    static ASR::expr_t *eval_Ibclr(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int64_t val2 = 0;
        if (!ASRUtils::extract_int64_from_constant(args[1], val2) || val2 < 0) {
            diag.semantic_error_label("`pos` argument of `ibclr` intrinsic must be non-negative", {loc}, "");
            return nullptr;
        }
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            lf_int128 v1 = ASRUtils::extract_int128_value(args[0]);
            lf_int128 res = lf_i128_and(v1, lf_i128_not(lf_i128_shl(lf_i128_one(), static_cast<int>(val2))));
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        }
        int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t result = val1 & ~(int64_t{1} << val2);
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Ibclr(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_ibclr_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = ibclr(x, y)
        * r = x & ~( 1 << y )
        */
        // Determine the number of bits for the given kind (4 -> 32, 8 -> 64)
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        int bit_size = 8 * kind;
        auto bit_size_expr = b.i_t(bit_size, arg_types[1]); // type of y
        // Step 1: y mod bit_size
        ASR::expr_t* mod_expr = Mod::MOD(b, args[1], bit_size_expr, scope);
        // Step 2: if mod_expr < 0, then mod_expr + bit_size, else mod_expr
        auto normalized_y = declare("normalized_y", arg_types[1], Local);
        body.push_back(al,
            b.If(b.Lt(mod_expr, b.i_t(0, arg_types[1])), {
                b.Assignment(normalized_y, b.Add(mod_expr, bit_size_expr))
            }, {
                b.Assignment(normalized_y, mod_expr)
            })
        );
        body.push_back(al, b.Assignment(result, b.And(args[0], b.Not(b.BitLshift(b.i_t(1, arg_types[0]), b.i2i_t(normalized_y, arg_types[0]), return_type)))));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Ibclr

namespace Ibset {

    static ASR::expr_t *eval_Ibset(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int kind = ASRUtils::extract_kind_from_ttype_t(t1);
        int64_t val2 = 0;
        if (!ASRUtils::extract_int64_from_constant(args[1], val2) || val2 < 0) {
            diag.semantic_error_label("`pos` argument of `ibset` intrinsic must be non-negative", {loc}, "");
            return nullptr;
        }
        if ( val2 >= 8 * kind ) {
            diag.semantic_error_label("`pos` argument of `ibset` intrinsic must be less than bit_size(i)", {loc}, "");
            return nullptr;
        }
        if (kind == 16) {
            lf_int128 v1 = ASRUtils::extract_int128_value(args[0]);
            lf_int128 res = lf_i128_or(v1, lf_i128_shl(lf_i128_one(), static_cast<int>(val2)));
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        }
        int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t result = val1 | (int64_t{1} << val2);
        // Sign-extend the bit pattern from the result's declared integer kind.
        if (kind == 1) {
            result = checked_bit_pattern_cast<int8_t>(result);
        } else if (kind == 2) {
            result = checked_bit_pattern_cast<int16_t>(result);
        } else if (kind == 4) {
            result = checked_bit_pattern_cast<int32_t>(result);
        }
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Ibset(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_ibset_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = ibset(x, y)
        * r = x | ( 1 << y )
        */
        // Determine the number of bits for the given kind (4 -> 32, 8 -> 64)
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        int bit_size = 8 * kind;
        auto bit_size_expr = b.i_t(bit_size, arg_types[1]); // type of y
        // Step 1: y mod bit_size
        ASR::expr_t* mod_expr = Mod::MOD(b, args[1], bit_size_expr, scope);
        // Step 2: if mod_expr < 0, then mod_expr + bit_size, else mod_expr
        auto normalized_y = declare("normalized_y", arg_types[1], Local);
        body.push_back(al,
            b.If(b.Lt(mod_expr, b.i_t(0, arg_types[1])), {
                b.Assignment(normalized_y, b.Add(mod_expr, bit_size_expr))
            }, {
                b.Assignment(normalized_y, mod_expr)
            })
        );
        body.push_back(al, b.Assignment(result, b.Or(args[0],
            b.BitLshift(b.i_t(1, arg_types[0]), b.i2i_t(normalized_y, arg_types[0]), return_type))));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Ibset

namespace Btest {

    static ASR::expr_t *eval_Btest(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int64_t val2 = 0;
        if (!ASRUtils::extract_int64_from_constant(args[1], val2) || val2 < 0) {
            diag.semantic_error_label("`pos` argument of `btest` intrinsic must be non-negative", {loc}, "");
            return nullptr;
        }
        bool result;
        if (ASRUtils::extract_kind_from_ttype_t(expr_type(args[0])) == 16) {
            lf_int128 v1 = ASRUtils::extract_int128_value(args[0]);
            result = !lf_i128_is_zero(lf_i128_and(v1, lf_i128_shl(lf_i128_one(), static_cast<int>(val2))));
        } else {
            int64_t val1 = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            result = (val1 & (int64_t{1} << val2)) != 0;
        }
        return make_ConstantWithType(make_LogicalConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Btest(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_btest_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = btest(x, y)
        * r = (( x  & ( 1 << y )) == 0) ? .false. : .true.
        */
        // Determine the number of bits for the given kind (4 -> 32, 8 -> 64)
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        int bit_size = 8 * kind;
        auto bit_size_expr = b.i_t(bit_size, arg_types[1]); // type of y
        // Step 1: y mod bit_size
        ASR::expr_t* mod_expr = Mod::MOD(b, args[1], bit_size_expr, scope);
        // Step 2: if mod_expr < 0, then mod_expr + bit_size, else mod_expr
        auto normalized_y = declare("normalized_y", arg_types[1], Local);
        body.push_back(al,
            b.If(b.Lt(mod_expr, b.i_t(0, arg_types[1])), {
                b.Assignment(normalized_y, b.Add(mod_expr, bit_size_expr))
            }, {
                b.Assignment(normalized_y, mod_expr)
            })
        );
        body.push_back(al, b.If(b.Eq(b.And(args[0], b.BitLshift(b.i_t(1, arg_types[0]), b.i2i_t(normalized_y, arg_types[0]), arg_types[0])), b.i_t(0, arg_types[0])), {
            b.Assignment(result, b.bool_t(0, return_type))
        }, {
            b.Assignment(result, b.bool_t(1, return_type))
        }));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Btest

namespace Popcnt {

    template <typename T>
    int compute_count(T mask, int64_t val) {
        int count = 0;
        while (mask != 0) {
            if (val & mask) count++;
            mask = mask << 1;
        }
        return count;
    }

    static ASR::expr_t *eval_Popcnt(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int kind = ASRUtils::extract_kind_from_ttype_t(ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_type);
        if (kind == 16) {
            int count = lf_i128_popcnt(ASRUtils::extract_int128_value(args[0]));
            return ASRUtils::make_IntegerConstant_util(al, loc, count, t1);
        }
        int64_t val = static_cast<int64_t>(ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n);
        int64_t mask1 = 1;
        int32_t mask2 = 1;
        int count = 0;
        if (val < 0) {
            count = kind == 4 ? compute_count(mask2, val) : compute_count(mask1, val);
        } else {
            while (val) {
                count += val & 1;
                val >>= 1;
            }
        }
        return make_ConstantWithType(make_IntegerConstant_t, count, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Popcnt(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
            declare_basic_variables("_lcompilers_popcnt_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("i", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        auto count = declare("j", arg_types[0], Local);
        auto val = declare("k", arg_types[0], Local);
        auto mask = declare("l", arg_types[0], Local);
        /*
        function popcnt(i) result(r)
        integer, intent(in) :: i
        integer :: r, count, mask
        count = 0
        mask = 1
        if (i >= 0) then
            ! For positive numbers
            do while (i /= 0)
                count = count + mod(i, 2)
                i = i / 2
            end do
        else
            ! For negative numbers
            do while (mask /= 0)
                if ((i .and. mask) /= 0) then
                    count = count + 1
                end if
                mask = mask * 2
            end do
        end if
        r = count
        end function popcnt
        */
        body.push_back(al, b.Assignment(count, b.i_t(0,arg_types[0])));
        body.push_back(al, b.Assignment(val, args[0]));
        body.push_back(al, b.Assignment(mask, b.i_t(1,arg_types[0])));
        body.push_back(al, b.If(b.GtE(args[0], b.i_t(0,arg_types[0])), {
            b.While(b.NotEq(val, b.i_t(0, arg_types[0])), {
                b.Assignment(count, b.Add(count, Mod::MOD(b, val, b.i_t(2, arg_types[0]), scope))),
                b.Assignment(val, b.Div(val, b.i_t(2, arg_types[0])))
                })
        }, {
            b.While(b.NotEq(mask, b.i_t(0, arg_types[0])), {
                b.If(b.NotEq(b.i_t(0,arg_types[0]), (b.And(val,mask))), {b.Assignment(count, b.Add(count, b.i_t(1, arg_types[0])))},
                            {}),
                b.Assignment(mask, b.BitLshift(mask, b.i_t(1, arg_types[0]), arg_types[0]))
            })
        }));
        body.push_back(al, b.Assignment(result, b.i2i_t(count, return_type)));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args, body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }
    static inline ASR::expr_t* POPCNT(ASRBuilder &b, ASR::expr_t* a, ASR::ttype_t *return_type, SymbolTable* scope) {
        return b.CallIntrinsic(scope, {expr_type(a)}, {a}, return_type, 0, Popcnt::instantiate_Popcnt);
    }
} // namespace Popcnt

namespace Maskl {
    static ASR::expr_t* eval_Maskl(Allocator& al, const Location& loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        int32_t kind = ASRUtils::extract_kind_from_ttype_t(t1);
        int64_t i = 0;
        if (!ASRUtils::extract_int64_from_constant(args[0], i) || i > 8 * kind) {
            diag.semantic_error_label(" first argument of `maskl` must be less than or equal to the BIT_SIZE of INTEGER(KIND="
            + std::to_string(kind) + ")", {loc}, "");
            return nullptr;
        } else if (i < 0) {
            diag.semantic_error_label("first argument of `maskl` must be nonnegative", {loc}, "");
            return nullptr;
        } else if (kind == 16) {
            lf_int128 res;
            if (i == 0) {
                res = lf_i128_zero();
            } else if (i == 128) {
                res = lf_i128_from_i64(-1);
            } else {
                res = lf_i128_shl(lf_i128_from_i64(-1), 128 - static_cast<int>(i));
            }
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        } else {
            int64_t bit_size = 8 * kind;
            int64_t result;
            if (i == 0) {
                result = 0;
            } else {
                result = (i == bit_size) ? -1 : ((~0ULL) << (bit_size - i));
            }
            return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
        }
    }

    static inline ASR::expr_t* instantiate_Maskl(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_maskl_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        int bit_size = 8 * ASRUtils::extract_kind_from_ttype_t(return_type);
        ASR::expr_t* x_t = b.i2i_t(args[0], return_type);
        body.push_back(al, b.If(b.Eq(x_t, b.i_t(0, return_type)), {
            b.Assignment(result, b.i_t(0, return_type))
        }, {
            b.If(b.Eq(x_t, b.i_t(bit_size, return_type)), {
                b.Assignment(result, b.i_t(-1, return_type))
            }, {
                b.Assignment(result, b.BitLshift(b.i_t(-1, return_type),
                    b.Sub(b.i_t(bit_size, return_type), x_t), return_type))
            })
        }));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args, body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

}  // namespace Maskl

namespace Maskr {
    static ASR::expr_t* eval_Maskr(Allocator& al, const Location& loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        int32_t kind = ASRUtils::extract_kind_from_ttype_t(t1);
        int64_t i = 0;
        if (!ASRUtils::extract_int64_from_constant(args[0], i) || i > 8 * kind) {
            diag.semantic_error_label("first argument of `maskr` must be less than or equal to the BIT_SIZE of INTEGER(KIND="
            + std::to_string(kind) + ")", {loc}, "");
            return nullptr;
        } else if (i < 0) {
            diag.semantic_error_label("first argument of `maskr` must be nonnegative", {loc}, "");
            return nullptr;
        }
        if (kind == 16) {
            lf_int128 res;
            if (i == 0) {
                res = lf_i128_zero();
            } else if (i == 128) {
                res = lf_i128_from_i64(-1);
            } else {
                res = lf_i128_sub(lf_i128_shl(lf_i128_one(), static_cast<int>(i)), lf_i128_one());
            }
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        }
        if(i == 8 * kind){
            return make_ConstantWithType(make_IntegerConstant_t, -1, t1, loc);
        }
        int64_t one = 1;
        int64_t result = (one << i) - one;
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Maskr(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_maskr_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        int bit_size = 8 * ASRUtils::extract_kind_from_ttype_t(return_type);
        ASR::expr_t* x_t = b.i2i_t(args[0], return_type);
        // not(shiftl(-1, x)) rather than shiftl(1, x) - 1, which overflows
        // for x = bit_size - 1 (the most negative value minus 1)
        body.push_back(al, b.If(b.Eq(x_t, b.i_t(bit_size, return_type)), {
            b.Assignment(result, b.i_t(-1, return_type))
        }, {
            b.Assignment(result, b.Not(b.BitLshift(b.i_t(-1, return_type), x_t, return_type)))
        }));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args, body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

}  // namespace Maskr

namespace Merge {

    static inline ASR::expr_t* eval_Merge(Allocator &, const Location& loc,
            ASR::ttype_t *, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        bool mask = ASR::down_cast<ASR::LogicalConstant_t>(args[2])->m_value;
        ASR::expr_t *tsource = args[0], *fsource = args[1];
        bool is_char1 = is_character(*ASRUtils::expr_type(args[0]));
        bool is_char2 = is_character(*ASRUtils::expr_type(args[1]));
        if (is_char1 && is_char2) {
            size_t len1 = string_value_characters(
                ASR::down_cast<ASR::StringConstant_t>(args[0])).size();
            size_t len2 = string_value_characters(
                ASR::down_cast<ASR::StringConstant_t>(args[1])).size();
            if (len1 != len2) {
                append_error(diag, "Unequal character lengths in MERGE intrinsic", loc);
                return nullptr;
            }
        }
        if (mask) {
            return tsource;
        } else {
            return fsource;
        }
    }

    static inline ASR::expr_t* instantiate_Merge(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {

        ASR::ttype_t *tsource_type = nullptr, *fsource_type = nullptr, *mask_type = nullptr;
        ASR::symbol_t *type_decl = nullptr;
        bool is_struct_type_arg = ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(arg_types[0]));
        if (is_struct_type_arg) {
            type_decl = ASRUtils::get_struct_sym_from_struct_expr(new_args[0].m_value);
            if (!type_decl) {
                type_decl = ASRUtils::get_struct_sym_from_struct_expr(new_args[1].m_value);
            }
            LCOMPILERS_ASSERT_MSG(type_decl != nullptr,
                "Failed to resolve type declaration for StructType argument in instantiate_Merge");
        }

        std::string type_name = is_struct_type_arg
            ? ASRUtils::symbol_name(type_decl)
            : get_type_code(ASRUtils::extract_type(arg_types[0]));
        int64_t char_kind = ASRUtils::is_character(*arg_types[0])
            ? ASRUtils::get_string_type(arg_types[0])->m_kind : 1;
        if (char_kind != 1) type_name += "_kind" + std::to_string(char_kind);
        std::string new_name = "_lcompilers_merge_" + type_name
            + "_" + get_type_code(ASRUtils::extract_type(arg_types[2]));
        declare_basic_variables(new_name);
        
        mask_type = ASRUtils::duplicate_type(al,
            ASRUtils::extract_type(arg_types[2]));

        if(ASRUtils::is_character(*arg_types[0])){
            LCOMPILERS_ASSERT(
                ASRUtils::is_character(*arg_types[1]) &&
                ASRUtils::is_character(*return_type))
            tsource_type = b.String(nullptr, ASR::AssumedLength,
                ASR::DescriptorString, char_kind);
            fsource_type = b.String(nullptr, ASR::AssumedLength,
                ASR::DescriptorString, char_kind);
            return_type  = b.allocatable(b.String(nullptr, ASR::DeferredLength,
                ASR::DescriptorString, char_kind));
        } else {
            tsource_type = ASRUtils::duplicate_type(al,
                ASRUtils::extract_type(arg_types[0]));
            fsource_type = ASRUtils::duplicate_type(al,
                ASRUtils::extract_type(arg_types[1]));
        }
        
        if (scope->get_symbol(new_name)) {
            ASR::symbol_t *s = scope->get_symbol(new_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, expr_type(f->m_return_var), nullptr);
        }

        ASR::expr_t *tsource_arg = nullptr;
        ASR::expr_t *fsource_arg = nullptr;
        ASR::expr_t *result = nullptr;
        if (is_struct_type_arg) {
            tsource_arg = b.Variable(fn_symtab, "tsource", tsource_type, ASR::intentType::In, type_decl);
            fsource_arg = b.Variable(fn_symtab, "fsource", fsource_type, ASR::intentType::In, type_decl);
            result = b.Variable(fn_symtab, "merge", return_type, ASR::intentType::ReturnVar, type_decl);
        } else {
            tsource_arg = declare("tsource", tsource_type, In);
            fsource_arg = declare("fsource", fsource_type, In);
            result = declare("merge", return_type, ReturnVar);
        }
        args.push_back(al, tsource_arg);
        args.push_back(al, fsource_arg);
        auto mask_arg = declare("mask", mask_type, In);
        args.push_back(al, mask_arg);

        {
            Vec<ASR::stmt_t *> if_body; if_body.reserve(al, 1);
            if_body.push_back(al, b.Assignment(result, tsource_arg));
            Vec<ASR::stmt_t *> else_body; else_body.reserve(al, 1);
            else_body.push_back(al, b.Assignment(result, fsource_arg));
            body.push_back(al, STMT(ASR::make_If_t(al, loc, nullptr, mask_arg,
                if_body.p, if_body.n, else_body.p, else_body.n)));
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.Call(new_symbol, new_args, return_type, nullptr);
    }

} // namespace Merge

namespace Trailz {

    static ASR::expr_t *eval_Trailz(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int64_t kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        int64_t trailing_zeros = (kind == 16)
            ? lf_i128_ctz(ASRUtils::extract_int128_value(args[0]))
            : ASRUtils::compute_trailing_zeros(ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n, kind);
        t1 = type_with_kind(al, t1, 4);
        return make_ConstantWithType(make_IntegerConstant_t, trailing_zeros, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Trailz(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_trailz_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("n", arg_types[0]);
        ASR::expr_t* n_val = declare("n_val", arg_types[0], Local);
        body.push_back(al, b.Assignment(n_val, args[0]));
        auto result = declare(fn_name, arg_types[0], ReturnVar);
        // This is not the most efficient way to do this, but it works for now.
        /*
        function trailz(n) result(result)
            integer :: n
            integer :: result
            integer :: k
            k = kind(n)
            result = 0
            if (n == 0) then
                if (k == 4) then
                    result = 32
                else
                    result = 64
                end if
            else
                do while (mod(n,2) == 0)
                    n = n/2
                    result = result + 1
                end do
            end if
        end function
        */
        body.push_back(al, b.Assignment(result, b.i_t(0, arg_types[0])));
        body.push_back(al, b.If(b.Eq(n_val, b.i_t(0, arg_types[0])), {
            b.Assignment(result, b.i_t(8*ASRUtils::extract_kind_from_ttype_t(arg_types[0]), arg_types[0]))
        }, {
            b.While(b.Eq(b.CallIntrinsic(scope, {arg_types[0], arg_types[0]
            }, {
            n_val, b.i_t(2, arg_types[0])}, return_type, 0, Mod::instantiate_Mod), b.i_t(0, arg_types[0])),
            {
                b.Assignment(n_val, b.Div(n_val, b.i_t(2, arg_types[0]))),
                b.Assignment(result, b.Add(result, b.i_t(1, arg_types[0])))
            })
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Trailz

namespace Nearest {

    static ASR::expr_t *eval_Nearest(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int64_t kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        int64_t s_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[1]));
        bool s_is_zero = false;
        bool s_is_pos = false;
        if (s_kind == 16) {
            lf_float128 s = ASRUtils::real_expr_get_r16(args[1]);
            if (ASRUtils::real16_is_zero(s)) {
                s_is_zero = true;
            } else {
                s_is_pos = _lfortran_f128_cmp(s, _lfortran_f128_from_double(0.0)) > 0;
            }
        } else if (s_kind == 10) {
            long double s = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[1]));
            s_is_zero = (s == 0.0L);
            s_is_pos = (s > 0.0L);
        } else {
            double s = ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r;
            s_is_zero = (s == 0.0);
            s_is_pos = (s > 0.0);
        }
        if (s_is_zero) {
            append_error(diag, "`S` argument of nearest() must be non-zero", loc);
            return nullptr;
        }
        if (kind == 16) {
            lf_float128 x = ASRUtils::real_expr_get_r16(args[0]);
            if (!ASRUtils::real16_is_finite(x)) {
                return nullptr;
            }
            lf_float128 next = ASRUtils::real16_next(x, s_is_pos);
            if (!ASRUtils::real16_is_finite(next)) {
                return nullptr;
            }
            return ASRUtils::make_RealConstant_r16(al, loc, next, t1);
        }
        // Kind 10 stores a pointer in m_r, not the numeric value.
        if (kind == 10) {
            long double x = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            if (!(fabsl(x) <= std::numeric_limits<long double>::max())) {
                return nullptr;
            }
            long double direction = s_is_pos
                ? std::numeric_limits<long double>::infinity()
                : -std::numeric_limits<long double>::infinity();
            long double next = nextafterl(x, direction);
            if (!(fabsl(next) <= std::numeric_limits<long double>::max())) {
                return nullptr;
            }
            return ASRUtils::make_RealConstant_r10(al, loc, next, t1);
        }
        if (kind == 4) {
            float x = static_cast<float>(ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r);
            float result = 0.0;
            if (s_is_pos) result = x + std::fabs(std::nextafter(x, std::numeric_limits<float>::infinity()) - x);
            else result = x - std::fabs(std::nextafter(x, -std::numeric_limits<float>::infinity()) - x);
            return ASRUtils::make_RealConstant_util(al, loc, result, t1);
        } else {
            double x = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            double result = 0.0;
            if (s_is_pos) result = x + std::fabs(std::nextafter(x, std::numeric_limits<double>::infinity()) - x);
            else result = x - std::fabs(std::nextafter(x, -std::numeric_limits<double>::infinity()) - x);
            return ASRUtils::make_RealConstant_util(al, loc, result, t1);
        }
    }

    static inline ASR::expr_t* instantiate_Nearest(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        int x_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        int s_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[1]);
        std::string nearest_suffix = type_to_str_python_expr(arg_types[0], new_args[0].m_value);
        if (s_kind != x_kind) {
            nearest_suffix += "_" + type_to_str_python_expr(arg_types[1], new_args[1].m_value);
        }
        declare_basic_variables("_lcompilers_optimization_nearest_" + nearest_suffix);
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("s", arg_types[1]);
        auto result = declare(fn_name, arg_types[0], ReturnVar);
        if (x_kind == 16) {
            ASR::expr_t *s_arg = args[1];
            if (s_kind != 16) {
                ASR::expr_t *s_f128 = declare("s_f128", arg_types[0], Local);
                body.push_back(al, b.Assignment(s_f128, b.r2r_t(args[1], arg_types[0])));
                s_arg = s_f128;
            }
            call_real16_runtime(al, loc, fn_symtab, dep, body, b,
                "_lfortran_nearest_f128", {args[0], s_arg}, result);
            ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, f_sym);
            return b.Call(f_sym, new_args, return_type, nullptr);
        }
        /*
        function nearest(x, s) result(result)
            real :: x, s
            real :: result
            integer :: ix, dir

            if (s == 0.0) then
                res = x
                return 
            ix = transfer(x, ix)
            if ((x > 0.0 and s > 0.0) .or. (x < 0.0 and s < 0.0)) then
                dir = 1
            else
                dir = -1
            end if

            if (x == 0.0) then
                ix = 1
                if (s < 0.0) ix = -1
                res = transfer(ix, res)
                return
            end if

            ix = ix + dir

            res = transfer(ix, res)
        end function
        */

        int kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind));
        ASR::expr_t* ix = declare("ix", int_type, Local);
        ASR::expr_t* dir = declare("dir", int_type, Local);
        ASR::expr_t* zero = b.i_t(0, int_type);
        body.push_back(al, b.If(b.Eq(args[1], b.f_t(0.0, arg_types[1])), {
            b.Assignment(result, args[0]),
            b.Return(),
        }, {}));
        body.push_back(al, b.Assignment(ix, EXPR(ASR::make_BitCast_t(al, loc, args[0], zero, nullptr, int_type, nullptr))));

        body.push_back(al, b.If(b.Or(b.And(b.Gt(args[0], b.f_t(0.0, arg_types[0])), b.Gt(args[1], b.f_t(0.0, arg_types[1]))),
            b.And(b.Lt(args[0], b.f_t(0.0, arg_types[0])), b.Lt(args[1], b.f_t(0.0, arg_types[1])))), {
            b.Assignment(dir, b.i_t(1, int_type))
        }, {
            b.Assignment(dir, b.i_t(-1, int_type))
        }));

        body.push_back(al, b.If(b.Eq(args[0], b.f_t(0.0, arg_types[0])), {
            b.Assignment(ix, b.i_t(1, int_type)),
            b.If(b.Lt(args[1], b.f_t(0.0, arg_types[1])), {
                b.Assignment(ix, b.i_t(kind == 8
                    ? (std::numeric_limits<int64_t>::min() + 1)
                    : static_cast<int64_t>(std::numeric_limits<int32_t>::min() + 1), int_type))
            }, {}),
            b.Assignment(result, EXPR(ASR::make_BitCast_t(al, loc, ix, zero, nullptr, arg_types[0], nullptr))),
            b.Return(),
        }, {}));

        body.push_back(al, b.Assignment(ix, b.Add(ix, dir)));

        body.push_back(al, b.Assignment(result, EXPR(ASR::make_BitCast_t(al, loc, ix, zero, nullptr, arg_types[0], nullptr))));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }
    static inline ASR::expr_t* NEAREST(ASRBuilder &b, ASR::expr_t* a, ASR::expr_t* p, SymbolTable* scope) {
        return b.CallIntrinsic(scope, {expr_type(a), expr_type(p)}, {a, p}, expr_type(a), 0, Nearest::instantiate_Nearest);
    }

} // namespace Nearest

namespace Spacing {

    static ASR::expr_t *eval_Spacing(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int64_t kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        if (kind == 16) {
            lf_float128 x = ASRUtils::real_expr_get_r16(args[0]);
            if (!ASRUtils::real16_is_finite(x)) {
                return nullptr;
            }
            int exponent = -16269;
            if (!ASRUtils::real16_is_zero(x)) {
                lf_float128 fraction;
                ASRUtils::real16_frexp(x, fraction, exponent);
            }
            // tiny(x) = 2**(-16382) is the result when 2**(e - p) is not normal
            return ASRUtils::make_RealConstant_r16(al, loc, ASRUtils::real16_pow2(std::max(exponent - 113, -16382)), t1);
        }
        // Kind 10 stores a pointer in m_r. spacing(1.0_10) is 2**(-63),
        // not the double subnormal gap.
        if (kind == 10) {
            long double x = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            if (!(fabsl(x) <= std::numeric_limits<long double>::max())) {
                return nullptr;
            }
            int digits = std::numeric_limits<long double>::digits;
            int min_pow = std::numeric_limits<long double>::min_exponent - 1;
            // A zero yields tiny(x) = 2**(emin).
            int exponent = min_pow + digits;
            if (x != 0.0L) {
                frexpl(x, &exponent);
            }
            int power = exponent - digits;
            if (power < min_pow) {
                power = min_pow;
            }
            return ASRUtils::make_RealConstant_r10(al, loc, ldexpl(1.0L, power), t1);
        }
        if (kind == 4) {
            float x = static_cast<float>(ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r);
            if (!std::isfinite(x)) {
                return nullptr;
            }
            int exponent = -126 + 24;
            if (x != 0.0f) {
                std::frexp(x, &exponent);
            }
            int power = std::max(exponent - 24, -126);
            float result = std::ldexp(1.0f, power);
            return ASRUtils::make_RealConstant_util(al, loc, result, t1);
        } else {
            double x = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            if (!std::isfinite(x)) {
                return nullptr;
            }
            int exponent = -1022 + 53;
            if (x != 0.0) {
                std::frexp(x, &exponent);
            }
            int power = std::max(exponent - 53, -1022);
            double result = std::ldexp(1.0, power);
            return ASRUtils::make_RealConstant_util(al, loc, result, t1);
        }
    }

    static inline ASR::expr_t* instantiate_Spacing(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_spacing_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, arg_types[0], ReturnVar);
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        if (kind == 16) {
            call_real16_runtime(al, loc, fn_symtab, dep, body, b,
                "_lfortran_spacing_f128", {args[0]}, result);
            ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, f_sym);
            return b.Call(f_sym, new_args, return_type, nullptr);
        }
        if (kind == 4 || kind == 8) {
            int digits = (kind == 4) ? 24 : 53;
            int min_pow = (kind == 4) ? -126 : -1022;
            double tiny_val = std::ldexp(1.0, min_pow);
            ASR::expr_t *exp_x = declare("exp_x", int32, Local);
            ASR::expr_t *p = declare("p", int32, Local);
            ASR::expr_t* func_call_exponent = b.CallIntrinsic(scope, {arg_types[0]}, {args[0]}, int32, 0, Exponent::instantiate_Exponent);
            ASR::expr_t* func_call_scale = b.CallIntrinsic(scope, {arg_types[0], int32}, {b.f_t(1.0, arg_types[0]), p}, arg_types[0], 0, Scale::instantiate_Scale);
            body.push_back(al, b.If(b.Eq(args[0], b.f_t(0.0, arg_types[0])), {
                b.Assignment(result, b.f_t(tiny_val, arg_types[0]))
            }, {
                b.Assignment(exp_x, func_call_exponent),
                b.If(b.Eq(exp_x, b.i32(std::numeric_limits<int32_t>::max())), {
                    b.Assignment(result, b.Sub(args[0], args[0]))
                }, {
                    b.Assignment(p, b.Sub(exp_x, b.i32(digits))),
                    b.If(b.Lt(p, b.i32(min_pow)), {
                        b.Assignment(p, b.i32(min_pow))
                    }, {}),
                    b.Assignment(result, func_call_scale)
                })
            }));
        } else {
            ASR::expr_t* nearest_expr = Nearest::NEAREST(b, args[0], b.f_t(1, arg_types[0]), scope);
            body.push_back(al, b.Assignment(result, b.Sub(nearest_expr, args[0])));
        }
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Spacing

namespace Modulo {

    static ASR::expr_t *eval_Modulo(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        if (is_integer(*ASRUtils::expr_type(args[0])) && is_integer(*ASRUtils::expr_type(args[1]))) {
            if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
                lf_int128 a = ASRUtils::extract_int128_value(args[0]);
                lf_int128 b = ASRUtils::extract_int128_value(args[1]);
                if (lf_i128_is_zero(b)) {
                    append_error(diag, "Second argument of modulo cannot be 0", loc);
                    return nullptr;
                }
                return ASRUtils::make_IntegerConstant_i16(al, loc, lf_i128_modulo(a, b), t1);
            }
            int64_t a = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            int64_t b = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
            if (b == 0) {
                append_error(diag, "Second argument of modulo cannot be 0", loc);
                return nullptr;
            }
            int64_t r = a % b;
            if (r != 0 && ((r < 0 && b > 0) || (r > 0 && b < 0))) {
                r += b;
            }
            return make_ConstantWithType(make_IntegerConstant_t, r, t1, loc);
        } else if (is_real(*ASRUtils::expr_type(args[0])) && is_real(*ASRUtils::expr_type(args[1]))) {
            int kind = ASRUtils::extract_kind_from_ttype_t(t1);
            if (kind == 16) {
                lf_float128 a16 = ASRUtils::real_expr_get_r16(args[0]);
                lf_float128 b16 = ASRUtils::real_expr_get_r16(args[1]);
                if (_lfortran_f128_cmp(b16, _lfortran_f128_from_double(0.0)) == 0) {
                    append_error(diag, "Second argument of modulo cannot be 0", loc);
                    return nullptr;
                }
                if (!ASRUtils::real16_is_finite(a16) || !ASRUtils::real16_is_finite(b16)) {
                    return nullptr;
                }
                lf_float128 r16 = ASRUtils::real16_fmod(a16, b16);
                if (!ASRUtils::real16_is_zero(r16)
                        && _lfortran_f128_signbit(r16) != _lfortran_f128_signbit(b16)) {
                    r16 = _lfortran_f128_add(r16, b16);
                }
                return ASRUtils::make_RealConstant_r16(al, loc, r16, t1);
            }
            // Kind 10 stores a pointer in m_r, not the numeric value.
            if (kind == 10) {
                long double a = ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[0]));
                long double b = ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[1]));
                if (b == 0.0L) {
                    append_error(diag, "Second argument of modulo cannot be 0", loc);
                    return nullptr;
                }
                // fmodl is exact; `a - b*floorl(a/b)` rounds the product
                long double r = fmodl(a, b);
                if (r != 0 && std::signbit(r) != std::signbit(b)) {
                    r += b;
                }
                return ASRUtils::make_RealConstant_r10(al, loc, r, t1);
            }
            double a = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            double b = ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r;
            if (b == 0) {
                append_error(diag, "Second argument of modulo cannot be 0", loc);
                return nullptr;
            }
            double r = std::fmod(a, b);
            if (r != 0 && ((r < 0) != (b < 0))) {
                r += b;
            }
            return ASRUtils::make_RealConstant_util(al, loc, r, t1);
        }
        return nullptr;
    }

    static inline ASR::expr_t* instantiate_Modulo(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_optimization_modulo_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("a", arg_types[0]);
        fill_func_arg("p", arg_types[1]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        function modulo(a, p) result(d)
            d = a - p * floor(a/p)
        end function
        */
        if (is_real(*arg_types[0])) {
            ASR::expr_t* p = b.r2r_t(args[1], arg_types[0]);
            ASR::expr_t* zero = b.f_t(0.0, arg_types[0]);
            body.push_back(al, b.Assignment(result, Mod::MOD(b, args[0], p, scope)));
            body.push_back(al, b.If(
                b.And(
                    b.NotEq(result, zero),
                    b.Or(
                        b.And(b.Lt(result, zero), b.Gt(p, zero)),
                        b.And(b.Gt(result, zero), b.Lt(p, zero))
                    )
                ),
                {
                    b.Assignment(result, b.Add(result, p))
                }, {}
            ));
        } else {
            ASR::expr_t* p = b.i2i_t(args[1], arg_types[0]);
            body.push_back(al, b.Assignment(result, Mod::MOD(b, args[0], p, scope)));
            body.push_back(al, b.If(
                b.And(
                    b.NotEq(result, b.i_t(0, arg_types[0])),
                    b.Or(
                        b.And(b.Lt(result, b.i_t(0, arg_types[0])), b.Gt(p, b.i_t(0, arg_types[0]))),
                        b.And(b.Gt(result, b.i_t(0, arg_types[0])), b.Lt(p, b.i_t(0, arg_types[0])))
                    )
                ),
                {
                    b.Assignment(result, b.Add(result, p))
                }, {}
            ));
        }

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

}  // namespace Modulo

namespace BesselJN {

    static ASR::expr_t *eval_BesselJN(Allocator& al, const Location& loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        int64_t n64 = 0;
        if (!ASRUtils::extract_int64_from_constant(args[0], n64) ||
                n64 < std::numeric_limits<int>::min() ||
                n64 > std::numeric_limits<int>::max()) {
            return nullptr;
        }
        int n = static_cast<int>(n64);
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            lf_float128 x = ASRUtils::real_constant_get_r16(
                ASR::down_cast<ASR::RealConstant_t>(args[1]));
            lf_float128 y;
            if (!_lfortran_f128_jn_try(n, x, &y)) return nullptr;
            return ASRUtils::make_RealConstant_r16(al, loc, y, t1);
        }
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 10) {
            // Kind 10 stores a pointer in m_r. Fold Jn in long double.
            long double x = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[1]));
            return ASRUtils::make_RealConstant_r10(al, loc, HostBessel::jnl(n, x), t1);
        }
        return ASRUtils::make_RealConstant_util(al, loc, HostBessel::jn(
            n, ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r), t1);
    }

    static inline ASR::expr_t* instantiate_BesselJN(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        std::string c_func_name;
        if (ASRUtils::extract_kind_from_ttype_t(arg_types[1]) == 4) {
            c_func_name = "_lfortran_sbesseljn";
        } else if (ASRUtils::extract_kind_from_ttype_t(arg_types[1]) == 16) {
            c_func_name = "_lfortran_jnq";
        } else {
            c_func_name = "_lfortran_dbesseljn";
        }
        std::string new_name = "_lcompilers_bessel_jn_"+ type_to_str_python_expr(arg_types[1], new_args[1].m_value);

        declare_basic_variables(new_name);
        if (scope->get_symbol(new_name)) {
            ASR::symbol_t *s = scope->get_symbol(new_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, expr_type(f->m_return_var));
        }
        fill_func_arg("n", arg_types[0]);
        fill_func_arg("x", arg_types[1]);
        auto result = declare(new_name, return_type, ReturnVar);
        {
            ASR::symbol_t *s = b.create_c_func(c_func_name, fn_symtab, return_type, 2, arg_types);
            fn_symtab->add_symbol(c_func_name, s);
            dep.push_back(al, s2c(al, c_func_name));
            body.push_back(al, b.Assignment(result, b.Call(s, args, return_type)));
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.Call(new_symbol, new_args, return_type);
    }

} // namespace BesselJN

namespace BesselYN {

    static ASR::expr_t *eval_BesselYN(Allocator& al, const Location& loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        int64_t n64 = 0;
        if (!ASRUtils::extract_int64_from_constant(args[0], n64) ||
                n64 < std::numeric_limits<int>::min() ||
                n64 > std::numeric_limits<int>::max()) {
            return nullptr;
        }
        int n = static_cast<int>(n64);
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            lf_float128 x = ASRUtils::real_constant_get_r16(
                ASR::down_cast<ASR::RealConstant_t>(args[1]));
            // The recurrence has n steps; leave a very long one to run time.
            if (n > 250000 || n < -250000) return nullptr;
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_yn(n, x), t1);
        }
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 10) {
            // Kind 10 stores a pointer in m_r. Fold Yn in long double.
            long double x = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[1]));
            return ASRUtils::make_RealConstant_r10(al, loc, HostBessel::ynl(n, x), t1);
        }
        return ASRUtils::make_RealConstant_util(al, loc, HostBessel::yn(
            n, ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r), t1);
    }

    static inline ASR::expr_t* instantiate_BesselYN(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        std::string c_func_name;
        if (ASRUtils::extract_kind_from_ttype_t(arg_types[1]) == 4) {
            c_func_name = "_lfortran_sbesselyn";
        } else if (ASRUtils::extract_kind_from_ttype_t(arg_types[1]) == 16) {
            c_func_name = "_lfortran_ynq";
        } else {
            c_func_name = "_lfortran_dbesselyn";
        }
        std::string new_name = "_lcompilers_bessel_yn_"+ type_to_str_python_expr(arg_types[1], new_args[1].m_value);

        declare_basic_variables(new_name);
        if (scope->get_symbol(new_name)) {
            ASR::symbol_t *s = scope->get_symbol(new_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, expr_type(f->m_return_var));
        }
        fill_func_arg("n", arg_types[0]);
        fill_func_arg("x", arg_types[1]);
        auto result = declare(new_name, return_type, ReturnVar);
        {
            ASR::symbol_t *s = b.create_c_func(c_func_name, fn_symtab, return_type, 2, arg_types);
            fn_symtab->add_symbol(c_func_name, s);
            dep.push_back(al, s2c(al, c_func_name));
            body.push_back(al, b.Assignment(result, b.Call(s, args, return_type)));
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.Call(new_symbol, new_args, return_type);
    }

} // namespace BesselYN

namespace Poppar {

    static ASR::expr_t *eval_Poppar(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        ASR::expr_t* count = Popcnt::eval_Popcnt(al, loc, t1, args, diag);
        int64_t result = 0;
        if (!count || !ASRUtils::extract_int64_from_constant(count, result)) {
            return nullptr;
        }
        result = result % 2 == 0 ? 0 : 1;
        return ASRUtils::make_IntegerConstant_util(al, loc, result, t1);
    }

    static inline ASR::expr_t* instantiate_Poppar(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
            declare_basic_variables("_lcompilers_poppar_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("i", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        function poppar(n) result(result)
            integer, intent(in) :: n
            integer :: result
            integer :: count
            count = popcnt(n)
            result = mod(count, 2)
        end function
        */
        ASR::expr_t *func_call_poppar =Popcnt::POPCNT(b, args[0], return_type, scope);
        body.push_back(al, b.Assignment(result, Mod::MOD(b, func_call_poppar, b.i_t(2, return_type), scope)));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Poppar

namespace Real {

    static ASR::expr_t *eval_Real(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        std::complex<long double> c10;
        if (ASR::is_a<ASR::IntegerConstant_t>(*args[0])) {
            ASR::expr_t* iv = ASRUtils::expr_value(args[0]);
            int src_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(iv));
            int dest_kind = ASRUtils::extract_kind_from_ttype_t(t1);
            if (src_kind == 16) {
                lf_int128 v128 = ASRUtils::extract_int128_value(iv);
                if (dest_kind == 16) {
                    return ASRUtils::make_RealConstant_r16(al, loc, lf_i128_to_f128(v128), t1);
                } else if (dest_kind == 10) {
                    return ASRUtils::make_RealConstant_r10(al, loc, lf_i128_to_ld(v128), t1);
                } else if (dest_kind == 4) {
                    return ASRUtils::make_RealConstant_util(al, loc, static_cast<double>(lf_i128_to_f32(v128)), t1);
                }
                return ASRUtils::make_RealConstant_util(al, loc, lf_i128_to_f64(v128), t1);
            }
            int64_t i = ASR::down_cast<ASR::IntegerConstant_t>(iv)->m_n;
            if (dest_kind == 16) {
                return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_from_int64(i), t1);
            }
            return ASRUtils::make_RealConstant_util(al, loc,
                ASRUtils::int64_to_kind_double(i, dest_kind), t1);
        } else if (ASR::is_a<ASR::RealConstant_t>(*args[0])) {
            ASR::RealConstant_t *r = ASR::down_cast<ASR::RealConstant_t>(ASRUtils::expr_value(args[0]));
            int src_kind = ASRUtils::extract_kind_from_ttype_t(r->m_type);
            if (src_kind == 16) {
                return ASRUtils::make_RealConstant_from_r16(al, loc,
                    ASRUtils::real_constant_get_r16(r), t1);
            }
            // kind 10 stores a pointer in m_r, not the numeric value. It is
            // rounded once, not through double for real(4).
            if (src_kind == 10) {
                return ASRUtils::make_RealConstant_from_r10(al, loc,
                    ASRUtils::real_constant_get_r10(r), t1);
            }
            return ASRUtils::make_RealConstant_util(al, loc,
                ASRUtils::real_constant_get_double(r), t1);
        } else if (ASR::is_a<ASR::ComplexConstant_t>(*args[0])) {
            ASR::ComplexConstant_t *c = ASR::down_cast<ASR::ComplexConstant_t>(ASRUtils::expr_value(args[0]));
            return ASRUtils::complex_constant_part_to_real(al, loc, c, false, t1);
        } else if (ASRUtils::extract_complex_r10(args[0], c10)) {
            // The real part of a complex(10) constant is a real(10) constant
            Vec<ASR::expr_t*> re; re.reserve(al, 1);
            re.push_back(al, ASR::expr_value0(
                ASR::down_cast<ASR::ComplexConstructor_t>(args[0])->m_re));
            return eval_Real(al, loc, t1, re, diag);
        } else {
            append_error(diag, "Invalid argument to `real` intrinsic", loc);
            return nullptr;
        }
    }

    static inline ASR::expr_t* instantiate_Real(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_real_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        function real(a) result(result)
            real :: a
            real :: result
            result = a
        end function
        */
        if (is_integer(*arg_types[0])) {
            body.push_back(al, b.Assignment(result, b.i2r_t(args[0], return_type)));
        } else if (is_real(*arg_types[0])) {
            body.push_back(al, b.Assignment(result, b.r2r_t(args[0], return_type)));
        } else if (is_complex(*arg_types[0])) {
            body.push_back(al, b.Assignment(result, b.c2r_t(args[0], return_type)));
        }
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Real

namespace Cmplx {

    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        if (x.n_args > 3)  {
            ASRUtils::require_impl(false, "Unexpected number of args, `cmplx` takes atleast 1 and atmost 3 arguments, found " + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        }
    }

    // The value of the real or integer constant `arg` as a binary128 value.
    static inline bool cmplx_part_r16(ASR::expr_t* arg, lf_float128 &v) {
        ASR::expr_t* value = ASRUtils::expr_value(arg);
        if (ASR::is_a<ASR::IntegerConstant_t>(*value)) {
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(value)) == 16) {
                v = lf_i128_to_f128(ASRUtils::extract_int128_value(value));
            } else {
                v = _lfortran_f128_from_int64(ASR::down_cast<ASR::IntegerConstant_t>(value)->m_n);
            }
        } else if (ASR::is_a<ASR::UnsignedIntegerConstant_t>(*value)) {
            v = _lfortran_f128_from_double(static_cast<double>(
                ASR::down_cast<ASR::UnsignedIntegerConstant_t>(value)->m_n));
        } else if (ASR::is_a<ASR::RealConstant_t>(*value)) {
            ASR::RealConstant_t* r = ASR::down_cast<ASR::RealConstant_t>(value);
            // kind=10 and kind=16 m_r is a pointer to the value's bytes
            int kind = ASRUtils::extract_kind_from_ttype_t(r->m_type);
            v = kind == 16 ? ASRUtils::real_constant_get_r16(r)
                : kind == 10 ? _lfortran_f128_from_long_double(
                    ASRUtils::real_constant_get_r10(r))
                : _lfortran_f128_from_double(r->m_r);
        } else {
            return false;
        }
        return true;
    }

    // The value of the real or integer constant `arg` as a double, rounded
    // once to the real kind `kind` of the result.
    static inline bool cmplx_part_double(ASR::expr_t* arg, int kind, double &v) {
        ASR::expr_t* value = ASRUtils::expr_value(arg);
        if (ASR::is_a<ASR::IntegerConstant_t>(*value)) {
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(value)) == 16) {
                lf_int128 v128 = ASRUtils::extract_int128_value(value);
                v = (kind == 4) ? static_cast<double>(lf_i128_to_f32(v128)) : lf_i128_to_f64(v128);
            } else {
                v = ASRUtils::int64_to_kind_double(
                    ASR::down_cast<ASR::IntegerConstant_t>(value)->m_n, kind);
            }
        } else if (ASR::is_a<ASR::UnsignedIntegerConstant_t>(*value)) {
            v = static_cast<double>(ASR::down_cast<ASR::UnsignedIntegerConstant_t>(value)->m_n);
        } else if (ASR::is_a<ASR::RealConstant_t>(*value)) {
            // kind=10 and kind=16 m_r is a pointer to the value's bytes
            ASR::RealConstant_t* r = ASR::down_cast<ASR::RealConstant_t>(value);
            v = ASRUtils::extract_kind_from_ttype_t(r->m_type) == 10
                ? ASRUtils::real10_to_kind_double(ASRUtils::real_constant_get_r10(r), kind)
                : ASRUtils::real_constant_get_double(r);
        } else {
            return false;
        }
        return true;
    }

    static ASR::expr_t *eval_Cmplx(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        ASRUtils::ASRBuilder b(al, loc);
        bool kind16 = ASRUtils::extract_kind_from_ttype_t(t1) == 16;
        if (ASR::is_a<ASR::ComplexConstant_t>(*args[0])) {
            // If the first argument is already a complex constant, construct
            // a complex constant of the requested return type `t1` to ensure
            // the kind matches (e.g., cmplx(complex(4), kind=8)).
            ASR::ComplexConstant_t* c = ASR::down_cast<ASR::ComplexConstant_t>(ASRUtils::expr_value(args[0]));
            if (kind16 && ASRUtils::complex_constant_is_r16(c)) {
                return ASRUtils::make_ComplexConstant_r16(al, loc,
                    ASRUtils::complex_constant_re_r16(c),
                    ASRUtils::complex_constant_im_r16(c), t1);
            }
            return b.complex_t(ASRUtils::complex_constant_re(c),
                ASRUtils::complex_constant_im(c), t1);
        }
        if (kind16) {
            lf_float128 re, im;
            if (!cmplx_part_r16(args[0], re)) {
                append_error(diag, "Invalid first argument to `cmplx` intrinsic", loc);
                return nullptr;
            }
            if (!cmplx_part_r16(args[1], im)) {
                append_error(diag, "Invalid second argument to `cmplx` intrinsic", loc);
                return nullptr;
            }
            return ASRUtils::make_ComplexConstant_r16(al, loc, re, im, t1);
        }
        double arg1_val = 0.0;
        double arg2_val = 0.0;
        int kind = ASRUtils::extract_kind_from_ttype_t(t1);
        if (!cmplx_part_double(args[0], kind, arg1_val)) {
            append_error(diag, "Invalid first argument to `cmplx` intrinsic", loc);
            return nullptr;
        }
        if (!cmplx_part_double(args[1], kind, arg2_val)) {
            append_error(diag, "Invalid second argument to `cmplx` intrinsic", loc);
            return nullptr;
        }
        return b.complex_t(arg1_val, arg2_val, t1);
    }

    static inline ASR::asr_t* create_Cmplx(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASRUtils::ASRBuilder b(al, loc);
        for (size_t i = 0; i < 2; i++) {
            if (!args[i]) continue;
            auto *type = ASRUtils::expr_type(args[i]);
            if (!is_integer(*type) && !is_unsigned_integer(*type) &&
                    !is_real(*type) && !(i == 0 && is_complex(*type))) {
                append_error(diag, i == 0 ?
                    "the first argument of 'cmplx' must be integer, real or complex" :
                    "the second argument of 'cmplx' must be integer or real", loc);
                return nullptr;
            }
        }
        if (args[0] == nullptr) {
                append_error(diag, "The first argument of `cmplx` intrinsic must be present", loc);
                return nullptr;
        } else if (ASR::is_a<ASR::Complex_t>(*ASRUtils::expr_type(args[0]))) {
            if (args[1]) {
                append_error(diag, "The first argument of `cmplx` intrinsic is of complex type, the second argument in this case must be absent", loc);
                return nullptr;
            }
        }
       
        ASR::ttype_t *return_type = complex32;
        ASR::expr_t *m_value = nullptr;
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 3);
        m_args.push_back(al, args[0]);
        if (args[1])  m_args.push_back(al, args[1]);
        else m_args.push_back(al, b.f32(0.0));
        if ( args[2] != nullptr ) {
            int kind = -1;
            if (!ASR::is_a<ASR::Integer_t>(*expr_type(args[2])) || !extract_value(ASRUtils::expr_value(args[2]), kind)) {
                append_error(diag, "`kind` argument of the `Cmplx` function must be a scalar Integer constant", args[2]->base.loc);
                return nullptr;
            }
            return_type = type_with_kind(al, return_type, kind);
            // Cast KIND argument to int32 if it has a larger integer kind (e.g., from ILP64)
            ASR::expr_t* kind_arg = args[2];
            if (extract_kind_from_ttype_t(expr_type(args[2])) != 4) {
                kind_arg = b.i2i_t(args[2], int32);
            }
            m_args.push_back(al, kind_arg);
        } else {
            m_args.push_back(al, args[2]);
        }
        for( size_t i = 0; i < 2; i++ ) {
            ASR::ttype_t* type = ASRUtils::expr_type(m_args[i]);
            if (ASRUtils::is_array(type)) {
                ASR::dimension_t* m_dims = nullptr;
                size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, m_dims);
                return_type = ASRUtils::make_Array_t_util(al, type->base.loc, return_type, m_dims, n_dims, ASR::abiType::Source, false, ASR::array_physical_typeType::DescriptorArray);
                break;
            }
        }

        if (is_complex(*expr_type(args[0])) && !ASRUtils::is_array(return_type) &&
                !ASRUtils::is_array(expr_type(args[0])) && expr_value(args[0])) {
            // A conversion from or to complex(10) or complex(16) is folded
            // here, the others below.
            ASR::expr_t* arg_value = expr_value(args[0]);
            int return_kind = extract_kind_from_ttype_t(return_type);
            std::complex<long double> c10;
            if (return_kind == 10 || ASRUtils::extract_complex_r10(arg_value, c10)) {
                // A complex(10) constant is a ComplexConstructor
                m_value = ASRUtils::fold_wide_complex_cast(al, loc, arg_value,
                    ASR::cast_kindType::ComplexToComplex, return_type);
            } else if (ASR::is_a<ASR::ComplexConstant_t>(*arg_value) && (return_kind == 16 ||
                    ASRUtils::complex_constant_is_r16(
                        ASR::down_cast<ASR::ComplexConstant_t>(arg_value)))) {
                m_value = ASRUtils::fold_complex_cast(al, loc,
                    ASR::down_cast<ASR::ComplexConstant_t>(arg_value),
                    ASR::cast_kindType::ComplexToComplex, return_type);
            }
        }
        if (!is_wide_float_kind(extract_kind_from_ttype_t(return_type)) && all_args_evaluated(m_args)) {
            Vec<ASR::expr_t*> args_values; args_values.reserve(al, 3);
            args_values.push_back(al, expr_value(m_args[0]));
            args_values.push_back(al, expr_value(m_args[1]));
            args_values.push_back(al, expr_value(m_args[2]));
            m_value = eval_Cmplx(al, loc, return_type, args_values, diag);
            if (diag.has_error()) {
                return nullptr;
            }
        }
        if (is_wide_float_kind(extract_kind_from_ttype_t(return_type)) && !ASRUtils::is_array(return_type) &&
                !is_complex(*expr_type(args[0])) && !ASRUtils::is_array(expr_type(args[0])) &&
                !ASRUtils::is_array(expr_type(m_args[1])) && all_args_evaluated(m_args)) {
            // A constant complex(16) value is a ComplexConstant of binary128
            // parts; a constant complex(10) value is a constructor from two
            // real(10) constants, as a ComplexConstant holds no x87 parts.
            int part_kind = extract_kind_from_ttype_t(return_type);
            ASR::ttype_t* part_type = ASRUtils::TYPE(ASR::make_Real_t(al, loc, part_kind));
            auto to_part = [&](ASR::expr_t* a) -> ASR::expr_t* {
                if (is_integer(*expr_type(a))) {
                    return EXPR(ASRUtils::make_Cast_t_value(al, loc, a,
                        ASR::cast_kindType::IntegerToReal, part_type));
                } else if (is_real(*expr_type(a)) && extract_kind_from_ttype_t(expr_type(a)) == part_kind) {
                    return a;
                } else if (is_real(*expr_type(a))) {
                    return EXPR(ASRUtils::make_Cast_t_value(al, loc, a,
                        ASR::cast_kindType::RealToReal, part_type));
                }
                return nullptr;
            };
            ASR::expr_t* re = to_part(m_args[0]);
            ASR::expr_t* im = to_part(m_args[1]);
            ASR::expr_t* re_value = re ? expr_value(re) : nullptr;
            ASR::expr_t* im_value = im ? expr_value(im) : nullptr;
            if (part_kind == 10) {
                if (re && im && is_value_constant(re_value) && is_value_constant(im_value)) {
                    m_value = EXPR(ASR::make_ComplexConstructor_t(al, loc, re, im, return_type, nullptr));
                }
            } else if (re_value && im_value && ASR::is_a<ASR::RealConstant_t>(*re_value) &&
                    ASR::is_a<ASR::RealConstant_t>(*im_value)) {
                m_value = ASRUtils::make_ComplexConstant_r16(al, loc,
                    ASRUtils::real_constant_get_r16(ASR::down_cast<ASR::RealConstant_t>(re_value)),
                    ASRUtils::real_constant_get_r16(ASR::down_cast<ASR::RealConstant_t>(im_value)),
                    return_type);
            }
        }
        return ASR::make_IntrinsicElementalFunction_t(al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::Cmplx), m_args.p, m_args.n, 0, return_type, m_value);
    }

    static inline ASR::expr_t* instantiate_Cmplx(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_cmplx_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        fill_func_arg("kind", int32);
                
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        function cmplx(a) result(result)
            any :: a
            cmplx :: result
            result = a
        end function
        */
        // A real part of another kind than the result is converted explicitly
        // when kind=10 is involved, as the backend does not infer conversions.
        ASR::ttype_t* part_type = ASRUtils::TYPE(ASR::make_Real_t(al, loc,
            ASRUtils::extract_kind_from_ttype_t(return_type)));
        auto to_part = [&](ASR::expr_t* a, ASR::ttype_t* a_type) -> ASR::expr_t* {
            int a_kind = ASRUtils::extract_kind_from_ttype_t(a_type);
            int r_kind = ASRUtils::extract_kind_from_ttype_t(return_type);
            if (a_kind != r_kind && (a_kind == 10 || r_kind == 10)) {
                return b.r2r_t(a, part_type);
            }
            return a;
        };
        if (is_integer(*arg_types[0])) {
            if (is_integer(*arg_types[1])) {
                body.push_back(al, b.Assignment(result, EXPR(ASR::make_ComplexConstructor_t(al, loc, b.i2r_t(args[0], part_type),  b.i2r_t(args[1], part_type), return_type, nullptr))));
            } else if (is_real(*arg_types[1])) {
                body.push_back(al, b.Assignment(result, EXPR(ASR::make_ComplexConstructor_t(al, loc, b.i2r_t(args[0], part_type),  to_part(args[1], arg_types[1]), return_type, nullptr))));
            }
        } else if (is_real(*arg_types[0])) {
            if (is_integer(*arg_types[1])) {
                body.push_back(al, b.Assignment(result, EXPR(ASR::make_ComplexConstructor_t(al, loc, to_part(args[0], arg_types[0]), b.i2r_t(args[1], part_type), return_type, nullptr))));
            } else if (is_real(*arg_types[1])) {
                body.push_back(al, b.Assignment(result, EXPR(ASR::make_ComplexConstructor_t(al, loc, to_part(args[0], arg_types[0]),  to_part(args[1], arg_types[1]), return_type, nullptr))));
            }
        } else if (is_complex(*arg_types[0])) {
            if (ASRUtils::check_equal_type(ASRUtils::expr_type(args[0]), return_type, args[0], nullptr)) {
                body.push_back(al, b.Assignment(result, args[0]));
            } else {
                body.push_back(al, b.Assignment(result, b.c2c_t(args[0], return_type)));
            }
        } else {
            throw LCompilersException("Invalid argument to `cmplx` intrinsic");
        }
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Cmplx

namespace Mergebits {

    static ASR::expr_t *eval_Mergebits(Allocator &al, const Location &loc,
        ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        // The constants are sign-extended from their kind, so merging all 64
        // bits yields the sign-extended result of that kind.
        if (ASRUtils::extract_kind_from_ttype_t(t1) == 16) {
            lf_int128 a = ASRUtils::extract_int128_value(args[0]);
            lf_int128 b = ASRUtils::extract_int128_value(args[1]);
            lf_int128 mask = ASRUtils::extract_int128_value(args[2]);
            lf_int128 res = lf_i128_or(lf_i128_and(a, mask), lf_i128_and(b, lf_i128_not(mask)));
            return ASRUtils::make_IntegerConstant_i16(al, loc, res, t1);
        }
        int64_t a = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
        int64_t b = ASR::down_cast<ASR::IntegerConstant_t>(args[1])->m_n;
        int64_t mask = ASR::down_cast<ASR::IntegerConstant_t>(args[2])->m_n;
        int64_t result = (a & mask) | (b & ~mask);
        return make_ConstantWithType(make_IntegerConstant_t, result, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Mergebits(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_mergebits_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("a", arg_types[0]);
        fill_func_arg("b", arg_types[1]);
        fill_func_arg("mask", arg_types[2]);
        auto result = declare(fn_name, return_type, ReturnVar);
        auto itr = declare("i", arg_types[0], Local);
        auto mask = declare("m", arg_types[0], Local);
        auto numberofbits = declare("n", arg_types[0], Local);

        LCOMPILERS_ASSERT(ASRUtils::extract_kind_from_ttype_t(arg_types[0]) == ASRUtils::extract_kind_from_ttype_t(arg_types[1]));
        LCOMPILERS_ASSERT(ASRUtils::extract_kind_from_ttype_t(arg_types[0]) == ASRUtils::extract_kind_from_ttype_t(arg_types[2]));

        body.push_back(al, b.Assignment(result, b.i_t(0, arg_types[0])));
        body.push_back(al, b.Assignment(itr, b.i_t(0, arg_types[0])));
        body.push_back(al, b.Assignment(mask, args[2]));
        body.push_back(al, b.Assignment(numberofbits, b.Mul(b.i_t(8, arg_types[0]),
                           b.i_t(ASRUtils::extract_kind_from_ttype_t(arg_types[0]), arg_types[0]))));
        body.push_back(al, b.While(b.Lt(itr, numberofbits), {
            b.If(b.NotEq(b.i_t(0, arg_types[0]), b.And(mask, b.BitLshift(b.i_t(1, arg_types[0]), itr, arg_types[0]))), {
                b.Assignment(result, b.Or(result, b.And(args[0], b.BitLshift(b.i_t(1, arg_types[0]), itr, arg_types[0]))))
            }, {
                b.Assignment(result, b.Or(result, b.And(args[1], b.BitLshift(b.i_t(1, arg_types[0]), itr, arg_types[0]))))
            }),
            b.Assignment(itr, b.Add(itr, b.i_t(1, arg_types[0]))),
        }));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Mergebits

namespace Leadz {

    static ASR::expr_t *eval_Leadz(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int64_t kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        int64_t leading_zeros = (kind == 16)
            ? lf_i128_clz(ASRUtils::extract_int128_value(args[0]))
            : ASRUtils::compute_leading_zeros(ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n, kind);
        t1 = type_with_kind(al, t1, 4);
        return make_ConstantWithType(make_IntegerConstant_t, leading_zeros, t1, loc);
    }

    static inline ASR::expr_t* instantiate_Leadz(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_leadz_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("n", arg_types[0]);
        auto result = declare(fn_name, arg_types[0], ReturnVar);
        auto total_bits = declare("r", arg_types[0], Local);
        auto number = declare("num", arg_types[0], Local);
        /*
        function leadz(n) result(result)
            integer :: n, k, total_bits
            integer :: result
            k = kind(n)
            total_bits = 32
            if (k == 8) total_bits = 64
            if (n<0) then
                result = 0
            else
                do while (total_bits > 0)
                    if (mod(n,2) == 0) then
                        result = result + 1
                    else
                        result = 0
                    end if
                    n = n/2
                    total_bits = total_bits - 1
                end do
            end if
        end function
        */
        body.push_back(al, b.Assignment(result, b.i_t(0, arg_types[0])));
        body.push_back(al, b.Assignment(number, args[0]));
        body.push_back(al, b.Assignment(total_bits, b.i_t(8*ASRUtils::extract_kind_from_ttype_t(arg_types[0]), arg_types[0])));
        body.push_back(al, b.If(b.Lt(number, b.i_t(0, arg_types[0])), {
            b.Assignment(result, b.i_t(0, arg_types[0]))
        }, {
            b.While(b.Gt(total_bits, b.i_t(0, arg_types[0])), {
                b.If(b.Eq(b.CallIntrinsic(scope, {arg_types[0], arg_types[0]},
                    {number, b.i_t(2, arg_types[0])}, return_type, 0, Mod::instantiate_Mod), b.i_t(0, arg_types[0])), {
                    b.Assignment(result, b.Add(result, b.i_t(1, arg_types[0])))
                }, {
                    b.Assignment(result, b.i_t(0, arg_types[0]))
                }),
                b.Assignment(number, b.Div(number, b.i_t(2, arg_types[0]))),
                b.Assignment(total_bits, b.Sub(total_bits, b.i_t(1, arg_types[0]))),
            }),
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Leadz

namespace Ishftc {

    static ASR::expr_t *eval_Ishftc(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int kind = ASRUtils::extract_kind_from_ttype_t(ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_type);
        int64_t shift_signed = 0;
        int64_t bits_size_i64 = 0;
        if (!ASRUtils::extract_int64_from_constant(args[1], shift_signed) ||
                !ASRUtils::extract_int64_from_constant(args[2], bits_size_i64) ||
                bits_size_i64 <= 0 || bits_size_i64 > 8 * kind) {
            append_error(diag, "The SIZE argument must be greater than zero and less than or equal to BIT_SIZE('I')", loc);
            return nullptr;
        }
        uint32_t bits_size = static_cast<uint32_t>(bits_size_i64);
        if (std::abs(shift_signed) > bits_size) {
            append_error(diag, "The SHIFT argument must be less than or equal to the of SIZE argument", loc);
            return nullptr;
        }
        bool negative_shift = (shift_signed < 0);
        uint32_t shift = static_cast<uint32_t>(std::abs(shift_signed));

        if (kind == 16) {
            lf_int128 val = ASRUtils::extract_int128_value(args[0]);
            lf_int128 mask = (bits_size == 128)
                ? lf_i128_from_i64(-1)
                : lf_i128_sub(lf_i128_shl(lf_i128_one(), static_cast<int>(bits_size)), lf_i128_one());
            lf_int128 high = lf_i128_and(val, lf_i128_not(mask));
            lf_int128 low = lf_i128_and(val, mask);
            lf_int128 result;
            if (shift == 0 || shift == bits_size) {
                result = val;
            } else if (negative_shift) {
                lf_int128 rot = lf_i128_or(
                    lf_i128_lshr(low, static_cast<int>(shift)),
                    lf_i128_and(lf_i128_shl(low, static_cast<int>(bits_size - shift)), mask));
                result = lf_i128_or(high, rot);
            } else {
                lf_int128 rot = lf_i128_or(
                    lf_i128_and(lf_i128_shl(low, static_cast<int>(shift)), mask),
                    lf_i128_lshr(low, static_cast<int>(bits_size - shift)));
                result = lf_i128_or(high, rot);
            }
            return ASRUtils::make_IntegerConstant_i16(al, loc, result, t1);
        }

        uint64_t val = mask_to_kind(ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n, kind);
        uint32_t max_bits_size = 64;
        if (shift > max_bits_size) {
            append_error(diag, "The absolute value of SHIFT argument must be less than SIZE", loc);
            return nullptr;
        }

        // Rotate only the low `bits_size` bits of val; leave the higher bits
        // unchanged. The high bits are captured before the rotation and OR'd
        // back into the result, so they survive even when bits_size < bit_width.
        // 64-bit literals (0ULL/1ULL) keep the mask correct on LLP64 targets (MSVC).
        uint64_t mask = (bits_size == max_bits_size)
            ? ~0ULL
            : ((1ULL << bits_size) - 1ULL);
        uint64_t high = val & ~mask;
        uint64_t low = val & mask;
        uint64_t result;
        if (shift == 0 || shift == bits_size) {
            // No rotation: the low bits stay where they are.
            result = val;
        } else if (negative_shift) {
            result = high | ((low >> shift) | ((low << (bits_size - shift)) & mask));
        } else {
            result = high | (((low << shift) & mask) | (low >> (bits_size - shift)));
        }
        return make_ConstantWithType(make_IntegerConstant_t,
            sign_extend_to_kind(result, kind), t1, loc);
    }

    static inline ASR::expr_t* instantiate_Ishftc(Allocator & al, const Location & loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        if (ASRUtils::extract_kind_from_ttype_t(arg_types[0]) == 16) {
            std::string new_name = "_lcompilers_ishftc_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value);
            declare_basic_variables(new_name);
            if (new_args.p[1].m_value && ASRUtils::extract_kind_from_ttype_t(arg_types[1]) != 16) {
                new_args.p[1].m_value = b.i2i_t(new_args.p[1].m_value, return_type);
            }
            if (new_args.p[2].m_value && ASRUtils::extract_kind_from_ttype_t(arg_types[2]) != 16) {
                new_args.p[2].m_value = b.i2i_t(new_args.p[2].m_value, return_type);
            }
            if (scope->get_symbol(new_name)) {
                ASR::symbol_t *s = scope->get_symbol(new_name);
                ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
                return b.Call(s, new_args, expr_type(f->m_return_var));
            }
            fill_func_arg("n", return_type);
            fill_func_arg("shift", return_type);
            fill_func_arg("sz", return_type);
            auto result = declare(new_name, return_type, ReturnVar);
            auto mask = declare("mask", return_type, Local);
            auto high = declare("high", return_type, Local);
            auto low = declare("low", return_type, Local);
            auto s = declare("s", return_type, Local);
            body.push_back(al, b.If(b.Eq(args[2], b.i_t(128, return_type)), {
                b.Assignment(mask, b.i_t(-1, return_type))
            }, {
                b.Assignment(mask, b.Not(b.BitLshift(b.i_t(-1, return_type), args[2], return_type)))
            }));
            body.push_back(al, b.Assignment(high, b.And(args[0], b.Not(mask))));
            body.push_back(al, b.Assignment(low, b.And(args[0], mask)));
            body.push_back(al, b.If(b.Or(b.Eq(args[1], b.i_t(0, return_type)),
                    b.Or(b.Eq(args[1], args[2]), b.Eq(args[1], b.i_neg(args[2], return_type)))), {
                b.Assignment(result, args[0])
            }, {
                b.If(b.Lt(args[1], b.i_t(0, return_type)), {
                    b.Assignment(s, b.i_neg(args[1], return_type)),
                    b.Assignment(result, b.Or(high, b.Or(
                        b.LBitRshift(low, s, return_type),
                        b.And(b.BitLshift(low, b.Sub(args[2], s), return_type), mask))))
                }, {
                    b.Assignment(result, b.Or(high, b.Or(
                        b.And(b.BitLshift(low, args[1], return_type), mask),
                        b.LBitRshift(low, b.Sub(args[2], args[1]), return_type))))
                })
            }));
            ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, new_symbol);
            return b.Call(new_symbol, new_args, return_type);
        }
        std::string c_func_name;
        Vec<ASR::ttype_t*> arg_types2; arg_types2.reserve(al, 1);   // keeping x and size always int64 to maintain uniformity
        arg_types2.push_back(al, arg_types[0]);
        arg_types2.push_back(al, int64);         
        arg_types2.push_back(al, int64);
        if(ASRUtils::extract_kind_from_ttype_t(arg_types[0]) == 4){
            c_func_name = "_lfortran_sishftc";
        } else {
            c_func_name = "_lfortran_dishftc";
        }
        std::string new_name = "_lcompilers_ishftc_"+ type_to_str_python_expr(arg_types[0], new_args[0].m_value);

        declare_basic_variables(new_name);
        if (new_args.p[1].m_value && ASRUtils::extract_kind_from_ttype_t(arg_types[1]) != 8) {
            new_args.p[1].m_value = b.i2i_t(new_args.p[1].m_value, int64);
        }
        if (new_args.p[2].m_value && ASRUtils::extract_kind_from_ttype_t(arg_types[2]) != 8) {
            new_args.p[2].m_value = b.i2i_t(new_args.p[2].m_value, int64);
        }
        if (scope->get_symbol(new_name)) {
            ASR::symbol_t *s = scope->get_symbol(new_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, expr_type(f->m_return_var));
        }
        fill_func_arg("n", arg_types2[0]);
        fill_func_arg("x", arg_types2[1]);
        fill_func_arg("size", arg_types2[2]);
        auto result = declare(new_name, return_type, ReturnVar);
        {
            ASR::symbol_t *s = b.create_c_func(c_func_name, fn_symtab, return_type, 3, arg_types2);
            fn_symtab->add_symbol(c_func_name, s);
            dep.push_back(al, s2c(al, c_func_name));
            body.push_back(al, b.Assignment(result, b.Call(s, args, return_type)));
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.Call(new_symbol, new_args, return_type);
    }

} // namespace Ishftc

namespace Hypot {

    static ASR::expr_t *eval_Hypot(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int kind = ASRUtils::extract_kind_from_ttype_t(t1);
        if (kind == 16) {
            lf_float128 a = ASRUtils::real_constant_get_r16(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            lf_float128 b = ASRUtils::real_constant_get_r16(
                ASR::down_cast<ASR::RealConstant_t>(args[1]));
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_hypot(a, b), t1);
        }
        // Kind 10 stores a pointer in m_r, not the numeric value.
        if (kind == 10) {
            long double a = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            long double b = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[1]));
            return ASRUtils::make_RealConstant_r10(al, loc, hypotl(a, b), t1);
        }
        if (kind == 4) {
            float a = static_cast<float>(ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r);
            float b = static_cast<float>(ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r);
            return ASRUtils::make_RealConstant_util(al, loc, std::hypot(a, b), t1);
        } else {
            double a = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            double b = ASR::down_cast<ASR::RealConstant_t>(args[1])->m_r;
            return ASRUtils::make_RealConstant_util(al, loc, std::hypot(a, b), t1);
        }
    }

    static inline ASR::expr_t* instantiate_Hypot(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_optimization_hypot_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name, arg_types[0], ReturnVar);
        // Hybrid algorithm:
        // - Normal values: pow(x**2 + y**2, 0.5) (matches existing `abs(complex)` lowering behavior)
        // - Extreme values: scaled algorithm to avoid overflow/underflow
        ASR::ttype_t* real_type = arg_types[0];
        int kind = ASRUtils::extract_kind_from_ttype_t(real_type);
        // Threshold above which naive formula might overflow (sqrt(HUGE/2))
        // kind=4: ~1.3e19, kind=8: ~9.5e153
        double threshold_high = (kind == 4) ? 1.3e19 : 9.5e153;
        // Threshold below which naive formula might underflow (sqrt(TINY))
        // kind=4: ~1.1e-19, kind=8: ~1.5e-154
        double threshold_low = (kind == 4) ? 1.1e-19 : 1.5e-154;

        auto abs_x = declare("_lcompilers_hypot_abs_x", real_type, Local);
        auto abs_y = declare("_lcompilers_hypot_abs_y", real_type, Local);
        auto scale = declare("_lcompilers_hypot_scale", real_type, Local);

        body.push_back(al, b.If(b.GtE(args[0], b.f_t(0, real_type)), {
            b.Assignment(abs_x, args[0])
        }, {
            b.Assignment(abs_x, b.f_neg(args[0], real_type))
        }));
        body.push_back(al, b.If(b.GtE(args[1], b.f_t(0, real_type)), {
            b.Assignment(abs_y, args[1])
        }, {
            b.Assignment(abs_y, b.f_neg(args[1], real_type))
        }));

        body.push_back(al, b.If(b.GtE(abs_x, abs_y), {
            b.Assignment(scale, abs_x)
        }, {
            b.Assignment(scale, abs_y)
        }));

        // NaN check: if either input is NaN, result must be NaN
        // NaN is detected by x != x (only true for NaN)
        body.push_back(al, b.If(b.Or(b.NotEq(args[0], args[0]),
                                      b.NotEq(args[1], args[1])), {
            b.Assignment(result, b.Add(args[0], args[1]))
        }, {
        b.If(b.Eq(scale, b.f_t(0, real_type)), {
            b.Assignment(result, b.f_t(0, real_type))
        }, {
            b.If(
                b.Or(b.Gt(scale, b.f_t(threshold_high, real_type)),
                     b.Lt(scale, b.f_t(threshold_low, real_type))), {
                    // Scaled algorithm: result = scale * sqrt( (x/scale)^2 + (y/scale)^2 )
                    b.Assignment(result, b.Mul(scale,
                        b.Pow(b.Add(b.Pow(b.Div(abs_x, scale), b.f_t(2, real_type)),
                                    b.Pow(b.Div(abs_y, scale), b.f_t(2, real_type))),
                              b.f_t(0.5, real_type))))
                }, {
                    b.Assignment(result,
                        b.Pow(b.Add(b.Pow(args[0], b.f_t(2, real_type)),
                                    b.Pow(args[1], b.f_t(2, real_type))),
                              b.f_t(0.5, real_type)))
                })
        })
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Hypot

namespace ToLowerCase {

    static ASR::expr_t *eval_ToLowerCase(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {

        std::string str = string_value(ASR::down_cast<ASR::StringConstant_t>(args[0]));
        std::transform(str.begin(), str.end(), str.begin(), [](unsigned char c) { return std::tolower(c); });
        return make_ConstantWithType(make_StringConstant_t, s2c(al, str), t1, loc);
    }

    static inline ASR::expr_t* instantiate_ToLowerCase(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lfortran_tolowercase");
        fill_func_arg("str", b.String(nullptr, ASR::AssumedLength));
        ASR::ttype_t* char_type = ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, 
            ASRUtils::EXPR(ASR::make_StringLen_t(al, loc, args[0], int32, nullptr)), 
            ASR::ExpressionLength, ASR::DescriptorString));
        auto result = declare("result", char_type, ReturnVar);
        auto itr = declare("i", int32, Local);
        auto str_len = declare("str_len", int32, Local);

        /*
        function toLowerCase(str) result(result)
            character(*) :: str
            character(len=len(str)) :: result
            integer :: i, str_len
            i = 1
            str_len = len(str)
            do while (i < str_len)
                if (result(i:i) >= 'A' .and. result(i:i) <= 'Z') then
                    result(i:i) = char(ichar(result(i:i)) + ichar('a') - ichar('A'))
                else
                    result(i:i) = str(i:i)
                end if
                i = i + 1
            end do
        end function
        */

        body.push_back(al, b.Assignment(itr, b.i32(1)));
        body.push_back(al, b.Assignment(str_len, b.StringLen(args[0] /* str */)));
        body.push_back(al, b.While(b.LtE(itr, str_len), {
            b.If(b.And(b.GtE(ASRUtils::EXPR(ASR::make_Ichar_t(al, loc, ASRUtils::EXPR(ASR::make_StringItem_t(al, loc, args[0], itr, char_type, nullptr)), int32, nullptr)), b.Ichar("A", arg_types[0], int32)),
                b.LtE(ASRUtils::EXPR(ASR::make_Ichar_t(al, loc, ASRUtils::EXPR(ASR::make_StringItem_t(al, loc, args[0], itr, char_type, nullptr)), int32, nullptr)), b.Ichar("Z", arg_types[0], int32))), {
                b.Assignment(b.StringItem(result, itr), 
                                b.BitCast(
                                    b.i2i_t(
                                        b.Sub(
                                            b.Add(
                                                ASRUtils::EXPR(ASR::make_Ichar_t(al, loc, ASRUtils::EXPR(ASR::make_StringItem_t(al, loc, args[0], itr, char_type, nullptr)), int32, nullptr)),
                                                b.Ichar("a", arg_types[0], int32)
                                            ),
                                            b.Ichar("A", arg_types[0], int32)
                                        ),
                                        int8
                                    ), 
                                    b.StringItem(result, itr)
                                )
                            )
            }, {
                b.Assignment(b.StringItem(result, itr), ASRUtils::EXPR(ASR::make_StringItem_t(al, loc, args[0], itr, char_type, nullptr)))
            }),
            b.Assignment(itr, b.Add(itr, b.i32(1))),
        }));
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace ToLowerCase

namespace SelectedIntKind {

    static ASR::expr_t *eval_SelectedIntKind(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        lf_int128 v128 = ASRUtils::extract_int128_value(args[0]);
        ASRUtils::ASRBuilder b(al, loc);
        int64_t result;
        if (lf_i128_cmp(v128, lf_i128_from_i64(2)) <= 0) {
            result = 1;
        } else if (lf_i128_cmp(v128, lf_i128_from_i64(4)) <= 0) {
            result = 2;
        } else if (lf_i128_cmp(v128, lf_i128_from_i64(9)) <= 0) {
            result = 4;
        } else if (lf_i128_cmp(v128, lf_i128_from_i64(18)) <= 0) {
            result = 8;
        } else if (lf_i128_cmp(v128, lf_i128_from_i64(38)) <= 0) {
            result = 16;
        } else {
            result = -1;
        }
        return b.i32(result);
    }

    static inline ASR::expr_t* instantiate_SelectedIntKind(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_selected_int_kind_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, int32, ReturnVar);
        auto number = declare("num", arg_types[0], Local);
        body.push_back(al, b.Assignment(number, args[0]));
        body.push_back(al, b.If(b.LtE(number, b.i_t(2, arg_types[0])), {
            b.Assignment(result, b.i32(1))
        }, {
            b.If(b.LtE(number, b.i_t(4, arg_types[0])), {
                b.Assignment(result, b.i32(2))
            }, {
                b.If(b.LtE(number, b.i_t(9, arg_types[0])), {
                    b.Assignment(result, b.i32(4))
                }, {
                    b.If(b.LtE(number, b.i_t(18, arg_types[0])), {
                        b.Assignment(result, b.i32(8))
                    }, {
                        b.If(b.LtE(number, b.i_t(38, arg_types[0])), {
                            b.Assignment(result, b.i32(16))
                        }, {
                            b.Assignment(result, b.i32(-1))
                        })
                    })
                })
            })
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace SelectedIntKind

namespace SelectedRealKind {

    // The real kinds of the target, the same ones the intrinsic
    // iso_fortran_env module lists as real_kinds
    static inline std::vector<RealKindSpec> supported_real_kinds() {
        return get_supported_real_kinds(get_active_c_long_double_kind());
    }

    // Fortran failure codes when no kind satisfies both requests:
    // -1 precision unavailable, -2 range unavailable,
    // -3 neither, -4 each available but not in one kind.
    static inline int64_t selected_real_kind_failure(bool precision_available,
            bool range_available) {
        if (precision_available && range_available) {
            return -4;
        }
        if (precision_available) {
            return -2;
        }
        if (range_available) {
            return -1;
        }
        return -3;
    }

    // p and r are int64, not the source integer kind. Range thresholds 307
    // and 4931 do not fit in integer(1); narrowing either side is wrong.
    static inline int64_t selected_real_kind_value(int64_t p, int64_t r,
            int64_t radix) {
        if (radix != 2) {
            return -5;
        }
        std::vector<RealKindSpec> kinds = supported_real_kinds();
        int n = kinds.size();
        bool precision_available = false;
        bool range_available = false;
        for (int i = 0; i < n; i++) {
            int64_t precision_threshold = kinds[i].precision;
            int64_t range_threshold = kinds[i].range;
            bool precision_ok = p <= precision_threshold;
            bool range_ok = r <= range_threshold;
            if (precision_ok && range_ok) {
                return kinds[i].kind;
            }
            precision_available = precision_available || precision_ok;
            range_available = range_available || range_ok;
        }
        return selected_real_kind_failure(precision_available, range_available);
    }

    static inline ASR::expr_t *eval_SelectedRealKind(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASRUtils::ASRBuilder b(al, loc);
        auto clamp_i64 = [](const ASR::expr_t* e) -> int64_t {
            int64_t out = 0;
            if (ASRUtils::extract_int64_from_constant(e, out)) {
                return out;
            }
            lf_int128 v = ASRUtils::extract_int128_value(e);
            return lf_i128_is_neg(v) ? std::numeric_limits<int64_t>::min()
                                     : std::numeric_limits<int64_t>::max();
        };
        int64_t p = clamp_i64(args[0]);
        int64_t r = clamp_i64(args[1]);
        int64_t radix = clamp_i64(args[2]);
        return b.i32(selected_real_kind_value(p, r, radix));
    }

    static inline ASR::expr_t* instantiate_SelectedRealKind(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_selected_real_kind_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        fill_func_arg("y", arg_types[1]);
        fill_func_arg("z", arg_types[2]);
        auto result = declare(fn_name, int32, ReturnVar);
        auto p = declare("p", arg_types[0], Local);
        auto r = declare("r", arg_types[1], Local);
        auto radix = declare("radix", arg_types[2], Local);

        body.push_back(al, b.Assignment(p, args[0]));
        body.push_back(al, b.Assignment(r, args[1]));
        body.push_back(al, b.Assignment(radix, args[2]));
        // 307 and 4931 do not fit in integer(1). Widen before every threshold
        // compare so the constants stay 307 and 4931, matching
        // selected_real_kind_value. Radix stays in its own kind.
        auto p_wide = declare("p_wide", int64, Local);
        auto r_wide = declare("r_wide", int64, Local);
        body.push_back(al, b.Assignment(p_wide, b.i2i_t(p, int64)));
        body.push_back(al, b.Assignment(r_wide, b.i2i_t(r, int64)));

        // Same kinds, thresholds, and failure codes as selected_real_kind_value.
        std::vector<RealKindSpec> kinds = supported_real_kinds();
        int n = kinds.size();
        auto found_precision = declare("found_precision", logical, Local);
        auto found_range = declare("found_range", logical, Local);
        std::vector<ASR::stmt_t*> choice = {
            b.Assignment(found_precision, b.logical_false()),
            b.Assignment(found_range, b.logical_false())
        };
        for (int i = 0; i < n; i++) {
            choice.push_back(b.If(
                b.LtE(p_wide, b.i64(kinds[i].precision)),
                {b.Assignment(found_precision, b.logical_true())}, {}));
            choice.push_back(b.If(
                b.LtE(r_wide, b.i64(kinds[i].range)),
                {b.Assignment(found_range, b.logical_true())}, {}));
        }
        choice.push_back(b.If(b.And(found_precision, found_range), {
            b.Assignment(result, b.i32(-4))
        }, {
            b.If(found_precision, {
                b.Assignment(result, b.i32(-2))
            }, {
                b.If(found_range, {
                    b.Assignment(result, b.i32(-1))
                }, {
                    b.Assignment(result, b.i32(-3))
                })
            })
        }));
        for (int i = n - 1; i >= 0; i--) {
            choice = {b.If(b.And(
                    b.LtE(p_wide, b.i64(kinds[i].precision)),
                    b.LtE(r_wide, b.i64(kinds[i].range))),
                {b.Assignment(result, b.i32(kinds[i].kind))}, choice)};
        }
        body.push_back(al, b.If(b.NotEq(radix, b.i_t(2, arg_types[2])), {
            b.Assignment(result, b.i32(-5))
        }, choice));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace SelectedRealKind

namespace SelectedCharKind {

    static inline ASR::expr_t *eval_SelectedCharKind(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int64_t kind;
        ASRUtils::ASRBuilder b(al, loc);
        std::string lowercase_name = to_lower(string_value(
            ASR::down_cast<ASR::StringConstant_t>(args[0])));
        if (lowercase_name == "ascii" || lowercase_name == "default") {
            kind = 1;
        } else if (lowercase_name == "iso_10646") {
            kind = 4;
        } else {
            kind = -1;
        }
        return b.i32(kind);
    }

    static inline ASR::expr_t* instantiate_SelectedCharKind(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_selected_char_kind_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);

        ASR::expr_t* func_call_lowercase = b.CallIntrinsic(scope, {arg_types[0]},
                                    {args[0]}, arg_types[0], 0, ToLowerCase::instantiate_ToLowerCase);
        body.push_back(al, b.If(b.Or(b.Eq(func_call_lowercase, b.StringConstant("ascii", arg_types[0])),
            b.Eq(func_call_lowercase, b.StringConstant("default", arg_types[0]))), {
            b.Assignment(result, b.i_t(1, return_type))
        }, {
            b.If(b.Eq(func_call_lowercase, b.StringConstant("iso_10646", arg_types[0])), {
                b.Assignment(result, b.i_t(4, return_type))
            }, {
                b.Assignment(result, b.i_t(-1, return_type))
            })
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace SelectedCharKind

namespace SelectedLogicalKind {

    static inline ASR::expr_t *eval_SelectedLogicalKind(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int64_t bits = 0;
        if (!ASRUtils::extract_int64_from_constant(args[0], bits)) {
            lf_int128 v = ASRUtils::extract_int128_value(args[0]);
            bits = lf_i128_is_neg(v) ? std::numeric_limits<int64_t>::min()
                                     : std::numeric_limits<int64_t>::max();
        }
        int64_t kind;
        if (bits <= 8) {
            kind = 1;
        } else if (bits <= 16) {
            kind = 2;
        } else if (bits <= 32) {
            kind = 4;
        } else if (bits <= 64) {
            kind = 8;
        } else if (bits <= 128) {
            kind = 16;
        } else {
            kind = -1;
        }
        ASRUtils::ASRBuilder b(al, loc);
        return b.i32(kind);
    }

    static inline ASR::expr_t* instantiate_SelectedLogicalKind(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_selected_logical_kind_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("bits", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);

        body.push_back(al, b.If(b.LtE(args[0], b.i_t(8, arg_types[0])), {
            b.Assignment(result, b.i_t(1, return_type))
        }, {
            b.If(b.LtE(args[0], b.i_t(16, arg_types[0])), {
                b.Assignment(result, b.i_t(2, return_type))
            }, {
                b.If(b.LtE(args[0], b.i_t(32, arg_types[0])), {
                    b.Assignment(result, b.i_t(4, return_type))
                }, {
                    b.If(b.LtE(args[0], b.i_t(64, arg_types[0])), {
                        b.Assignment(result, b.i_t(8, return_type))
                    }, {
                        b.If(b.LtE(args[0], b.i_t(128, arg_types[0])), {
                            b.Assignment(result, b.i_t(16, return_type))
                        }, {
                            b.Assignment(result, b.i_t(-1, return_type))
                        })
                    })
                })
            })
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace SelectedLogicalKind

namespace Kind {

    static ASR::expr_t *eval_Kind(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int result = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        return make_ConstantWithType(make_IntegerConstant_t, result, int32, loc);
    }

} // namespace Kind

namespace BitSize {

    static ASR::expr_t *eval_BitSize(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        return ASRUtils::make_IntegerConstant_util(al, loc, 8*kind, t1);
    }

} // namespace BitSize

namespace NewLine {

    static ASR::expr_t *eval_NewLine(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        char* new_line_str = (char*)"\n";
        return make_ConstantWithType(make_StringConstant_t, new_line_str, ASRUtils::TYPE(ASR::make_String_t(al, loc,
            ASRUtils::extract_kind_from_ttype_t(t1),
            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1,
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString)), loc);
    }

} // namespace NewLine

namespace Adjustl {

    static ASR::expr_t *eval_Adjustl(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::StringConstant_t* arg = ASR::down_cast<ASR::StringConstant_t>(args[0]);
        int64_t char_kind = ASRUtils::extract_kind_from_ttype_t(arg->m_type);
        std::vector<std::string> characters =
            ASRUtils::string_value_characters(arg);
        size_t first_non_space = 0;
        while (first_non_space < characters.size() &&
                characters[first_non_space] == " ") {
            first_non_space++;
        }
        std::string res;
        for (size_t i = first_non_space; i < characters.size(); i++) {
            res += characters[i];
        }
        res.append(first_non_space, ' ');
        ASR::ttype_t* str_type = ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind,
            make_ConstantWithType(make_IntegerConstant_t, characters.size(), int32, loc),
            ASR::ExpressionLength, ASR::string_physical_typeType::DescriptorString));
        return make_ConstantWithType(make_StringConstant_t, s2c(al, res), str_type, loc);
    }

    static inline ASR::expr_t* instantiate_Adjustl(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        int char_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        declare_basic_variables("_lcompilers_adjustl_" + std::to_string(char_kind) + "_"
            + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("str", ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        return_type = TYPE(ASR::make_String_t(al, loc, char_kind, EXPR(ASR::make_StringLen_t(al, loc, args[0], int32, nullptr)),
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));
        auto result = declare("result", return_type, ReturnVar);
        auto itr = declare("i", int32, Local);
        auto tmp = declare("tmp", int32, Local);

        /*
            function adjustl_(s) result(r)
                character(len=*), intent(in) :: s
                character(len=len(s)) :: r
                integer :: i, tmp
                r = " "
                i = 1
                do while (i <= len(s))
                    if (isspace(s(i:i))) then
                        i = i + 1
                    else
                        exit
                    end if
                end do
                if i <= len(s) then
                    tmp = len(s) - i + 1
                    r(1:tmp) = s(i:len(s))
                end if
            end function
        */
        body.push_back(al, b.Assignment(result, b.StringBlank(char_kind)));
        body.push_back(al, b.Assignment(itr, b.i32(1)));
        body.push_back(al, b.While(b.LtE(itr, b.StringLen(args[0])), {
            b.If(b.Eq(ASRUtils::EXPR(ASR::make_Ichar_t(al, loc,
                ASRUtils::EXPR(ASR::make_StringItem_t(al, loc, args[0], itr,
                ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind,  nullptr, 
                    ASR::string_length_kindType::AssumedLength,
                    ASR::string_physical_typeType::DescriptorString)), nullptr)), int32, nullptr)),
                b.Ichar(" ", ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, 
                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1,
                        ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                    ASR::string_length_kindType::ExpressionLength,
                    ASR::string_physical_typeType::DescriptorString)), int32)), {
                b.Assignment(itr, b.Add(itr, b.i32(1)))
            }, {
                b.Exit()
            }),
        }));

        body.push_back(al, b.If(b.LtE(itr, b.StringLen(args[0])), {
            b.Assignment(tmp, b.Add(b.Sub(b.StringLen(args[0]), itr), b.i32(1))),
            b.Assignment(b.StringSection(result, b.i32(1), tmp), b.StringSection(args[0], itr, b.StringLen(args[0])))
        }, {}));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return_type = TYPE(ASR::make_String_t(al, loc, char_kind, EXPR(ASR::make_StringLen_t(al, loc, new_args[0].m_value, int32, nullptr)),
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace AdjustL

namespace Adjustr {

    static ASR::expr_t *eval_Adjustr(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::StringConstant_t* arg = ASR::down_cast<ASR::StringConstant_t>(args[0]);
        int64_t char_kind = ASRUtils::extract_kind_from_ttype_t(arg->m_type);
        std::vector<std::string> characters =
            ASRUtils::string_value_characters(arg);
        int last_non_space = (int)characters.size() - 1;
        while (last_non_space >= 0 && characters[last_non_space] == " ") {
            last_non_space--;
        }
        std::string res(characters.size() - (last_non_space + 1), ' ');
        for (int i = 0; i <= last_non_space; i++) {
            res += characters[i];
        }
        ASR::ttype_t* str_type = ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind,
            make_ConstantWithType(make_IntegerConstant_t, characters.size(), int32, loc),
            ASR::ExpressionLength, ASR::string_physical_typeType::DescriptorString));
        return make_ConstantWithType(make_StringConstant_t, s2c(al, res), str_type, loc);
    }

    static inline ASR::expr_t* instantiate_Adjustr(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        int char_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        declare_basic_variables("_lcompilers_adjustr_" + std::to_string(char_kind) + "_"
            + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("str", ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind,
            nullptr, ASR::string_length_kindType::AssumedLength,
             ASR::string_physical_typeType::DescriptorString)));
        return_type = TYPE(ASR::make_String_t(al, loc, char_kind, 
            EXPR(ASR::make_StringLen_t(al, loc, args[0], int32, nullptr)),
                ASR::string_length_kindType::ExpressionLength,
                ASR::string_physical_typeType::DescriptorString));
        auto result = declare("result", return_type, ReturnVar);
        auto itr = declare("i", int32, Local);
        auto tmp = declare("tmp", int32, Local);

        /*
            function adjustr_(s) result(r)
                character(len=*), intent(in) :: s
                character(len=len(s)) :: r
                integer :: i, tmp
                r = " "
                i = len(s)
                do while (i >= 1)
                    if isspace(s(i:i)) then
                        i = i - 1
                    else
                        exit
                    end if
                end do
                if i /= 0 then
                    tmp = len(s) - i + 1
                    r(tmp:len(s)) = s(1:i)
                end if
            end function
        */

        body.push_back(al, b.Assignment(result, b.StringBlank(char_kind)));
        body.push_back(al, b.Assignment(itr, b.StringLen(args[0])));
        body.push_back(al, b.While(b.GtE(itr, b.i32(1)), {
            b.If(b.Eq(ASRUtils::EXPR(ASR::make_Ichar_t(al, loc,
                ASRUtils::EXPR(ASR::make_StringItem_t(al, loc, args[0], itr,
                ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind, nullptr,
                    ASR::string_length_kindType::AssumedLength,
                    ASR::string_physical_typeType::DescriptorString)), nullptr)), int32, nullptr)),
                b.Ichar(" ", ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, 
                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1,
                        ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                    ASR::string_length_kindType::ExpressionLength,
                    ASR::string_physical_typeType::DescriptorString)), int32)), {
                b.Assignment(itr, b.Sub(itr, b.i32(1)))
            }, {
                b.Exit()
            }),
        }));

        body.push_back(al, b.If(b.NotEq(itr, b.i32(0)), {
            b.Assignment(tmp, b.Add(b.Sub(b.StringLen(args[0]), itr), b.i32(1))),
            b.Assignment(b.StringSection(result, tmp, b.StringLen(args[0])),
                b.StringSection(args[0], b.i32(1), itr))
        }, {}));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return_type = TYPE(ASR::make_String_t(al, loc, char_kind, EXPR(ASR::make_StringLen_t(al, loc, new_args[0].m_value, int32, nullptr)),
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Adjustr

namespace StringConcat {
    

    inline void check_args(ASR::expr_t** m_args, size_t n_args, const Location& loc, diag::Diagnostics& diag){
        if(n_args == 2){
            ASR::ttype_t* arg0 = expr_type(m_args[0]);
            ASR::ttype_t* arg1 = expr_type(m_args[1]);
            require_impl(   is_character(*arg0) && is_character(*arg1),
                            "Unexpected arg types. StringConcat expects (char, char)",
                            loc, diag);
            require_impl(   extract_kind_from_ttype_t(arg0) == extract_kind_from_ttype_t(arg1),
                            "StringConcat expects both operands to have the same character kind",
                            loc, diag);
        } else {
            require_impl(   false,
                            "Unexpected number of args, StringConcat takes 2 arguments, found "+ std::to_string(n_args),
                            loc, diag);
        }   
    }

    inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics){
        ASRUtils::require_impl( x.m_overload_id == 0,
                                "Overload is expected to be 0 while the overload is "+std::to_string(x.m_overload_id),
                                x.base.base.loc,
                                diagnostics);
        check_args(x.m_args, x.n_args, x.base.base.loc, diagnostics);
    }

    inline ASR::expr_t *eval_StringConcat(Allocator &al, const Location &loc,
            ASR::ttype_t* value_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/){
        char* result {};
        ASR::expr_t* s0_value = expr_value(args[0]);
        ASR::expr_t* s1_value = expr_value(args[1]);

        ASR::String_t* s0_type = get_string_type(s0_value);
        ASR::String_t* s1_type = get_string_type(s1_value);

        char* s0_char {};
        char* s1_char {};
        extract_value_(s0_value, s0_char);
        extract_value_(s1_value, s1_char);

        // For kind=1, logical length == physical byte length (safe for null bytes).
        // For kind>1, m_s holds UTF-8 while m_len counts characters, so the
        // number of bytes to copy is strlen, not m_len.
        int64_t s0_len, s1_len;
        extract_value_(expr_value(s0_type->m_len), s0_len);
        extract_value_(expr_value(s1_type->m_len), s1_len);
        int64_t phys_s0 = (s0_type->m_kind > 1 && s0_char) ? (int64_t)strlen(s0_char) : s0_len;
        int64_t phys_s1 = (s1_type->m_kind > 1 && s1_char) ? (int64_t)strlen(s1_char) : s1_len;

        result = al.allocate<char>(phys_s0 + phys_s1 + 1 /* \0 */);

        if (s0_char) memcpy(result, s0_char, phys_s0);
        if (s1_char) memcpy(result + phys_s0, s1_char, phys_s1);
        result[phys_s0 + phys_s1] = '\0';

        // The length of the type depends on the loop variable for an item of
        // an implied do loop, e.g. `repeat("a", i)//"b"`
        int64_t value_len;
        if (!extract_value(ASR::down_cast<ASR::String_t>(
                extract_type(value_type))->m_len, value_len)) {
            value_type = ASRBuilder(al, loc).String(
                make_ConstantWithType(make_IntegerConstant_t, s0_len + s1_len, int32, loc),
                ASR::string_length_kindType::ExpressionLength,
                ASR::string_physical_typeType::DescriptorString, s0_type->m_kind);
        }
        return make_ConstantWithType(make_StringConstant_t, result, value_type, loc);
    }

    inline ASR::asr_t* create_StringConcat(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag){
        check_args(args.p, args.size(), loc, diag);
        Vec<ASR::expr_t*> m_args;
        m_args.reserve(al, 1);
        m_args.push_back(al, args[0]);
        m_args.push_back(al, args[1]);

        ASR::expr_t* value {};
        ASR::ttype_t* return_type {};
        // Both operands are guaranteed to have the same character kind by the
        // frontend, and the result carries that kind through.
        int char_kind = checked_integer_cast<int>(get_string_type(args[0])->m_kind);
        if(all_args_evaluated(m_args)){
            // When args have compile-time values, evaluate and get length from value types
            ASRBuilder b(al, loc);
            bool arg0_is_array = ASRUtils::is_array(ASRUtils::expr_type(m_args[0]));
            bool arg1_is_array = ASRUtils::is_array(ASRUtils::expr_type(m_args[1]));
            if (!arg0_is_array && !arg1_is_array) {
                // Scalar compile-time evaluation
                ASR::expr_t* s0_value = expr_value(args[0]);
                ASR::expr_t* s1_value = expr_value(args[1]);
                ASR::String_t* s0_type = get_string_type(s0_value);
                ASR::String_t* s1_type = get_string_type(s1_value);
                int64_t s0_len, s1_len;
                extract_value(expr_value(s0_type->m_len), s0_len);
                extract_value(expr_value(s1_type->m_len), s1_len);
                // Lengths are character counts, so they add directly. For
                // kind > 1 the number of *bytes* to copy differs, and
                // eval_StringConcat works that out from the values themselves.
                return_type = b.String(b.i64(s0_len + s1_len), ASR::ExpressionLength,
                    ASR::DescriptorString, char_kind);
                value = eval_StringConcat(al, loc, return_type, args, diag);
            } else {
                // Array parameter: evaluate element-by-element into an ArrayConstant.
                // Both forms are supported: one operand an array and the other a
                // scalar (the scalar broadcasts), and both operands arrays of the
                // same size (concatenated element-wise).
                bool both_arrays = arg0_is_array && arg1_is_array;
                ASR::expr_t* arr_arg  = arg0_is_array ? m_args[0] : m_args[1];
                ASR::expr_t* scl_arg  = arg0_is_array ? m_args[1] : m_args[0];

                ASR::ArrayConstant_t* arr_const = ASR::down_cast<ASR::ArrayConstant_t>(
                    ASRUtils::expr_value(arr_arg));
                ASR::ttype_t* arr_elem_type = ASRUtils::type_get_past_array(ASRUtils::expr_type(arr_arg));
                ASR::String_t* arr_str_t = ASR::down_cast<ASR::String_t>(arr_elem_type);
                int64_t arr_elem_len;
                ASRUtils::extract_value(arr_str_t->m_len, arr_elem_len);

                // For the both-arrays case the second operand is itself an array;
                // extract its element type/length so each pair of elements can be
                // concatenated. For the array/scalar case `scl_val` is a scalar.
                ASR::ArrayConstant_t* arr1_const = nullptr;
                ASR::ttype_t* arr1_elem_type = nullptr;
                int64_t arr1_elem_len = 0;
                ASR::expr_t* scl_val = nullptr;
                int64_t scl_len = 0;
                if (both_arrays) {
                    arr1_const = ASR::down_cast<ASR::ArrayConstant_t>(
                        ASRUtils::expr_value(scl_arg));
                    arr1_elem_type = ASRUtils::type_get_past_array(ASRUtils::expr_type(scl_arg));
                    ASR::String_t* arr1_str_t = ASR::down_cast<ASR::String_t>(arr1_elem_type);
                    ASRUtils::extract_value(arr1_str_t->m_len, arr1_elem_len);
                } else {
                    scl_val = ASRUtils::expr_value(scl_arg);
                    extract_value(ASRUtils::expr_value(get_string_type(scl_val)->m_len), scl_len);
                }

                int64_t result_elem_len = arr_elem_len + (both_arrays ? arr1_elem_len : scl_len);
                size_t n = ASRUtils::get_constant_ArrayConstant_size(arr_const);
                Vec<ASR::expr_t*> results; results.reserve(al, n);
                for (size_t i = 0; i < n; i++) {
                    ASR::expr_t* left_elem = ASRUtils::fetch_ArrayConstant_value(
                        al, arr_const, i);
                    ASR::expr_t* right_elem = both_arrays
                        ? ASRUtils::fetch_ArrayConstant_value(al, arr1_const, i) : scl_val;

                    Vec<ASR::expr_t*> elem_args; elem_args.reserve(al, 2);
                    elem_args.push_back(al, arg0_is_array ? left_elem : right_elem);
                    elem_args.push_back(al, arg0_is_array ? right_elem : left_elem);
                    ASR::ttype_t* res_type = b.String(b.i64(result_elem_len), ASR::ExpressionLength,
                        ASR::DescriptorString, char_kind);
                    results.push_back(al, eval_StringConcat(al, loc, res_type, elem_args, diag));
                }
                return_type = b.String(b.i64(result_elem_len), ASR::ExpressionLength,
                    ASR::DescriptorString, char_kind);
                ASR::Array_t* arr_t = ASR::down_cast<ASR::Array_t>(
                    ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(arr_arg)));
                ASR::ttype_t* result_arr_type = ASRUtils::TYPE(ASR::make_Array_t(
                    al, loc, return_type, arr_t->m_dims, arr_t->n_dims, arr_t->m_physical_type, arr_t->m_memory_space));
                value = ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(
                    al, loc, ASRUtils::set_ArrayConstant_data(results.p, n, return_type),
                    result_arr_type,
                    ASR::arraystorageType::ColMajor));
            }
        } else {
            // Fall back to computing return type from argument types
            ASRBuilder b(al, loc);
            ASR::String_t* s1 = get_string_type(args[0]);
            ASR::String_t* s2 = get_string_type(args[1]);
            // A length can be a named constant without a value yet, e.g.
            // one that depends on a deferred constant of a template.
            int64_t s1_len, s2_len;
            if (extract_value(s1->m_len, s1_len) && extract_value(s2->m_len, s2_len)) {
                return_type = b.String(b.i64(s1_len + s2_len), ASR::ExpressionLength,
                    ASR::DescriptorString, char_kind);
            } else {
                return_type = b.allocatable(b.String(nullptr, ASR::DeferredLength,
                    ASR::DescriptorString, char_kind));
            }
        }

        { // Handle Array Type
            ASR::dimension_t* m_dims = nullptr;
            size_t n_dims = 0;
            if( ASRUtils::is_array(ASRUtils::expr_type(args[0])) ) {
                n_dims = ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(args[0]), m_dims);
            } else if( ASRUtils::is_array(ASRUtils::expr_type(args[1])) ) {
                n_dims = ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(args[1]), m_dims);
            }
            return_type = ASRUtils::make_Array_t_util(al, return_type->base.loc,
                    ASRUtils::extract_type(return_type), m_dims, n_dims);
        }

        return ASR::make_IntrinsicElementalFunction_t(  al, loc,
                                                        static_cast<int64_t>(IntrinsicElementalFunctions::StringConcat),
                                                        m_args.p, m_args.n,
                                                        0, return_type, value);
    }

    // Compute string length expression without embedding nested StringConcats.
    // For StringConcat expressions, recursively compute len(arg1) + len(arg2).
    // For other expressions, use StringLen directly.
    inline ASR::expr_t* get_safe_string_len(Allocator &al, const Location &loc,
            ASR::expr_t* expr, ASR::ttype_t* expr_type, ASRBuilder& b) {
        ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(ASRUtils::extract_type(expr_type));
        if (str_type->m_len) {
            // Copy the length, so that later rewrites of the returned
            // expression do not modify the type it was taken from.
            ASRUtils::ExprStmtDuplicator duplicator(al);
            return b.i2i_t(duplicator.duplicate_expr(str_type->m_len),
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)));
        }
        // For deferred-length strings, check if expr is a StringConcat.
        // If so, recursively compute the length to avoid embedding the
        // StringConcat expression in a StringLen node (which causes infinite
        // recursion when the visitor processes the call arguments).
        if (ASR::is_a<ASR::IntrinsicElementalFunction_t>(*expr)) {
            ASR::IntrinsicElementalFunction_t* ief = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expr);
            if (ief->m_intrinsic_id == static_cast<int64_t>(IntrinsicElementalFunctions::StringConcat)) {
                ASR::expr_t* len1 = get_safe_string_len(al, loc, ief->m_args[0],
                    ASRUtils::expr_type(ief->m_args[0]), b);
                ASR::expr_t* len2 = get_safe_string_len(al, loc, ief->m_args[1],
                    ASRUtils::expr_type(ief->m_args[1]), b);
                return b.Add(len1, len2);
            }
        }
        if (ASR::is_a<ASR::ArrayConstructor_t>(*expr)) {
            ASR::ArrayConstructor_t* arr = ASR::down_cast<ASR::ArrayConstructor_t>(expr);
            if (arr->n_args > 0) {
                return get_safe_string_len(al, loc, arr->m_args[0], ASRUtils::expr_type(arr->m_args[0]), b);
            }
        }
        return b.StringLen(expr);
    }

    inline ASR::expr_t* instantiate_StringConcat(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t* /*return_type*/,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/){
        int char_kind = checked_integer_cast<int>(ASR::down_cast<ASR::String_t>(
            ASRUtils::extract_type(arg_types[0]))->m_kind);
        std::string intrinsic_fn_name = "_lcompilers_stringconcat_" + std::to_string(char_kind);
        declare_basic_variables(intrinsic_fn_name)

        // Only pass declared type lengths (m_len) from the call site (needed when
        // a fixed-length dummy like CHARACTER*1 receives a longer actual whose
        // descriptor carries the actual's length). When m_len is null (deferred or
        // assumed length) or references a function, as for `s(1:f())`, compute
        // len(s1)/len(s2) inside the helper so each operand expression and
        // each function in its length is evaluated exactly once.
        ASR::String_t* s1_type = ASR::down_cast<ASR::String_t>(ASRUtils::extract_type(arg_types[0]));
        ASR::String_t* s2_type = ASR::down_cast<ASR::String_t>(ASRUtils::extract_type(arg_types[1]));
        bool use_s1_len = s1_type->m_len && !contains_function_reference(s1_type->m_len);
        bool use_s2_len = s2_type->m_len && !contains_function_reference(s2_type->m_len);
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::expr_t* s1_len_arg = use_s1_len
            ? b.i2i_t(duplicator.duplicate_expr(s1_type->m_len), int32)
            : b.i32(0);
        ASR::expr_t* s2_len_arg = use_s2_len
            ? b.i2i_t(duplicator.duplicate_expr(s2_type->m_len), int32)
            : b.i32(0);
        ASR::expr_t* use_s1_len_arg = use_s1_len ? b.logical_true() : b.logical_false();
        ASR::expr_t* use_s2_len_arg = use_s2_len ? b.logical_true() : b.logical_false();

        // Build call_args with explicit lengths and flags
        Vec<ASR::call_arg_t> call_args;
        call_args.reserve(al, 6);
        call_args.push_back(al, new_args[0]);
        call_args.push_back(al, new_args[1]);
        ASR::call_arg_t len1_arg; len1_arg.loc = loc; len1_arg.m_value = s1_len_arg;
        ASR::call_arg_t len2_arg; len2_arg.loc = loc; len2_arg.m_value = s2_len_arg;
        ASR::call_arg_t use_len1_arg; use_len1_arg.loc = loc; use_len1_arg.m_value = use_s1_len_arg;
        ASR::call_arg_t use_len2_arg; use_len2_arg.loc = loc; use_len2_arg.m_value = use_s2_len_arg;
        call_args.push_back(al, len1_arg);
        call_args.push_back(al, len2_arg);
        call_args.push_back(al, use_len1_arg);
        call_args.push_back(al, use_len2_arg);

        if(ASR::symbol_t* f_sym = scope->resolve_symbol(intrinsic_fn_name)){
            return b.Call(f_sym, call_args, ASRUtils::get_FunctionType(f_sym)->m_return_var_type, nullptr);
        }

        /* Function signature: (s1, s2, s1_len, s2_len, use_s1_len, use_s2_len) -> concat_result */
        fill_func_arg("s1", b.String(nullptr, ASR::AssumedLength, ASR::DescriptorString, char_kind))
        fill_func_arg("s2", b.String(nullptr, ASR::AssumedLength, ASR::DescriptorString, char_kind))
        fill_func_arg("s1_len", int32)
        fill_func_arg("s2_len", int32)
        fill_func_arg("use_s1_len", logical)
        fill_func_arg("use_s2_len", logical)

        ASR::expr_t* ret_var = declare(
            "concat_result",
            b.allocatable(b.String(nullptr, ASR::DeferredLength, ASR::DescriptorString, char_kind)),
            ReturnVar);

        ASR::expr_t* len1 = declare("len1", int32, Local);
        ASR::expr_t* len2 = declare("len2", int32, Local);
        body.push_back(al, b.If(args[4], {
            b.Assignment(len1, args[2])
        }, {
            b.Assignment(len1, b.StringLen(args[0]))
        }));
        body.push_back(al, b.If(args[5], {
            b.Assignment(len2, args[3])
        }, {
            b.Assignment(len2, b.StringLen(args[1]))
        }));

        body.push_back(al, b.Allocate(ret_var, nullptr, 0, b.Add(len1, len2)));

        /* Body: copy s1 then s2 into result using resolved lengths */
        body.push_back(al, b.Assignment(
            b.StringSection(ret_var, b.i32(1), len1),
            args[0]));
        body.push_back(al, b.Assignment(
            b.StringSection(ret_var, b.Add(len1, b.i32(1)), b.StringLen(ret_var)),
            args[1]));

        ASR::symbol_t *f_sym = make_ASR_Function_t(
            fn_name, fn_symtab, dep, args, body, ret_var,
            ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_or_overwrite_symbol(fn_name, f_sym);

        return b.Call(f_sym, call_args, ASRUtils::get_FunctionType(f_sym)->m_return_var_type, nullptr);
    }

}

namespace StringLenTrim {

    static ASR::expr_t *eval_StringLenTrim(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::StringConstant_t* arg = ASR::down_cast<ASR::StringConstant_t>(args[0]);
        std::vector<std::string> characters =
            ASRUtils::string_value_characters(arg);
        for (int i = (int)characters.size() - 1; i >= 0; i--) {
            if (characters[i] != " ") {
                return ASRUtils::make_IntegerConstant_util(al, loc, i + 1, t1);
            }
        }
        return ASRUtils::make_IntegerConstant_util(al, loc, 0, t1);
    }

    static inline ASR::expr_t* instantiate_StringLenTrim(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_len_trim_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        int char_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        fill_func_arg("str", ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        auto result = declare("result", return_type, ReturnVar);

        /*
            function len_trim(string) result(r)
                character(len=*), intent(in) :: string
                r = len(string)
                if (r/= 0) then
                    do while(string(r:r) == " ")
                        r = r - 1
                        if (r == 0) exit
                    end do
                end if
            end function
        */

        body.push_back(al, b.Assignment(result, b.i2i_t(b.StringLen(args[0]), return_type)));
        body.push_back(al, b.If(b.NotEq(result, b.i_t(0, return_type)), {
            b.While(b.Eq(b.StringItem(args[0], result), b.StringBlank(char_kind)), {
                b.Assignment(result, b.Sub(result, b.i_t(1, return_type))),
                b.If(b.Eq(result, b.i_t(0, return_type)), {
                    b.Exit()
                }, {})
            })
        }, {}));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }
    static inline ASR::expr_t* StringLenTrim(ASRBuilder &b, ASR::expr_t* a, ASR::ttype_t *return_type, SymbolTable* scope) {
        return b.CallIntrinsic(scope, {expr_type(a)}, {a}, return_type, 0, StringLenTrim::instantiate_StringLenTrim);
    }

} // namespace StringLenTrim

namespace StringTrim {

    static ASR::expr_t *eval_StringTrim(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::StringConstant_t* arg = ASR::down_cast<ASR::StringConstant_t>(args[0]);
        int char_kind = ASRUtils::extract_kind_from_ttype_t(t1);
        std::vector<std::string> characters =
            ASRUtils::string_value_characters(arg);
        size_t trimmed = characters.size();
        while (trimmed > 0 && characters[trimmed - 1] == " ") trimmed--;
        std::string res;
        for (size_t i = 0; i < trimmed; i++) res += characters[i];

        ASR::ttype_t* str_type = ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind,
            make_ConstantWithType(make_IntegerConstant_t, trimmed, int32, loc), 
            ASR::ExpressionLength, ASR::string_physical_typeType::DescriptorString));
        return make_ConstantWithType(make_StringConstant_t, s2c(al, res), str_type, loc);
    }

    static inline ASR::expr_t* instantiate_StringTrim(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_trim_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        int char_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        fill_func_arg("str", ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        ASR::expr_t* func_call_lentrim = StringLenTrim::StringLenTrim(b, args[0], int32, scope);
        return_type = TYPE(ASR::make_String_t(al, loc, char_kind, func_call_lentrim,
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));
        auto result = declare("result", return_type, ReturnVar);

        /*
            function trim(string) result(r)
                character(len=*), intent(in) :: string
                l = len_trim(string)
                r = x(1:l)
            end function
        */

        body.push_back(al, b.Assignment(result, b.StringSection(args[0], b.i32(1), func_call_lentrim)));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);

        ASR::expr_t* f_call = b.Call(f_sym, new_args, ASRUtils::get_FunctionType(f_sym)->m_return_var_type, nullptr);
        return f_call;
    }

} // namespace StringTrim

namespace Ichar {

    static ASR::expr_t *eval_Ichar(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::StringConstant_t* arg = ASR::down_cast<ASR::StringConstant_t>(args[0]);
        int64_t result = string_first_code_point(arg);
        return ASRUtils::make_IntegerConstant_util(al, loc, result, t1);
    }


    static inline ASR::expr_t* instantiate_Ichar(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_ichar_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("str", ASRUtils::TYPE(ASR::make_String_t(al, loc, ASRUtils::extract_kind_from_ttype_t(arg_types[0]), nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        auto result = declare("result", return_type, ReturnVar);
        auto itr = declare("i", int32, Local);
        body.push_back(al, b.Assignment(itr, b.i32(1)));
        body.push_back(al, b.Assignment(result, b.i2i_t(
            ASRUtils::EXPR(ASR::make_Ichar_t(al, loc, ASRUtils::EXPR(ASR::make_StringItem_t(al, loc, args[0], itr,
            ASRUtils::TYPE(ASR::make_String_t(al, loc, ASRUtils::extract_kind_from_ttype_t(arg_types[0]), nullptr, 
                ASR::string_length_kindType::AssumedLength,
                ASR::string_physical_typeType::DescriptorString)),
            nullptr)), int32, nullptr)), return_type)));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Ichar

namespace Char {

    static ASR::expr_t *eval_Char(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int64_t i = 0;
        if (!ASRUtils::extract_int64_from_constant(args[0], i)) {
            return nullptr;
        }
        int kind = checked_integer_cast<int>(ASR::down_cast<ASR::String_t>(
            ASRUtils::extract_type(t1))->m_kind);
        std::string svalue;
        if (kind > 1 && i == 0) {
            utf8_encode_constant_character(svalue, 0);
        } else if (kind <= 1 || i <= 0x7F) {
            svalue += (char)i;
        } else if (i <= 0x7FF) {
            svalue += (char)(0xC0 | (i >> 6));
            svalue += (char)(0x80 | (i & 0x3F));
        } else if (i <= 0xFFFF) {
            svalue += (char)(0xE0 | (i >> 12));
            svalue += (char)(0x80 | ((i >> 6) & 0x3F));
            svalue += (char)(0x80 | (i & 0x3F));
        } else if (i <= 0x10FFFF) {
            svalue += (char)(0xF0 | (i >> 18));
            svalue += (char)(0x80 | ((i >> 12) & 0x3F));
            svalue += (char)(0x80 | ((i >> 6) & 0x3F));
            svalue += (char)(0x80 | (i & 0x3F));
        }
        Str s;
        s.from_str_view(svalue);
        char *result = s.c_str(al);
        ASR::ttype_t* result_type = t1;
        // Return length is always 1 (one logical character).
        // We encode into UTF-8 because ASR StringConstant uses char* m_s;
        // raw UCS-4 bytes may contain embedded nulls that would break the
        // C-string representation. The LLVM backend decodes via utf8_to_unicode_bytes.
        int64_t len = 0;
        ASRUtils::extract_value(ASR::down_cast<ASR::String_t>(ASRUtils::extract_type(t1))->m_len, len);
        LCOMPILERS_ASSERT(len == 1);
        return make_ConstantWithType(make_StringConstant_t, result, result_type, loc);
    }

    static inline ASR::expr_t* instantiate_Char(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {

        int char_kind = ASRUtils::extract_kind_from_ttype_t(return_type);
        declare_basic_variables("_lcompilers_char_" + std::to_string(char_kind) + "_"
            + type_to_str_python_expr(arg_types[0], new_args[0].m_value));

        /* Declare Arguments + Return Variable */
        fill_func_arg("i", arg_types[0]);
        auto result = declare("result",
            b.String(b.i32(1), ASR::ExpressionLength, ASR::DescriptorString, char_kind),
            ReturnVar);

        /* Body */
        /*
            function _lcompilers_char_#####(i) result(result)
                integer, intent(in) :: i
                character(1) :: result
                result = transfer(i, result)
            end function
        */
        body.push_back(al, b.Assignment(result, b.BitCast(args[0], result)));

        /* Create Function + Add Into SymTable*/
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);

        /* Return Call To The Function */
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Char

namespace Achar {

    static ASR::expr_t *eval_Achar(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int64_t i = 0;
        if (!ASRUtils::extract_int64_from_constant(args[0], i)) {
            return nullptr;
        }
        int kind = checked_integer_cast<int>(ASR::down_cast<ASR::String_t>(
            ASRUtils::extract_type(t1))->m_kind);
        std::string svalue;
        if (kind > 1 && i == 0) {
            utf8_encode_constant_character(svalue, 0);
        } else if (kind <= 1 || i <= 0x7F) {
            svalue += (char)i;
        } else if (i <= 0x7FF) {
            svalue += (char)(0xC0 | (i >> 6));
            svalue += (char)(0x80 | (i & 0x3F));
        } else if (i <= 0xFFFF) {
            svalue += (char)(0xE0 | (i >> 12));
            svalue += (char)(0x80 | ((i >> 6) & 0x3F));
            svalue += (char)(0x80 | (i & 0x3F));
        } else if (i <= 0x10FFFF) {
            svalue += (char)(0xF0 | (i >> 18));
            svalue += (char)(0x80 | ((i >> 12) & 0x3F));
            svalue += (char)(0x80 | ((i >> 6) & 0x3F));
            svalue += (char)(0x80 | (i & 0x3F));
        }
        ASR::ttype_t* result_type = t1;
        // Return length is always 1 (one logical character).
        // We encode into UTF-8 because ASR StringConstant uses char* m_s;
        // raw UCS-4 bytes may contain embedded nulls that would break the
        // C-string representation. The LLVM backend decodes via utf8_to_unicode_bytes.
        int64_t len = 0;
        ASRUtils::extract_value(ASR::down_cast<ASR::String_t>(ASRUtils::extract_type(t1))->m_len, len);
        LCOMPILERS_ASSERT(len == 1);
        return make_ConstantWithType(make_StringConstant_t, s2c(al, svalue), result_type, loc);
    }

    static inline ASR::expr_t* instantiate_Achar(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {

        int char_kind = ASRUtils::extract_kind_from_ttype_t(return_type);
        declare_basic_variables("_lcompilers_achar_" + std::to_string(char_kind) + "_"
            + type_to_str_python_expr(arg_types[0], new_args[0].m_value));

        ASR::expr_t* result;
        ASR::ttype_t* call_return_type = return_type;

        if (ASRUtils::is_array(arg_types[0])) {
            fill_func_arg("codes", arg_types[0]);

            ASR::expr_t* n = b.ArraySize(args[0], b.i32(1), int32);
            ASR::ttype_t* result_str_type = b.String(n,
                ASR::string_length_kindType::ExpressionLength,
                ASR::DescriptorString, char_kind);
            result = declare("result", result_str_type, ReturnVar);
            auto j = declare("j", int32, Local);
            auto tmp_char = declare("tmp_char",
                b.String(b.i32(1), ASR::ExpressionLength, ASR::DescriptorString, char_kind),
                Local);

            body.push_back(al, b.DoLoop(j, b.i32(1), n, {
                b.Assignment(tmp_char, b.BitCast(
                    b.ArrayItem_01(args[0], {j}), tmp_char)),
                b.Assignment(b.StringSection(result, j, j), tmp_char)
            }));

            ASR::expr_t* n_caller = b.ArraySize(
                new_args[0].m_value, b.i32(1), int32);
            call_return_type = b.String(n_caller,
                ASR::string_length_kindType::ExpressionLength,
                ASR::DescriptorString, char_kind);
        } else {
            fill_func_arg("i", arg_types[0]);
            result = declare("result",
                b.String(b.i32(1), ASR::ExpressionLength, ASR::DescriptorString, char_kind),
                ReturnVar);
            body.push_back(al, b.Assignment(result, b.BitCast(args[0], result)));
        }

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);

        return b.Call(f_sym, new_args, call_return_type, nullptr);
    }

} // namespace Achar

namespace Iachar {

    static ASR::expr_t *eval_Iachar(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::StringConstant_t* arg = ASR::down_cast<ASR::StringConstant_t>(args[0]);
        int64_t result = string_first_code_point(arg);
        return ASRUtils::make_IntegerConstant_util(al, loc, result, t1);
    }


    static inline ASR::expr_t* instantiate_Iachar(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        int char_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        declare_basic_variables("_lcompilers_iachar_" + std::to_string(char_kind) + "_"
            + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("str", ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        auto result = declare("result", return_type, ReturnVar);
        auto itr = declare("i", int32, Local);
        body.push_back(al, b.Assignment(itr, b.i32(1)));
        body.push_back(al, b.Assignment(result, b.i2i_t(
            ASRUtils::EXPR(ASR::make_Iachar_t(al, loc, ASRUtils::EXPR(ASR::make_StringItem_t(al, loc, args[0], itr,
            ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind, nullptr,
                ASR::string_length_kindType::AssumedLength,
                ASR::string_physical_typeType::DescriptorString)),
            nullptr)), int32, nullptr)), return_type)));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Iachar

namespace Digits {

    static ASR::expr_t *eval_Digits(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        ASR::ttype_t *type1 = ASRUtils::expr_type(args[0]);
        int kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        if (is_integer(*type1)) {
            if (kind == 1) {
                return make_ConstantWithType(make_IntegerConstant_t, 7, int32, loc);
            } else if (kind == 2) {
                return make_ConstantWithType(make_IntegerConstant_t, 15, int32, loc);
            } else if (kind == 4) {
                return make_ConstantWithType(make_IntegerConstant_t, 31, int32, loc);
            } else if (kind == 8) {
                return make_ConstantWithType(make_IntegerConstant_t, 63, int32, loc);
            } else if (kind == 16) {
                return make_ConstantWithType(make_IntegerConstant_t, 127, int32, loc);
            } else {
                append_error(diag, "Kind "+ std::to_string(kind) + " not supported for type Integer", loc);
            }
        } else if (is_real(*type1)) {
            if (kind == 4) {
                return make_ConstantWithType(make_IntegerConstant_t, 24, int32, loc);
            } else if (kind == 8) {
                return make_ConstantWithType(make_IntegerConstant_t, 53, int32, loc);
            } else if (kind == 10) {
                // x87 extended precision: 64 binary mantissa digits, not
                // decimal precision (18).
                return make_ConstantWithType(make_IntegerConstant_t, 64, int32, loc);
            } else if (kind == 16) {
                return make_ConstantWithType(make_IntegerConstant_t, 113, int32, loc);
            } else {
                append_error(diag, "Kind "+ std::to_string(kind) + " not supported for type Real", loc);
            }
        } else {
            append_error(diag, "Argument to `digits` intrinsic must be real or integer", loc);
        }
        return nullptr;
    }

    static inline ASR::expr_t* instantiate_Digits(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_optimization_digits_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, int32, ReturnVar);
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        if (is_integer(*arg_types[0])) {
            if (kind == 1) {
                body.push_back(al, b.Assignment(result, b.i32(7)));
            } else if (kind == 2) {
                body.push_back(al, b.Assignment(result, b.i32(15)));
            } else if (kind == 4) {
                body.push_back(al, b.Assignment(result, b.i32(31)));
            } else if (kind == 8) {
                body.push_back(al, b.Assignment(result, b.i32(63)));
            } else if (kind == 16) {
                body.push_back(al, b.Assignment(result, b.i32(127)));
            }
        } else if (is_real(*arg_types[0])) {
            if (kind == 4) {
                body.push_back(al, b.Assignment(result, b.i32(24)));
            } else if (kind == 8) {
                body.push_back(al, b.Assignment(result, b.i32(53)));
            } else if (kind == 10) {
                body.push_back(al, b.Assignment(result, b.i32(64)));
            } else if (kind == 16) {
                body.push_back(al, b.Assignment(result, b.i32(113)));
            }
        }
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Digits

namespace Rrspacing {

    static ASR::expr_t *eval_Rrspacing(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        if (kind == 16) {
            lf_float128 x = ASRUtils::real_expr_get_r16(args[0]);
            if (!ASRUtils::real16_is_finite(x)) {
                return nullptr;
            }
            if (ASRUtils::real16_is_zero(x)) {
                return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_abs(x), arg_type);
            }
            lf_float128 fraction;
            int exponent;
            ASRUtils::real16_frexp(x, fraction, exponent);
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_mul(_lfortran_f128_abs(fraction),
                ASRUtils::real16_pow2(113)), arg_type);
        }
        // Kind 10 stores a pointer in m_r. 64 binary digits, so
        // rrspacing(1.0_10) is 2**63, not a zero fraction.
        if (kind == 10) {
            long double x = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            if (!(fabsl(x) <= std::numeric_limits<long double>::max())) {
                return nullptr;
            }
            int exponent = 0;
            long double fraction = 0.0L;
            if (x != 0.0L) {
                fraction = frexpl(x, &exponent);
            }
            long double result = fabsl(fraction) * ldexpl(1.0L, 64);
            return ASRUtils::make_RealConstant_r10(al, loc, result, arg_type);
        }
        double digits = 0.0;
        double fraction = 0.0;
        digits = (kind == 4) ? 24.00 : 53.00;
        if (kind == 4) {
            float x = static_cast<float>(ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r);
            int32_t exponent;
            if (x == 0.0) {
                exponent = 0;
                fraction =  x * std::pow((2), (-1*(exponent)));
            }
            else{
                int32_t ix;
                std::memcpy(&ix, &x, sizeof(ix));
                exponent = ((ix >> 23) & 0xff) - 126;
                fraction =  x * std::pow((2), (-1*(exponent)));
            }
        }
        else if (kind == 8) {
            double x = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            int64_t exponent;
            if (x == 0.0) {
                exponent = 0;
                fraction =  x * std::pow((2), (-1*(exponent)));
            }
            else{
                int64_t ix;
                std::memcpy(&ix, &x, sizeof(ix));
                exponent = ((ix >> 52) & 0x7ff) - 1022;
                fraction =  x * std::pow((2), (-1*(exponent)));
            }
        }
        fraction = std::abs(fraction);
        double radix = 2.00;
        double result = fraction * std::pow(radix, digits);
        return ASRUtils::make_RealConstant_util(al, loc, result, arg_type);

    }

    static inline ASR::expr_t* instantiate_Rrspacing(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_optimization_rrspacing_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        if (ASRUtils::extract_kind_from_ttype_t(arg_types[0]) == 16) {
            call_real16_runtime(al, loc, fn_symtab, dep, body, b,
                "_lfortran_rrspacing_f128", {args[0]}, result);
            ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
                body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
            scope->add_symbol(fn_name, f_sym);
            return b.Call(f_sym, new_args, return_type, nullptr);
        }
        /*
        * r = rrspacing(X)
        * r = abs(fraction(X)) * (radix(X)**digits(X))
        */
        body.push_back(al, b.Assignment(result, b.Mul(b.CallIntrinsic(scope, {arg_types[0]}, {
            b.CallIntrinsic(scope, {arg_types[0]}, {args[0]}, return_type, 0, Fraction::instantiate_Fraction)},
            return_type, 0, Abs::instantiate_Abs), b.Pow(b.i2r_t(b.i32(2), return_type),
            b.i2r_t(b.CallIntrinsic(scope, {arg_types[0]}, {args[0]}, int32, 0, Digits::instantiate_Digits),
            return_type)))));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);

    }

} // namespace Rrspacing

namespace Repeat {

    static ASR::expr_t *eval_Repeat(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASRUtils::ASRBuilder b(al, loc);
        ASR::StringConstant_t* str_const = ASR::down_cast<ASR::StringConstant_t>(expr_value(args[0]));
        int64_t n = 0;
        if (!ASRUtils::extract_int64_from_constant(expr_value(args[1]), n) || n < 0) {
            return nullptr;
        }
        int char_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        // The result length is a character count, so repeat whole characters
        // rather than bytes, preserving embedded NUL bytes for kind == 1.
        std::vector<std::string> characters = ASRUtils::string_value_characters(str_const);
        size_t len = characters.size();
        size_t new_len = len * n;
        std::string single;
        for (const auto& ch : characters) single += ch;
        std::string repeated;
        repeated.reserve(single.size() * n);
        for (int64_t i = 0; i < n; i++) repeated += single;
        char* result = s2c(al, repeated);
        ASR::ttype_t *return_type = b.String(
            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, new_len,
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString, char_kind);
        return make_ConstantWithType(make_StringConstant_t, result, return_type, loc);
    }

    static inline ASR::expr_t* instantiate_Repeat(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t * /*return_type*/,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        int char_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        auto func_name = "_lcompilers_optimization_repeat_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value)
             + "_" + std::to_string(char_kind) + "_" + type_to_str_python_expr(arg_types[1], new_args[1].m_value);
        if (ASR::symbol_t *s = scope->get_symbol(func_name)) {
            ASRBuilder b(al, loc);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, ASRUtils::duplicate_type(al, ASRUtils::expr_type(f->m_return_var)), nullptr);
        }
        declare_basic_variables(func_name);
        fill_func_arg("x", b.String(nullptr, ASR::string_length_kindType::AssumedLength,
            ASR::string_physical_typeType::DescriptorString, char_kind));
        fill_func_arg("y", arg_types[1]);
        auto result = declare(fn_name,
            b.allocatable(b.String(nullptr, ASR::string_length_kindType::DeferredLength,
                ASR::string_physical_typeType::DescriptorString, char_kind)), ReturnVar);
        auto i = declare("i", int32, Local);
        auto j = declare("j", int32, Local);
        auto m = declare("m", int32, Local);
        auto cnt = declare("cnt", int32, Local);
        /*
            function repeat_(s, n) result(r)
                character(len=*), intent(in) :: s
                integer, intent(in) :: n
                character(len=n*len(s)) :: r
                integer :: i, j, m, cnt
                m = len(s)
                i = 1
                j = m
                cnt = 0
                do while (cnt < n)
                    r(i:j) = s(1:len(s))
                    i = j + 1
                    j = i + m - 1
                    cnt = cnt + 1
                end do
            end function
        */
        body.push_back(al, b.Allocate(result, nullptr, 0, 
            ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, loc,
                ASRUtils::EXPR(ASR::make_StringLen_t(al, loc, args[0], int64, nullptr)),
                ASR::binopType::Mul, b.i2i_t(args[1], int64), int64, nullptr))));
        body.push_back(al, b.Assignment(m, b.StringLen(args[0])));
        body.push_back(al, b.Assignment(i, b.i32(1)));
        body.push_back(al, b.Assignment(j, m));
        body.push_back(al, b.Assignment(cnt, b.i32(0)));
        body.push_back(al, b.While(b.Lt(cnt, CastingUtil::perform_casting(args[1], int32, al, loc)), {
            b.Assignment(b.StringSection(result, i, j),
                b.StringSection(args[0], b.i32(1), b.StringLen(args[0]))),
            b.Assignment(i, b.Add(j, b.i32(1))),
            b.Assignment(j, b.Sub(b.Add(i, m), b.i32(1))),
            b.Assignment(cnt, b.Add(cnt, b.i32(1))),
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, ASRUtils::duplicate_type(al, ASRUtils::expr_type(result)), nullptr);
    }

        static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        if (x.n_args == 2)  {
            ASRUtils::require_impl(x.m_overload_id == 0, "Overload Id for Repeat expected to be 0, found " + std::to_string(x.m_overload_id), x.base.base.loc, diagnostics);
            ASR::ttype_t *arg_type0 = ASRUtils::expr_type(x.m_args[0]);
            ASR::ttype_t *arg_type1 = ASRUtils::expr_type(x.m_args[1]);
            ASRUtils::require_impl((is_character(*arg_type0) && is_integer(*arg_type1)), "Unexpected args, Repeat expects (char, int) as arguments", x.base.base.loc, diagnostics);
        }
        else {
            ASRUtils::require_impl(false, "Unexpected number of args, Repeat takes 2 arguments, found " + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_Repeat(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (args.size() == 2)  {
            ASR::ttype_t *arg_type0 = ASRUtils::expr_type(args[0]);
            ASR::ttype_t *arg_type1 = ASRUtils::expr_type(args[1]);
            if(!((is_character(*arg_type0) && is_integer(*arg_type1)))) {
                append_error(diag, "Unexpected args, Repeat expects (char, int) as arguments", loc);
                return nullptr;
            }
        }
        else {
            append_error(diag, "Unexpected number of args, Repeat takes 2 arguments, found " + std::to_string(args.size()), loc);
            return nullptr;
        }
        ASR::expr_t  *m_value     {};
        ASR::ttype_t *return_type {};
        if (all_args_evaluated(args)) {
            m_value = eval_Repeat(al, loc, return_type, args, diag);
            if (diag.has_error()) return nullptr;
        }
        if (m_value) {
            return_type = expr_type(m_value);
        } else {
            ASRUtils::ASRBuilder b(al, loc);
            int char_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
            return_type = b.allocatable(b.String(nullptr,
                ASR::string_length_kindType::DeferredLength,
                ASR::string_physical_typeType::DescriptorString, char_kind));
        }
        
        for( size_t i = 0; i < 2; i++ ) {
            ASR::ttype_t* type = ASRUtils::expr_type(args[i]);
            if (ASRUtils::is_array(type)) {
                ASR::dimension_t* m_dims = nullptr;
                size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, m_dims);
                return_type = ASRUtils::make_Array_t_util(al, type->base.loc, return_type, m_dims, n_dims, ASR::abiType::Source, false, ASR::array_physical_typeType::DescriptorArray);
                break;
            }
        }
        return ASR::make_IntrinsicElementalFunction_t(al, loc, static_cast<int64_t>(IntrinsicElementalFunctions::Repeat), args.p, args.n, 0, return_type, m_value);
    }

} // namespace Repeat

namespace StringContainsSet {

    static ASR::expr_t *eval_StringContainsSet(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::StringConstant_t* string_arg = ASR::down_cast<ASR::StringConstant_t>(args[0]);
        ASR::StringConstant_t* set_arg = ASR::down_cast<ASR::StringConstant_t>(args[1]);
        bool back = ASR::down_cast<ASR::LogicalConstant_t>(args[2])->m_value;
        // Positions count characters, so for kind > 1 walk code points rather
        // than the bytes of the UTF-8 encoding.
        std::vector<std::string> string =
            ASRUtils::string_value_characters(string_arg);
        std::vector<std::string> set =
            ASRUtils::string_value_characters(set_arg);
        size_t len = string.size();
        int64_t result = 0;
        // VERIFY reports the first character that is *not* in the set.
        auto is_match = [&](size_t idx) {
            return std::find(set.begin(), set.end(), string[idx]) == set.end();
        };
        if (back) {
            for (size_t i=0; i<len; i++) {
                if (is_match(len-i-1)) {
                    result = len-i;
                    break;
                }
            }
        } else {
            for (size_t i=0; i<len; i++) {
                if (is_match(i)) {
                    result = i+1;
                    break;
                }
            }
        }
        return ASRUtils::make_IntegerConstant_util(al, loc, result, t1);
    }

    static inline ASR::expr_t* instantiate_StringContainsSet(Allocator &al, const Location &loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        int char_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        declare_basic_variables("_lcompilers_verify_" + std::to_string(char_kind) + "_"
            + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("str", ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        fill_func_arg("set", ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        fill_func_arg("back", arg_types[2]);
        fill_func_arg("kind", arg_types[3]);
        auto result = declare(fn_name, return_type, ReturnVar);
        auto matched = declare("matched", logical, Local);
        auto i = declare("i", int32, Local);
        auto j = declare("j", int32, Local);
        /*
            function StringContainsSet_(string, set, back, kind) result(result)
                character(len=*) :: string
                character(len=*) :: set
                logical, optional :: back
                integer(kind) :: result = 0
                integer :: i, j
                logical :: matched
                if (back) then
                    i = len(string)
                    do while (i >= 1)
                        matched = .false.
                        j = 1
                        do while (j <= len(set))
                            if (string(i:i) == set(j:j)) then
                                matched = .true.
                            end if
                            j = j + 1
                        end do
                        if (.not. matched) then
                            result = i
                            exit
                        end if
                        i = i - 1
                    end do
                else
                    i = 1
                    do while (i <= len(string))
                        matched = .false.
                        j = 1
                        do while (j <= len(set))
                            if (string(i:i) == set(j:j)) then
                                matched = .true.
                            end if
                            j = j + 1
                        end do
                        if (.not. matched) then
                            result = i
                            exit
                        end if
                        i = i + 1
                    end do
                end if
            end function
        */
        body.push_back(al, b.Assignment(result, b.i_t(0, return_type)));
        body.push_back(al, b.If(b.Eq(args[2], b.bool_t(1, arg_types[2])), {
            b.Assignment(i, b.StringLen(args[0])),
            b.While(b.GtE(i, b.i32(1)), {
                b.Assignment(matched, b.bool_t(0, logical)),
                b.Assignment(j, b.i32(1)),
                b.While(b.LtE(j, b.StringLen(args[1])), {
                    b.If(b.Eq(b.StringSection(args[0], i, i),
                    b.StringSection(args[1], j, j)), {
                        b.Assignment(matched, b.bool_t(1, logical))
                    }, {}),
                    b.Assignment(j, b.Add(j, b.i32(1))),
                }),
                b.If(b.Eq(matched, b.bool_t(0, logical)), {
                    b.Assignment(result, b.i2i_t(i, return_type)),
                    b.Exit()
                }, {}),
                b.Assignment(i, b.Sub(i, b.i32(1))),
            }),
        }, {
            b.Assignment(i, b.i32(1)),
            b.While(b.LtE(i, b.StringLen(args[0])), {
                b.Assignment(matched, b.bool_t(0, logical)),
                b.Assignment(j, b.i32(1)),
                b.While(b.LtE(j, b.StringLen(args[1])), {
                    b.If(b.Eq(b.StringSection(args[0],i, i),
                    b.StringSection(args[1], j, j)), {
                        b.Assignment(matched, b.bool_t(1, logical))
                    }, {}),
                    b.Assignment(j, b.Add(j, b.i32(1))),
                }),
                b.If(b.Eq(matched, b.bool_t(0, logical)), {
                    b.Assignment(result, b.i2i_t(i, return_type)),
                    b.Exit()
                }, {}),
                b.Assignment(i, b.Add(i, b.i32(1)))
            }),
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace StringContainsSet

namespace StringFindSet {

    static ASR::expr_t *eval_StringFindSet(Allocator &al, const Location &loc,
            ASR::ttype_t* t1, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        ASR::StringConstant_t* string_arg = ASR::down_cast<ASR::StringConstant_t>(args[0]);
        ASR::StringConstant_t* set_arg = ASR::down_cast<ASR::StringConstant_t>(args[1]);
        bool back = ASR::down_cast<ASR::LogicalConstant_t>(args[2])->m_value;
        // Positions count characters, so for kind > 1 walk code points rather
        // than the bytes of the UTF-8 encoding.
        std::vector<std::string> string =
            ASRUtils::string_value_characters(string_arg);
        std::vector<std::string> set =
            ASRUtils::string_value_characters(set_arg);
        size_t len = string.size();
        int64_t result = 0;
        // SCAN reports the first character that is in the set.
        auto is_match = [&](size_t idx) {
            return std::find(set.begin(), set.end(), string[idx]) != set.end();
        };
        if (back) {
            for (size_t i=0; i<len; i++) {
                if (is_match(len-i-1)) {
                    result = len-i;
                    break;
                }
            }
        } else {
            for (size_t i=0; i<len; i++) {
                if (is_match(i)) {
                    result = i+1;
                    break;
                }
            }
        }
        return ASRUtils::make_IntegerConstant_util(al, loc, result, t1);
    }

    static inline ASR::expr_t* instantiate_StringFindSet(Allocator &al, const Location &loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        int char_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        declare_basic_variables("_lcompilers_scan_" + std::to_string(char_kind) + "_"
            + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("str", ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        fill_func_arg("set", ASRUtils::TYPE(ASR::make_String_t(al, loc, char_kind, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        fill_func_arg("back", arg_types[2]);
        fill_func_arg("kind", arg_types[3]);
        auto result = declare(fn_name, return_type, ReturnVar);
        auto i = declare("i", int32, Local);
        auto j = declare("j", int32, Local);
        /*
            function StringFindSet_(string, set, back, kind) result(r)
                character(len=*) :: string
                character(len=*) :: set
                logical, optional :: back
                integer(kind) :: r = 0
                integer :: i, j
                if (back) then
                    i = len(string)
                    do while (i >= 1)
                        j = 1
                        do while (j <= len(set))
                            if (string(i:i) == set(j:j)) then
                                r = i
                                exit
                            end if
                            j = j + 1
                        end do
                        if (r /= 0) exit
                        i = i - 1
                    end do
                else
                    i = 1
                    do while (i <= len(string))
                        j = 1
                        do while (j <= len(set))
                            if (string(i:i) == set(j:j)) then
                                r = i
                                exit
                            end if
                            j = j + 1
                        end do
                        if (r /= 0) exit
                        i = i + 1
                    end do
                end if
            end function
        */

        body.push_back(al, b.Assignment(result, b.i_t(0, return_type)));
        body.push_back(al, b.If(b.Eq(args[2], b.bool_t(1, arg_types[2])), {
            b.Assignment(i, b.StringLen(args[0])),
            b.While(b.GtE(i, b.i32(1)), {
                b.Assignment(j, b.i32(1)),
                b.While(b.LtE(j, b.StringLen(args[1])), {
                    b.If(b.Eq(b.StringSection(args[0], i, i),
                    b.StringSection(args[1], j, j)), {
                        b.Assignment(result, b.i2i_t(i, return_type)),
                        b.Exit()
                    }, {}),
                    b.Assignment(j, b.Add(j, b.i32(1))),
                }),
                b.If(b.NotEq(result, b.i_t(0, return_type)), {
                    b.Exit()
                }, {}),
                b.Assignment(i, b.Sub(i, b.i32(1)))
            }),
        }, {
            b.Assignment(i, b.i32(1)),
            b.While(b.LtE(i, b.StringLen(args[0])), {
                b.Assignment(j, b.i32(1)),
                b.While(b.LtE(j, b.StringLen(args[1])), {
                    b.If(b.Eq(b.StringSection(args[0], i, i),
                    b.StringSection(args[1], j, j)), {
                        b.Assignment(result, b.i2i_t(i, return_type)),
                        b.Exit()
                    }, {}),
                    b.Assignment(j, b.Add(j, b.i32(1))),
                }),
                b.If(b.NotEq(result, b.i_t(0, return_type)), {
                    b.Exit()
                }, {}),
                b.Assignment(i, b.Add(i, b.i32(1)))
            }),
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace StringFindSet

namespace SubstrIndex {

    static ASR::expr_t *eval_SubstrIndex(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        ASR::StringConstant_t* string_arg = ASR::down_cast<ASR::StringConstant_t>(args[0]);
        ASR::StringConstant_t* substring_arg = ASR::down_cast<ASR::StringConstant_t>(args[1]);
        bool back = ASR::down_cast<ASR::LogicalConstant_t>(args[2])->m_value;
        int64_t kind = 0;
        if (!ASRUtils::extract_int64_from_constant(args[3], kind) ||
                (kind != 1 && kind != 2 && kind != 4 && kind != 8 && kind != 16)) {
            append_error(diag, "`kind` argument of `index` must be a valid integer kind", loc);
            return nullptr;
        }
        // INDEX counts characters, so walk the values character by character
        // rather than byte by byte: for kind > 1 one character can span
        // several UTF-8 bytes.
        std::vector<std::string> string =
            ASRUtils::string_value_characters(string_arg);
        std::vector<std::string> substring =
            ASRUtils::string_value_characters(substring_arg);
        size_t len = string.size();
        int64_t result = 0;
        auto matches_at = [&](size_t start) {
            if (start + substring.size() > string.size()) return false;
            for (size_t k = 0; k < substring.size(); k++) {
                if (string[start + k] != substring[k]) return false;
            }
            return true;
        };
        if (back) {
            for (size_t i=0; i<len; i++) {
                if (matches_at(len-i-1)) {
                    result = len-i;
                    break;
                }
            }
        } else {
            for (size_t i=0; i<len; i++) {
                if (matches_at(i)) {
                    result = i+1;
                    break;
                }
            }
        }

        ASR::ttype_t* return_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind));
        return ASRUtils::make_IntegerConstant_util(al, loc, result, return_type);
    }

    static inline ASR::expr_t* instantiate_SubstrIndex(Allocator &al, const Location &loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_index_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        int64_t character_kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        fill_func_arg("str",   ASRUtils::TYPE(ASR::make_String_t(al, loc, character_kind, nullptr,  ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        fill_func_arg("substr", ASRUtils::TYPE(ASR::make_String_t(al, loc, character_kind, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString)));
        fill_func_arg("back", arg_types[2]);
        fill_func_arg("kind", arg_types[3]);
        auto idx = declare(fn_name, return_type, ReturnVar);
        auto found = declare("found", arg_types[2], Local);
        auto i = declare("i", int32, Local);
        auto j = declare("j", int32, Local);
        auto k = declare("k", int32, Local);
        auto pos = declare("pos", int32, Local);

        /*
            function SubstrIndex_(string, substring, back, kind) result(r)
                character(len=*) :: string
                character(len=*) :: substring
                logical, optional :: back
                integer(kind) :: idx = 0
                integer :: i, j, k, pos, len_str, len_sub, idx
                logical :: found = .true.
                i = 1
                len_str = len(string)
                len_sub = len(substring)

                if (len_str < len_sub) then
                    found = .false.
                end if

                ! Only iterate while a full-length match can still fit:
                ! the last valid starting position is len_str - len_sub + 1.
                do while (i <= len_str - len_sub + 1 .and. found)
                    k = 0
                    j = 1
                    do while (j <= len_sub .and. found)
                        pos = i + k
                        if( string(pos:pos) /= substring(j:j) ) then
                            found = .false.
                        end if
                        k = k + 1
                        j = j + 1
                    end do
                    if (found) then
                        idx = i
                        if (back .eqv. .true.) then
                            found = .true.
                        else
                            found = .false.
                        end if
                    else
                        found = .true.
                    end if
                    i = i + 1
                end do
            end function
        */
        body.push_back(al, b.Assignment(idx, b.i_t(0, return_type)));
        body.push_back(al, b.Assignment(i, b.i32(1)));
        body.push_back(al, b.Assignment(found, b.bool_t(1, arg_types[2])));
        body.push_back(al, b.If(b.Lt(b.StringLen(args[0]), b.StringLen(args[1])), {
            b.Assignment(found, b.bool_t(0, arg_types[2]))
        }, {}));

        body.push_back(al, b.While(b.And(b.LtE(i, b.Sub(b.Add(b.StringLen(args[0]), b.i32(1)), b.StringLen(args[1]))), b.Eq(found, b.bool_t(1, arg_types[2]))), {
            b.Assignment(k, b.i32(0)),
            b.Assignment(j, b.i32(1)),
            b.While(b.And(b.LtE(j, b.StringLen(args[1])), b.Eq(found, b.bool_t(1, arg_types[2]))), {
                b.Assignment(pos, b.Add(i, k)),
                b.If(b.NotEq(
                    b.StringSection(args[0], pos, pos),
                    b.StringSection(args[1], j, j)), {
                        b.Assignment(found, b.bool_t(0, arg_types[2]))
                }, {}),
                b.Assignment(j, b.Add(j, b.i32(1))),
                b.Assignment(k, b.Add(k, b.i32(1))),
            }),
            b.If(b.Eq(found, b.bool_t(1, arg_types[2])), {
                b.Assignment(idx, b.i2i_t(i, return_type)),
                b.Assignment(found, args[2])
            }, {
                b.Assignment(found, b.bool_t(1, arg_types[2]))
            }),
            b.Assignment(i, b.Add(i, b.i32(1))),
        }));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, idx, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace SubstrIndex

namespace MinExponent {

    static ASR::expr_t *eval_MinExponent(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int m_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        int result;
        if (m_kind == 4) {
            result = std::numeric_limits<float>::min_exponent;
        } else if (m_kind == 8) {
            result = std::numeric_limits<double>::min_exponent;
        } else if (m_kind == 10) {
            // x87 extended: 15-bit exponent, emin = -16381. Not the real(8) model.
            result = -16381;
        } else if (m_kind == 16) {
            result = -16381;
        } else {
            result = std::numeric_limits<double>::min_exponent;
        }
        return make_ConstantWithType(make_IntegerConstant_t, result, int32, loc);
    }

} // namespace MinExponent

namespace MaxExponent {

    static ASR::expr_t *eval_MaxExponent(Allocator &al, const Location &loc,
            ASR::ttype_t* /*t1*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        int m_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[0]));
        int result;
        if (m_kind == 4) {
            result = std::numeric_limits<float>::max_exponent;
        } else if (m_kind == 8) {
            result = std::numeric_limits<double>::max_exponent;
        } else if (m_kind == 10) {
            // x87 extended: 15-bit exponent, emax = 16384. Not the real(8) model.
            result = 16384;
        } else if (m_kind == 16) {
            result = 16384;
        } else {
            result = std::numeric_limits<double>::max_exponent;
        }
        return make_ConstantWithType(make_IntegerConstant_t, result, int32, loc);
    }

} // namespace MaxExponent

#define create_exp_macro(X, stdeval)                                                      \
namespace X {                                                                             \
    static inline ASR::expr_t* eval_##X(Allocator &al, const Location &loc,               \
            ASR::ttype_t *t, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {      \
        LCOMPILERS_ASSERT(ASRUtils::all_args_evaluated(args));                            \
        double rv = -1;                                                                   \
        if( ASRUtils::extract_value(args[0], rv) ) {                                      \
            double val = std::stdeval(rv);                                                \
            return ASRUtils::make_RealConstant_util(al, loc, val, t);                     \
        }                                                                                 \
        return nullptr;                                                                   \
    }                                                                                     \
} // namespace X

create_exp_macro(Exp2, exp2)
create_exp_macro(Expm1, expm1)

namespace Exp {

    static inline ASR::expr_t* eval_Exp(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        LCOMPILERS_ASSERT(ASRUtils::all_args_evaluated(args, false, true));
        lf_complex128 c16;
        if( ASRUtils::extract_complex_r16(args[0], c16) ) {
            return ASRUtils::make_ComplexConstant_c128(al, loc, lf_c128_exp(c16), t);
        }
        std::complex<long double> c10;
        if( ASRUtils::extract_complex_r10(args[0], c10) ) {
            return ASRUtils::make_ComplexConstant_r10(al, loc, std::exp(c10), t);
        }
        if( ASR::is_a<ASR::RealConstant_t>(*args[0]) &&
                ASRUtils::extract_kind_from_ttype_t(t) == 10 ) {
            // kind=10 m_r is a pointer to the long double bytes
            return ASRUtils::make_RealConstant_r10(al, loc, ::expl(
                ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[0]))), t);
        }
        if( ASR::is_a<ASR::RealConstant_t>(*args[0]) &&
                ASRUtils::extract_kind_from_ttype_t(t) == 16 ) {
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_exp(
                ASRUtils::real_constant_get_r16(
                    ASR::down_cast<ASR::RealConstant_t>(args[0]))), t);
        }
        double rv = -1;
        if( ASRUtils::extract_value(args[0], rv) ) {
            double val = std::exp(rv);
            return ASRUtils::make_RealConstant_util(al, loc, val, t);
        } else {
            std::complex<double> crv;
            if( ASRUtils::extract_value(args[0], crv) ) {
                std::complex<double> val = std::exp(crv);
                return ASRUtils::EXPR(ASRUtils::make_ComplexConstant_util(
                    al, loc, val.real(), val.imag(), t));
            }
        }
        return nullptr;
    }

    static inline ASR::expr_t* instantiate_Exp(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id, int index_kind) {
        if (is_real(*arg_types[0])) {
            Vec<ASR::expr_t *> args; args.reserve(al, 1);
            args.push_back(al, new_args[0].m_value);
            return EXPR(ASR::make_IntrinsicElementalFunction_t(al, loc,
                static_cast<int64_t>(IntrinsicElementalFunctions::Exp),
                args.p, 1, overload_id, return_type, nullptr));
        } else {
            return UnaryIntrinsicFunction::instantiate_functions(al, loc, scope,
                "exp", arg_types[0], return_type, new_args, overload_id, index_kind);
        }
    }

} // namespace Exp

namespace ErfcScaled {

    static inline ASR::expr_t* eval_ErfcScaled(Allocator &al, const Location &loc,
            ASR::ttype_t *t, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        LCOMPILERS_ASSERT(ASRUtils::all_args_evaluated(args));
        if (ASRUtils::extract_kind_from_ttype_t(t) == 16) {
            return ASRUtils::make_RealConstant_r16(al, loc, _lfortran_f128_erfc_scaled(
                ASRUtils::real_constant_get_r16(
                    ASR::down_cast<ASR::RealConstant_t>(args[0]))), t);
        }
        if (ASRUtils::extract_kind_from_ttype_t(t) == 10) {
            // Kind 10 stores a pointer in m_r. Fold exp(x**2)*erfc(x) in long double.
            long double val = ASRUtils::real_constant_get_r10(
                ASR::down_cast<ASR::RealConstant_t>(args[0]));
            long double result = expl(val * val) * erfcl(val);
            return ASRUtils::make_RealConstant_r10(al, loc, result, t);
        }
        double val = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
        return ASRUtils::make_RealConstant_util(al, loc,
            _lfortran_derfc_scaled(val), t);
    }

    static inline ASR::expr_t* instantiate_ErfcScaled(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        declare_basic_variables("_lcompilers_erfc_scaled_" + type_to_str_python_expr(arg_types[0], new_args[0].m_value));
        fill_func_arg("x", arg_types[0]);
        auto result = declare(fn_name, return_type, ReturnVar);
        /*
        * r = erfc_scaled(x)
        * r = exp(x**2) * erfc(x)
        * The runtime computes it directly, since exp(x**2) overflows and
        * erfc(x) underflows long before the product does.
        */

        int kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        if (kind == 4 || kind == 8 || kind == 16) {
            std::string c_func_name = kind == 4 ? "_lfortran_serfc_scaled"
                : kind == 8 ? "_lfortran_derfc_scaled" : "_lfortran_erfc_scaledq";
            ASR::symbol_t *s = b.create_c_func(c_func_name, fn_symtab, return_type, 1, arg_types);
            fn_symtab->add_symbol(c_func_name, s);
            dep.push_back(al, s2c(al, c_func_name));
            body.push_back(al, b.Assignment(result, b.Call(s, args, return_type)));
        } else {
            body.push_back(al, b.Assignment(result, b.Mul(
                b.CallIntrinsic(scope, {arg_types[0]}, {b.Pow(args[0], b.f_t(2, arg_types[0]))}, arg_types[0], 0, Exp::instantiate_Exp),
                b.CallIntrinsic(scope, {arg_types[0]}, {args[0]}, arg_types[0], 0, Erfc::instantiate_Erfc))));
        }

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args, body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);

    }

} // namespace ErfcScaled

namespace ListIndex {

static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
    ASRUtils::require_impl(x.n_args <= 4, "Call to list.index must have at most four arguments",
        x.base.base.loc, diagnostics);
    ASR::ttype_t* arg0_type = ASRUtils::expr_type(x.m_args[0]);
    ASRUtils::require_impl(ASR::is_a<ASR::List_t>(*arg0_type) &&
        ASRUtils::check_equal_type(ASRUtils::expr_type(x.m_args[1]), ASRUtils::get_contained_type(arg0_type), nullptr, nullptr),
        "First argument to list.index must be of list type and "
        "second argument must be of same type as list elemental type",
        x.base.base.loc, diagnostics);
    if(x.n_args >= 3) {
        ASRUtils::require_impl(
            ASR::is_a<ASR::Integer_t>(*ASRUtils::expr_type(x.m_args[2])),
            "Third argument to list.index must be an integer",
            x.base.base.loc, diagnostics);
    }
    if(x.n_args == 4) {
        ASRUtils::require_impl(
            ASR::is_a<ASR::Integer_t>(*ASRUtils::expr_type(x.m_args[3])),
            "Fourth argument to list.index must be an integer",
            x.base.base.loc, diagnostics);
    }
    ASRUtils::require_impl(ASR::is_a<ASR::Integer_t>(*x.m_type),
        "Return type of list.index must be an integer",
        x.base.base.loc, diagnostics);
}

static inline ASR::expr_t *eval_list_index(Allocator &/*al*/,
    const Location &/*loc*/, ASR::ttype_t */*t*/, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& /*diag*/) {
    // TODO: To be implemented for ListConstant expression
    return nullptr;
}


static inline ASR::asr_t* create_ListIndex(Allocator& al, const Location& loc,
    Vec<ASR::expr_t*>& args,
    diag::Diagnostics& diag) {
    int64_t overload_id = 0;
    ASR::expr_t* list_expr = args[0];
    ASR::ttype_t *type = ASRUtils::expr_type(list_expr);
    ASR::ttype_t *list_type = ASR::down_cast<ASR::List_t>(type)->m_type;
    ASR::ttype_t *ele_type = ASRUtils::expr_type(args[1]);
    if (!ASRUtils::check_equal_type(ele_type, list_type, nullptr, nullptr)) {
        std::string fnd = ASRUtils::get_type_code(ele_type);
        std::string org = ASRUtils::get_type_code(list_type);
        append_error(diag,
            "Type mismatch in 'index', the types must be compatible "
            "(found: '" + fnd + "', expected: '" + org + "')", loc);
        return nullptr;
    }
    if (args.size() >= 3) {
        overload_id = 1;
        if(!ASR::is_a<ASR::Integer_t>(*ASRUtils::expr_type(args[2]))) {
            append_error(diag, "Third argument to list.index must be an integer", loc);
            return nullptr;
        }
    }
    if (args.size() == 4) {
        overload_id = 2;
        if(!ASR::is_a<ASR::Integer_t>(*ASRUtils::expr_type(args[3]))) {
            append_error(diag, "Fourth argument to list.index must be an integer", loc);
            return nullptr;
        }
    }
    Vec<ASR::expr_t*> arg_values;
    arg_values.reserve(al, args.size());
    for( size_t i = 0; i < args.size(); i++ ) {
        arg_values.push_back(al, ASRUtils::expr_value(args[i]));
    }
    ASR::ttype_t *to_type = int32;
    ASR::expr_t* compile_time_value = eval_list_index(al, loc, to_type, arg_values, diag);
    return ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::ListIndex),
            args.p, args.size(), overload_id, to_type, compile_time_value);
}

} // namespace ListIndex

namespace ListReverse {

static inline ASR::expr_t *eval_ListReverse(Allocator &/*al*/,
    const Location &/*loc*/, ASR::ttype_t */*t*/, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& /*diag*/) {
    // TODO: To be implemented for ListConstant expression
    return nullptr;
}

} // namespace ListReverse

namespace ListPop {

static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
    ASRUtils::require_impl(x.n_args <= 2, "Call to list.pop must have at most one argument",
        x.base.base.loc, diagnostics);
    ASRUtils::require_impl(ASR::is_a<ASR::List_t>(*ASRUtils::expr_type(x.m_args[0])),
        "Argument to list.pop must be of list type",
        x.base.base.loc, diagnostics);
    switch(x.m_overload_id) {
        case 0:
            break;
        case 1:
            ASRUtils::require_impl(ASR::is_a<ASR::Integer_t>(*ASRUtils::expr_type(x.m_args[1])),
            "Argument to list.pop must be an integer",
            x.base.base.loc, diagnostics);
            break;
    }
    ASRUtils::require_impl(ASRUtils::check_equal_type(x.m_type,
            ASRUtils::get_contained_type(ASRUtils::expr_type(x.m_args[0])), nullptr, nullptr),
        "Return type of list.pop must be of same type as list's element type",
        x.base.base.loc, diagnostics);
}

static inline ASR::expr_t *eval_list_pop(Allocator &/*al*/,
    const Location &/*loc*/, ASR::ttype_t */*t*/, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& /*diag*/) {
    // TODO: To be implemented for ListConstant expression
    return nullptr;
}

static inline ASR::asr_t* create_ListPop(Allocator& al, const Location& loc,
    Vec<ASR::expr_t*>& args,
    diag::Diagnostics& diag) {
    if (args.size() > 2) {
        append_error(diag, "Call to list.pop must have at most one argument", loc);
        return nullptr;
    }
    if (args.size() == 2 &&
        !ASR::is_a<ASR::Integer_t>(*ASRUtils::expr_type(args[1]))) {
        append_error(diag, "Argument to list.pop must be an integer", loc);
        return nullptr;
    }

    ASR::expr_t* list_expr = args[0];
    ASR::ttype_t *type = ASRUtils::expr_type(list_expr);
    ASR::ttype_t *list_type = ASR::down_cast<ASR::List_t>(type)->m_type;

    Vec<ASR::expr_t*> arg_values;
    arg_values.reserve(al, args.size());
    for( size_t i = 0; i < args.size(); i++ ) {
        arg_values.push_back(al, ASRUtils::expr_value(args[i]));
    }
    ASR::ttype_t *to_type = list_type;
    ASR::expr_t* compile_time_value = eval_list_pop(al, loc, to_type, arg_values, diag);
    int64_t overload_id = (args.size() == 2);
    return ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::ListPop),
            args.p, args.size(), overload_id, to_type, compile_time_value);
}

} // namespace ListPop

namespace ListReserve {

static inline ASR::expr_t *eval_ListReserve(Allocator &/*al*/,
    const Location &/*loc*/, ASR::ttype_t *, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& /*diag*/) {
    // TODO: To be implemented for ListConstant expression
    return nullptr;
}

} // namespace ListReserve

namespace DictKeys {

static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
    ASRUtils::require_impl(x.n_args == 1, "Call to dict.keys must have no argument",
        x.base.base.loc, diagnostics);
    ASRUtils::require_impl(ASR::is_a<ASR::Dict_t>(*ASRUtils::expr_type(x.m_args[0])),
        "Argument to dict.keys must be of dict type",
        x.base.base.loc, diagnostics);
    ASRUtils::require_impl(ASR::is_a<ASR::List_t>(*x.m_type) &&
        ASRUtils::check_equal_type(ASRUtils::get_contained_type(x.m_type),
        ASRUtils::get_contained_type(ASRUtils::expr_type(x.m_args[0]), 0), nullptr, nullptr),
        "Return type of dict.keys must be of list of dict key element type",
        x.base.base.loc, diagnostics);
}

static inline ASR::expr_t *eval_dict_keys(Allocator &/*al*/,
    const Location &/*loc*/, ASR::ttype_t *, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& /*diag*/) {
    // TODO: To be implemented for DictConstant expression
    return nullptr;
}

static inline ASR::asr_t* create_DictKeys(Allocator& al, const Location& loc,
    Vec<ASR::expr_t*>& args,
    diag::Diagnostics& diag) {
    if (args.size() != 1) {
        append_error(diag, "Call to dict.keys must have no argument", loc);
        return nullptr;
    }

    ASR::expr_t* dict_expr = args[0];
    ASR::ttype_t *type = ASRUtils::expr_type(dict_expr);
    ASR::ttype_t *dict_keys_type = ASR::down_cast<ASR::Dict_t>(type)->m_key_type;

    Vec<ASR::expr_t*> arg_values;
    arg_values.reserve(al, args.size());
    for( size_t i = 0; i < args.size(); i++ ) {
        arg_values.push_back(al, ASRUtils::expr_value(args[i]));
    }
    ASR::ttype_t *to_type = List(dict_keys_type);
    ASR::expr_t* compile_time_value = eval_dict_keys(al, loc, to_type, arg_values, diag);
    return ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::DictKeys),
            args.p, args.size(), 0, to_type, compile_time_value);
}

} // namespace DictKeys

namespace DictValues {

static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
    ASRUtils::require_impl(x.n_args == 1, "Call to dict.values must have no argument",
        x.base.base.loc, diagnostics);
    ASRUtils::require_impl(ASR::is_a<ASR::Dict_t>(*ASRUtils::expr_type(x.m_args[0])),
        "Argument to dict.values must be of dict type",
        x.base.base.loc, diagnostics);
    ASRUtils::require_impl(ASR::is_a<ASR::List_t>(*x.m_type) &&
        ASRUtils::check_equal_type(ASRUtils::get_contained_type(x.m_type),
        ASRUtils::get_contained_type(ASRUtils::expr_type(x.m_args[0]), 1), nullptr, nullptr),
        "Return type of dict.values must be of list of dict value element type",
        x.base.base.loc, diagnostics);
}

static inline ASR::expr_t *eval_dict_values(Allocator &/*al*/,
    const Location &/*loc*/, ASR::ttype_t *, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& /*diag*/) {
    // TODO: To be implemented for DictConstant expression
    return nullptr;
}

static inline ASR::asr_t* create_DictValues(Allocator& al, const Location& loc,
    Vec<ASR::expr_t*>& args,
    diag::Diagnostics& diag) {
    if (args.size() != 1) {
        append_error(diag, "Call to dict.values must have no argument", loc);
        return nullptr;
    }

    ASR::expr_t* dict_expr = args[0];
    ASR::ttype_t *type = ASRUtils::expr_type(dict_expr);
    ASR::ttype_t *dict_values_type = ASR::down_cast<ASR::Dict_t>(type)->m_value_type;

    Vec<ASR::expr_t*> arg_values;
    arg_values.reserve(al, args.size());
    for( size_t i = 0; i < args.size(); i++ ) {
        arg_values.push_back(al, ASRUtils::expr_value(args[i]));
    }
    ASR::ttype_t *to_type = List(dict_values_type);
    ASR::expr_t* compile_time_value = eval_dict_values(al, loc, to_type, arg_values, diag);
    return ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::DictValues),
            args.p, args.size(), 0, to_type, compile_time_value);
}

} // namespace DictValues

namespace SetAdd {

static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
    ASRUtils::require_impl(x.n_args == 2, "Call to set.add must have exactly one argument",
        x.base.base.loc, diagnostics);
    ASRUtils::require_impl(ASR::is_a<ASR::Set_t>(*ASRUtils::expr_type(x.m_args[0])),
        "First argument to set.add must be of set type",
        x.base.base.loc, diagnostics);
    ASRUtils::require_impl(ASRUtils::check_equal_type(ASRUtils::expr_type(x.m_args[1]),
            ASRUtils::get_contained_type(ASRUtils::expr_type(x.m_args[0])), nullptr, nullptr),
        "Second argument to set.add must be of same type as set's element type",
        x.base.base.loc, diagnostics);
    ASRUtils::require_impl(x.m_type == nullptr,
        "Return type of set.add must be empty",
        x.base.base.loc, diagnostics);
}

static inline ASR::expr_t *eval_set_add(Allocator &/*al*/,
    const Location &/*loc*/, ASR::ttype_t *, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& /*diag*/) {
    // TODO: To be implemented for SetConstant expression
    return nullptr;
}

static inline ASR::asr_t* create_SetAdd(Allocator& al, const Location& loc,
    Vec<ASR::expr_t*>& args,
    diag::Diagnostics& diag) {
    if (args.size() != 2) {
        append_error(diag, "Call to set.add must have exactly one argument", loc);
        return nullptr;
    }
    if (!ASRUtils::check_equal_type(ASRUtils::expr_type(args[1]),
        ASRUtils::get_contained_type(ASRUtils::expr_type(args[0])), nullptr, nullptr)) {
        append_error(diag, "Argument to set.add must be of same type as set's "
            "element type", loc);
        return nullptr;
    }

    Vec<ASR::expr_t*> arg_values;
    arg_values.reserve(al, args.size());
    for( size_t i = 0; i < args.size(); i++ ) {
        arg_values.push_back(al, ASRUtils::expr_value(args[i]));
    }
    ASR::expr_t* compile_time_value = eval_set_add(al, loc, nullptr, arg_values, diag);
    return ASR::make_Expr_t(al, loc,
            ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::SetAdd),
            args.p, args.size(), 0, nullptr, compile_time_value)));
}

} // namespace SetAdd

namespace SetRemove {

static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
    ASRUtils::require_impl(x.n_args == 2, "Call to set.remove must have exactly one argument",
        x.base.base.loc, diagnostics);
    ASRUtils::require_impl(ASR::is_a<ASR::Set_t>(*ASRUtils::expr_type(x.m_args[0])),
        "First argument to set.remove must be of set type",
        x.base.base.loc, diagnostics);
    ASRUtils::require_impl(ASRUtils::check_equal_type(ASRUtils::expr_type(x.m_args[1]),
            ASRUtils::get_contained_type(ASRUtils::expr_type(x.m_args[0])), nullptr, nullptr),
        "Second argument to set.remove must be of same type as set's element type",
        x.base.base.loc, diagnostics);
    ASRUtils::require_impl(x.m_type == nullptr,
        "Return type of set.remove must be empty",
        x.base.base.loc, diagnostics);
}

static inline ASR::expr_t *eval_set_remove(Allocator &/*al*/,
    const Location &/*loc*/, ASR::ttype_t *, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& /*diag*/) {
    // TODO: To be implemented for SetConstant expression
    return nullptr;
}

static inline ASR::asr_t* create_SetRemove(Allocator& al, const Location& loc,
    Vec<ASR::expr_t*>& args,
    diag::Diagnostics& diag) {
    if (args.size() != 2) {
        append_error(diag, "Call to set.remove must have exactly one argument", loc);
        return nullptr;
    }
    if (!ASRUtils::check_equal_type(ASRUtils::expr_type(args[1]),
        ASRUtils::get_contained_type(ASRUtils::expr_type(args[0])), nullptr, nullptr)) {
        append_error(diag, "Argument to set.remove must be of same type as set's "
            "element type", loc);
        return nullptr;
    }

    Vec<ASR::expr_t*> arg_values;
    arg_values.reserve(al, args.size());
    for( size_t i = 0; i < args.size(); i++ ) {
        arg_values.push_back(al, ASRUtils::expr_value(args[i]));
    }
    ASR::expr_t* compile_time_value = eval_set_remove(al, loc, nullptr, arg_values, diag);
    return ASR::make_Expr_t(al, loc,
            ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::SetRemove),
            args.p, args.size(), 0, nullptr, compile_time_value)));
}

} // namespace SetRemove

/*
    The standard requires the result of MAX/MIN with character arguments to
    have the length of the longest argument, with a shorter selected argument
    blank-padded on the right. The helpers below build that length, and select
    and pad the value of compile-time arguments.
*/

static inline ASR::expr_t* select_string_arg(Allocator& al, const Location& loc,
        ASR::ttype_t* type, const Vec<ASR::expr_t*>& args, bool is_max) {
    ASR::StringConstant_t* selected = nullptr;
    int64_t selected_len = 0, max_len = 0;
    for (size_t i = 0; i < args.size(); i++) {
        ASR::StringConstant_t* arg = ASR::down_cast<ASR::StringConstant_t>(args[i]);
        int64_t len = string_value_characters(arg).size();
        max_len = std::max(max_len, len);
        int order = selected ? compare_string_values(arg, selected) : 0;
        if (!selected || (is_max ? order > 0 : order < 0)) {
            selected = arg;
            selected_len = len;
        }
    }
    ASR::expr_t* value = adjust_character_length(&selected->base, max_len,
        selected_len, loc, al);
    return EXPR(ASR::make_StringConstant_t(al, loc,
        ASR::down_cast<ASR::StringConstant_t>(value)->m_s, type));
}

static inline ASR::expr_t* get_string_length_expr(Allocator& al,
    const Location& loc, ASR::expr_t* arg) {
    ASR::String_t* str_type = ASRUtils::get_string_type(ASRUtils::expr_type(arg));
    if (str_type->m_len && str_type->m_len_kind == ASR::string_length_kindType::ExpressionLength) {
        return str_type->m_len;
    }
    return ASRUtils::EXPR(ASR::make_StringLen_t(al, loc, arg,
        ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr));
}

static inline ASR::expr_t* longest_string_length(Allocator& al,
    const Location& loc, ASR::expr_t** args, size_t n_args) {
    ASR::expr_t* max_len = get_string_length_expr(al, loc, args[0]);
    for (size_t i = 1; i < n_args; i++) {
        ASR::expr_t* len = get_string_length_expr(al, loc, args[i]);
        int64_t max_len_value, len_value;
        if (ASRUtils::is_value_constant(max_len, max_len_value) &&
                ASRUtils::is_value_constant(len, len_value)) {
            if (len_value > max_len_value) {
                max_len = len;
            }
        } else {
            ASR::ttype_t* int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASR::ttype_t* logical_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
            ASR::expr_t* test = ASRUtils::EXPR(ASR::make_IntegerCompare_t(al, loc,
                len, ASR::cmpopType::Gt, max_len, logical_type, nullptr));
            max_len = ASRUtils::EXPR(ASR::make_IfExp_t(al, loc, test, len, max_len,
                int32_type, nullptr));
        }
    }
    return max_len;
}

/*
    Returns `type` with its character length replaced by the length of the
    longest argument. The array shape (if any) of `type` is preserved.
*/
static inline ASR::ttype_t* set_longest_string_length(Allocator& al,
    const Location& loc, ASR::ttype_t* type, ASR::expr_t** args, size_t n_args) {
    ASR::String_t* str_type = ASRUtils::get_string_type(type);
    ASR::ttype_t* new_str_type = ASRUtils::TYPE(ASR::make_String_t(al, loc,
        str_type->m_kind, longest_string_length(al, loc, args, n_args),
        ASR::string_length_kindType::ExpressionLength, str_type->m_physical_type));
    if (ASR::is_a<ASR::Array_t>(*type)) {
        ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(type);
        return ASRUtils::TYPE(ASR::make_Array_t(al, loc, new_str_type,
            array_type->m_dims, array_type->n_dims, array_type->m_physical_type, array_type->m_memory_space));
    }
    return new_str_type;
}

namespace Max {

    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args > 1, "Call to max0 must have at least two arguments",
            x.base.base.loc, diagnostics);
        ASR::ttype_t* arg0_type = ASRUtils::extract_type(ASRUtils::expr_type(x.m_args[0]));
        ASRUtils::require_impl(ASR::is_a<ASR::Real_t>(*arg0_type) ||
            ASR::is_a<ASR::Integer_t>(*arg0_type) || ASR::is_a<ASR::String_t>(*arg0_type),
             "Arguments to max0 must be of real, integer or character type",
            x.base.base.loc, diagnostics);
        for(size_t i=0;i<x.n_args;i++){
            ASR::ttype_t* arg_type = ASRUtils::extract_type(ASRUtils::expr_type(x.m_args[i]));
            ASRUtils::require_impl((ASR::is_a<ASR::Real_t>(*arg_type) && ASR::is_a<ASR::Real_t>(*arg0_type)) ||
                                    (ASR::is_a<ASR::Integer_t>(*arg_type) && ASR::is_a<ASR::Integer_t>(*arg0_type)) ||
                                    (ASR::is_a<ASR::String_t>(*arg_type) && ASR::is_a<ASR::String_t>(*arg0_type) ),
            "All arguments must be of the same type",
            x.base.base.loc, diagnostics);
        }
    }

    static ASR::expr_t *eval_Max(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        LCOMPILERS_ASSERT(ASRUtils::all_args_evaluated(args));
        if (ASR::is_a<ASR::Real_t>(*arg_type)) {
            int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
            if (kind == 16) {
                lf_float128 max_val16 = ASRUtils::real_expr_get_r16(args[0]);
                for (size_t i = 1; i < args.size(); i++) {
                    lf_float128 val = ASRUtils::real_expr_get_r16(args[i]);
                    if (!_lfortran_f128_isnan(val) &&
                            (_lfortran_f128_isnan(max_val16) || _lfortran_f128_cmp(val, max_val16) > 0)) {
                        max_val16 = val;
                    }
                }
                return ASRUtils::make_RealConstant_r16(al, loc, max_val16, arg_type);
            }
            // Kind 10 stores a pointer in m_r. Comparing those bits swaps max.
            if (kind == 10) {
                long double max_val = ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[0]));
                for (size_t i = 1; i < args.size(); i++) {
                    long double val = ASRUtils::real_constant_get_r10(
                        ASR::down_cast<ASR::RealConstant_t>(args[i]));
                    max_val = fmaxl(max_val, val);
                }
                return ASRUtils::make_RealConstant_r10(al, loc, max_val, arg_type);
            }
            double max_val = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            for (size_t i = 1; i < args.size(); i++) {
                double val = ASR::down_cast<ASR::RealConstant_t>(args[i])->m_r;
                max_val = std::fmax(max_val, val);
            }
            return ASRUtils::make_RealConstant_util(al, loc, max_val, arg_type);
        } else if (ASR::is_a<ASR::Integer_t>(*arg_type)) {
            if (ASRUtils::extract_kind_from_ttype_t(arg_type) == 16) {
                lf_int128 max_val = ASRUtils::extract_int128_value(args[0]);
                for (size_t i = 1; i < args.size(); i++) {
                    lf_int128 val = ASRUtils::extract_int128_value(args[i]);
                    if (lf_i128_cmp(val, max_val) > 0) {
                        max_val = val;
                    }
                }
                return ASRUtils::make_IntegerConstant_i16(al, loc, max_val, arg_type);
            }
            int64_t max_val = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            for (size_t i = 1; i < args.size(); i++) {
                int64_t val = ASR::down_cast<ASR::IntegerConstant_t>(args[i])->m_n;
                max_val = std::max(max_val, val);
            }
            return ASR::down_cast<ASR::expr_t>(ASR::make_IntegerConstant_t(al, loc, max_val, arg_type));
        } else if (ASR::is_a<ASR::String_t>(*arg_type)) {
            return select_string_arg(al, loc, arg_type, args, true);
        } else {
            return nullptr;
        }
    }

    static inline ASR::asr_t* create_Max(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& diag) {
        bool is_compile_time = true;
        for(size_t i=0; i<100;i++){
            args.erase(nullptr);
        }
        if (args.size() < 2) {
            append_error(diag, "Intrinsic max0 must have 2 arguments", loc);
            return nullptr;
        }
        ASR::ttype_t *arg_type = ASRUtils::expr_type(args[0]);
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
        bool all_args_same_kind = true;
        for(size_t i=1; i<args.size(); i++) {
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[i])) != kind) {
                if (ASR::is_a<ASR::String_t>(*ASRUtils::extract_type(arg_type))) {
                    int arg_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[i]));
                    append_error(diag, "The `MAX` intrinsic requires all CHARACTER arguments to have the same kind; found kind " + std::to_string(kind) + " and " + std::to_string(arg_kind), loc);
                    return nullptr;
                }
                diag.semantic_warning_label("Different kinds of args in max is a non-standard extension", {loc},
                "help: ensure all arguments have the same kind to make it standard");
                all_args_same_kind = false;
            }
            if (ASRUtils::extract_type(arg_type)->type != ASRUtils::extract_type(ASRUtils::expr_type(args[i]))->type) {
                append_error(diag, "All arguments to max0 must be of the same type", loc);
            return nullptr;
            }
        }

        for(size_t i=1; i<args.size(); i++) {
            ASR::ttype_t *arg_type_idx = ASRUtils::expr_type(args[i]);
            arg_type_idx = ASRUtils::extract_type(arg_type_idx);
            if (!ASR::is_a<ASR::Integer_t>(*arg_type_idx) 
                && !ASR::is_a<ASR::Real_t>(*arg_type_idx) 
                && !ASR::is_a<ASR::String_t>(*arg_type_idx)) { 
                append_error(diag, "Arguments to max0 must be of real, integer or character type", loc);
                return nullptr;
            }
        }

        if (!all_args_same_kind){
            promote_arguments_kinds(al, loc, args, diag);
        }

        Vec<ASR::expr_t*> arg_values;
        arg_values.reserve(al, args.size());
        ASR::expr_t *arg_value;
        for(size_t i=0;i<args.size();i++){
            arg_value = ASRUtils::expr_value(args[i]);
            if (!arg_value) {
                is_compile_time = false;
            }
            arg_values.push_back(al, arg_value);
        }
        // For character arguments the result has the length of the longest
        // argument, and a shorter selected argument is blank-padded to it.
        ASR::ttype_t *return_type = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(ASRUtils::expr_type(args[0])));
        if (ASRUtils::is_character(*return_type)) {
            return_type = set_longest_string_length(al, loc, return_type, args.p, args.size());
        }
        if (is_compile_time) {
            ASR::expr_t *value = eval_Max(al, loc, return_type, arg_values, diag);
            return ASRUtils::make_IntrinsicElementalFunction_t_util(al, loc,
                static_cast<int64_t>(IntrinsicElementalFunctions::Max),
                args.p, args.n, 0, return_type, value);
        } else {
            return ASRUtils::make_IntrinsicElementalFunction_t_util(al, loc,
                static_cast<int64_t>(IntrinsicElementalFunctions::Max),
                args.p, args.n, 0, return_type, nullptr);
        }
    }

    static inline ASR::expr_t* instantiate_Max(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t overload_id, int /*index_kind*/) {
        // For integer/real without FunctionCall in args: use IntrinsicElementalFunction
        // which gets lowered to LLVM FCmp+select
        if (is_integer(*arg_types[0]) || is_real(*arg_types[0])) {
            bool has_func_call = false;
            for (size_t i = 0; i < new_args.size(); i++) {
                if (contains_function_call(new_args[i].m_value)) {
                    has_func_call = true;
                    break;
                }
            }
            if (!has_func_call) {
                Vec<ASR::expr_t*> args; args.reserve(al, new_args.size());
                for (size_t i = 0; i < new_args.size(); i++) {
                    args.push_back(al, new_args[i].m_value);
                }
                return EXPR(ASR::make_IntrinsicElementalFunction_t(al, loc,
                    static_cast<int64_t>(IntrinsicElementalFunctions::Max),
                    args.p, args.size(), overload_id, return_type, nullptr));
            }
        }
        // String or args contain FunctionCall: create wrapper function
        ASR::ttype_t *arg0_type = ASRUtils::extract_type(arg_types[0]);
        declare_basic_variables("_lcompilers_max0_" + type_to_str_python_expr(arg0_type, new_args[0].m_value));
        int64_t kind = extract_kind_from_ttype_t(arg0_type);
        ASR::ttype_t* function_return_type = return_type;
        if (ASRUtils::is_string_only(arg0_type)) {
            for (size_t i = 0; i < new_args.size(); i++) {
                fill_func_arg("x" + std::to_string(i), TYPE(ASR::make_String_t(al, loc, kind,
                    nullptr, ASR::AssumedLength, ASR::DescriptorString)));
            }
            // The result has the length of the longest argument, so that a
            // shorter selected argument gets blank-padded on assignment.
            function_return_type = TYPE(ASR::make_String_t(al, loc, kind,
                longest_string_length(al, loc, args.p, args.size()),
                ASR::ExpressionLength, ASR::DescriptorString));
        } else if (ASR::is_a<ASR::Real_t>(*arg0_type)) {
            for (size_t i = 0; i < new_args.size(); i++) {
                fill_func_arg("x" + std::to_string(i), ASRUtils::TYPE(ASR::make_Real_t(al, loc, kind)));
            }
        } else if (ASR::is_a<ASR::Integer_t>(*arg0_type)) {
            for (size_t i = 0; i < new_args.size(); i++) {
                fill_func_arg("x" + std::to_string(i), ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind)));
            }
        }
        return_type = ASRUtils::extract_type(return_type);
        auto result = declare(fn_name, function_return_type, ReturnVar);
        bool is_real_arg = ASR::is_a<ASR::Real_t>(*arg0_type);
        body.push_back(al, b.Assignment(result, args[0]));
        for (size_t i = 1; i < args.size(); i++) {
            ASR::expr_t *cond = b.Gt(args[i], result);
            if (is_real_arg) {
                cond = b.Or(cond, b.NotEq(result, result));
            }
            body.push_back(al, b.If(cond, {
                b.Assignment(result, args[i])
            }, {}));
        }
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

    static inline bool is_zero(ASR::expr_t* e) {
        int64_t value = -1;
        return ASR::is_a<ASR::IntegerConstant_t>(*e)
            && ASRUtils::extract_value(e, value) && value == 0;
    }

    // The length `x` if `extent` is the extent max(0, x) that create_extent
    // makes, possibly converted to another kind, or a local initialized on
    // entry with it (see ASRUtils::is_entry_initialized_local); otherwise
    // nullptr.
    static inline ASR::expr_t* get_clamped_length(ASR::expr_t* extent) {
        while (ASR::is_a<ASR::Cast_t>(*extent)) {
            extent = ASR::down_cast<ASR::Cast_t>(extent)->m_arg;
        }
        if (ASR::is_a<ASR::Var_t>(*extent)) {
            ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(extent)->m_v;
            if (!ASR::is_a<ASR::Variable_t>(*sym)) {
                return nullptr;
            }
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
            return ASRUtils::is_entry_initialized_local(*v)
                ? get_clamped_length(v->m_symbolic_value) : nullptr;
        }
        if (!ASR::is_a<ASR::IntrinsicElementalFunction_t>(*extent)) {
            return nullptr;
        }
        ASR::IntrinsicElementalFunction_t* max =
            ASR::down_cast<ASR::IntrinsicElementalFunction_t>(extent);
        if (!ASRUtils::is_intrinsic_max(*max) || max->n_args != 2) {
            return nullptr;
        }
        if (is_zero(max->m_args[0])) {
            return max->m_args[1];
        }
        return is_zero(max->m_args[1]) ? max->m_args[0] : nullptr;
    }

    // The extent of an explicit-shape dimension whose length `ub - lb + 1`
    // is `length`: max(0, length) (Fortran 2018, 8.5.8.2). A length that
    // cannot be negative, the size of an array or such an extent, is the
    // extent itself.
    static inline ASR::expr_t* create_extent(Allocator &al,
            ASR::expr_t* length) {
        ASR::expr_t* past_cast = length;
        while (ASR::is_a<ASR::Cast_t>(*past_cast)) {
            past_cast = ASR::down_cast<ASR::Cast_t>(past_cast)->m_arg;
        }
        if (ASR::is_a<ASR::ArraySize_t>(*past_cast)
                || ASR::is_a<ASR::StringLen_t>(*past_cast)
                || get_clamped_length(length) != nullptr) {
            return length;
        }
        const Location &loc = length->base.loc;
        ASR::ttype_t* type = ASRUtils::type_get_past_allocatable_pointer(
            ASRUtils::expr_type(length));
        int64_t value = 0;
        ASR::expr_t* length_value = ASRUtils::expr_value(length);
        if (length_value != nullptr
                && ASRUtils::extract_int64_from_constant(length_value, value)) {
            if (value >= 0) {
                return length;
            }
            return ASRUtils::make_IntegerConstant_util(al, loc, 0, type);
        }
        Vec<ASR::expr_t*> args;
        args.reserve(al, 2);
        args.push_back(al, ASRUtils::make_IntegerConstant_util(al, loc, 0, type));
        args.push_back(al, length);
        return EXPR(ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::Max),
            args.p, args.size(), 0, type, nullptr));
    }

}  // namespace Max

namespace Min {

    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args > 1, "Call to min0 must have at least two arguments",
            x.base.base.loc, diagnostics);
        ASR::ttype_t* arg0_type = ASRUtils::extract_type(ASRUtils::expr_type(x.m_args[0]));
        ASRUtils::require_impl(ASR::is_a<ASR::Real_t>(*arg0_type) ||
            ASR::is_a<ASR::Integer_t>(*arg0_type) || ASR::is_a<ASR::String_t>(*arg0_type),
             "Arguments to min0 must be of real, integer or character type",
            x.base.base.loc, diagnostics);
        for(size_t i=0;i<x.n_args;i++){
            ASR::ttype_t* arg_type = ASRUtils::extract_type(ASRUtils::expr_type(x.m_args[i]));
            ASRUtils::require_impl((ASR::is_a<ASR::Real_t>(*arg_type) && ASR::is_a<ASR::Real_t>(*arg0_type)) ||
                                    (ASR::is_a<ASR::Integer_t>(*arg_type) && ASR::is_a<ASR::Integer_t>(*arg0_type)) ||
                                    (ASR::is_a<ASR::String_t>(*arg_type) && ASR::is_a<ASR::String_t>(*arg0_type) ),
            "All arguments must be of the same type",
            x.base.base.loc, diagnostics);
        }
    }

    static ASR::expr_t *eval_Min(Allocator &al, const Location &loc,
            ASR::ttype_t *arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        LCOMPILERS_ASSERT(ASRUtils::all_args_evaluated(args));
        if (ASR::is_a<ASR::Real_t>(*arg_type)) {
            int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
            if (kind == 16) {
                lf_float128 min_val16 = ASRUtils::real_expr_get_r16(args[0]);
                for (size_t i = 1; i < args.size(); i++) {
                    lf_float128 val = ASRUtils::real_expr_get_r16(args[i]);
                    if (!_lfortran_f128_isnan(val) &&
                            (_lfortran_f128_isnan(min_val16) || _lfortran_f128_cmp(val, min_val16) < 0)) {
                        min_val16 = val;
                    }
                }
                return ASRUtils::make_RealConstant_r16(al, loc, min_val16, arg_type);
            }
            // Kind 10 stores a pointer in m_r. Comparing those bits swaps min.
            if (kind == 10) {
                long double min_val = ASRUtils::real_constant_get_r10(
                    ASR::down_cast<ASR::RealConstant_t>(args[0]));
                for (size_t i = 1; i < args.size(); i++) {
                    long double val = ASRUtils::real_constant_get_r10(
                        ASR::down_cast<ASR::RealConstant_t>(args[i]));
                    min_val = fminl(min_val, val);
                }
                return ASRUtils::make_RealConstant_r10(al, loc, min_val, arg_type);
            }
            double min_val = ASR::down_cast<ASR::RealConstant_t>(args[0])->m_r;
            for (size_t i = 1; i < args.size(); i++) {
                double val = ASR::down_cast<ASR::RealConstant_t>(args[i])->m_r;
                min_val = std::fmin(min_val, val);
            }
            return ASRUtils::make_RealConstant_util(al, loc, min_val, arg_type);
        } else if (ASR::is_a<ASR::Integer_t>(*arg_type)) {
            if (ASRUtils::extract_kind_from_ttype_t(arg_type) == 16) {
                lf_int128 min_val = ASRUtils::extract_int128_value(args[0]);
                for (size_t i = 1; i < args.size(); i++) {
                    lf_int128 val = ASRUtils::extract_int128_value(args[i]);
                    if (lf_i128_cmp(val, min_val) < 0) {
                        min_val = val;
                    }
                }
                return ASRUtils::make_IntegerConstant_i16(al, loc, min_val, arg_type);
            }
            int64_t min_val = ASR::down_cast<ASR::IntegerConstant_t>(args[0])->m_n;
            for (size_t i = 1; i < args.size(); i++) {
                int64_t val = ASR::down_cast<ASR::IntegerConstant_t>(args[i])->m_n;
                min_val = std::min(min_val, val);
            }
            return ASR::down_cast<ASR::expr_t>(ASR::make_IntegerConstant_t(al, loc, min_val, arg_type));
        } else if (ASR::is_a<ASR::String_t>(*arg_type)) {
            return select_string_arg(al, loc, arg_type, args, false);
        } else {
            return nullptr;
        }
    }

    static inline ASR::asr_t* create_Min(
        Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& diag) {
        bool is_compile_time = true;
        for(size_t i=0; i<100;i++){
            args.erase(nullptr);
        }
        if (args.size() < 2) {
            append_error(diag, "Intrinsic min0 must have 2 arguments", loc);
            return nullptr;
        }
        ASR::ttype_t *arg_type = ASRUtils::expr_type(args[0]);
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
        bool all_args_same_kind = true;
        for(size_t i=1; i<args.size(); i++){
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[i])) != kind) {
                if (ASR::is_a<ASR::String_t>(*ASRUtils::extract_type(arg_type))) {
                    int arg_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[i]));
                    append_error(diag, "The `MIN` intrinsic requires all CHARACTER arguments to have the same kind; found kind " + std::to_string(kind) + " and " + std::to_string(arg_kind), loc);
                    return nullptr;
                }
                diag.semantic_warning_label("Different kinds of args in min is a non-standard extension", {loc},
                "help: ensure all arguments have the same kind to make it standard");
                all_args_same_kind = false;
            }
            if (ASRUtils::extract_type(arg_type)->type != ASRUtils::extract_type(ASRUtils::expr_type(args[i]))->type) {
                append_error(diag, "All arguments to min0 must be of the same type", loc);
                return nullptr;
            }
        }

        for(size_t i=1; i<args.size(); i++) {
            ASR::ttype_t *arg_type_idx = ASRUtils::expr_type(args[i]);
            arg_type_idx = ASRUtils::extract_type(arg_type_idx);
            if (!ASR::is_a<ASR::Integer_t>(*arg_type_idx) 
                && !ASR::is_a<ASR::Real_t>(*arg_type_idx) 
                && !ASR::is_a<ASR::String_t>(*arg_type_idx)) { 
                append_error(diag, "Arguments to min0 must be of real, integer or character type", loc);
                return nullptr;
            }
        }

        if (!all_args_same_kind){
            promote_arguments_kinds(al, loc, args, diag);
        }

        Vec<ASR::expr_t*> arg_values;
        arg_values.reserve(al, args.size());
        ASR::expr_t *arg_value;
        for(size_t i=0;i<args.size();i++){
            arg_value = ASRUtils::expr_value(args[i]);
            if (!arg_value) {
                is_compile_time = false;
            }
            arg_values.push_back(al, arg_value);
        }
        // For character arguments the result has the length of the longest
        // argument, and a shorter selected argument is blank-padded to it.
        ASR::ttype_t *return_type = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(ASRUtils::expr_type(args[0])));
        if (ASRUtils::is_character(*return_type)) {
            return_type = set_longest_string_length(al, loc, return_type, args.p, args.size());
        }
        if (is_compile_time) {
            ASR::expr_t *value = eval_Min(al, loc, return_type, arg_values, diag);
            return ASRUtils::make_IntrinsicElementalFunction_t_util(al, loc,
                static_cast<int64_t>(IntrinsicElementalFunctions::Min),
                args.p, args.n, 0, return_type, value);
        } else {
            return ASRUtils::make_IntrinsicElementalFunction_t_util(al, loc,
                static_cast<int64_t>(IntrinsicElementalFunctions::Min),
                args.p, args.n, 0, return_type, nullptr);
        }
    }

    static inline ASR::expr_t* instantiate_Min(Allocator &al, const Location &loc,
        SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
        Vec<ASR::call_arg_t>& new_args, int64_t overload_id, int /*index_kind*/) {
        // For integer/real without FunctionCall in args: use IntrinsicElementalFunction
        // which gets lowered to LLVM FCmp+select
        if (is_integer(*arg_types[0]) || is_real(*arg_types[0])) {
            bool has_func_call = false;
            for (size_t i = 0; i < new_args.size(); i++) {
                if (contains_function_call(new_args[i].m_value)) {
                    has_func_call = true;
                    break;
                }
            }
            if (!has_func_call) {
                Vec<ASR::expr_t*> args; args.reserve(al, new_args.size());
                for (size_t i = 0; i < new_args.size(); i++) {
                    args.push_back(al, new_args[i].m_value);
                }
                return EXPR(ASR::make_IntrinsicElementalFunction_t(al, loc,
                    static_cast<int64_t>(IntrinsicElementalFunctions::Min),
                    args.p, args.size(), overload_id, return_type, nullptr));
            }
        }
        // String or args contain FunctionCall: create wrapper function
        ASR::ttype_t *arg0_type = ASRUtils::extract_type(arg_types[0]);
        declare_basic_variables("_lcompilers_min0_" + type_to_str_python_expr(arg0_type, new_args[0].m_value));
        int64_t kind = extract_kind_from_ttype_t(arg0_type);
        if (ASR::is_a<ASR::String_t>(*arg0_type)) {
            for (size_t i = 0; i < new_args.size(); i++) {
                fill_func_arg("x" + std::to_string(i), TYPE(ASR::make_String_t(al, loc, kind,
                    nullptr, ASR::AssumedLength, ASR::DescriptorString)));
            }
            // The result has the length of the longest argument, so that a
            // shorter selected argument gets blank-padded on assignment.
            return_type = TYPE(ASR::make_String_t(al, loc, kind,
                longest_string_length(al, loc, args.p, args.size()),
                ASR::string_length_kindType::ExpressionLength,
                ASR::string_physical_typeType::DescriptorString));
        } else if (ASR::is_a<ASR::Real_t>(*arg0_type)) {
            for (size_t i = 0; i < new_args.size(); i++) {
                fill_func_arg("x" + std::to_string(i), ASRUtils::TYPE(ASR::make_Real_t(al, loc, kind)));
            }
        } else if (ASR::is_a<ASR::Integer_t>(*arg0_type)) {
            for (size_t i = 0; i < new_args.size(); i++) {
                fill_func_arg("x" + std::to_string(i), ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind)));
            }
        }
        return_type = ASRUtils::extract_type(return_type);
        auto result = declare(fn_name, return_type, ReturnVar);
        bool is_real_arg = ASR::is_a<ASR::Real_t>(*arg0_type);
        body.push_back(al, b.Assignment(result, args[0]));
        for (size_t i = 1; i < args.size(); i++) {
            ASR::expr_t *cond = b.Lt(args[i], result);
            if (is_real_arg) {
                cond = b.Or(cond, b.NotEq(result, result));
            }
            body.push_back(al, b.If(cond, {
                b.Assignment(result, args[i])
            }, {}));
        }
        if (ASR::is_a<ASR::String_t>(*arg0_type)) {
            Vec<ASR::expr_t*> caller_args; caller_args.reserve(al, new_args.size());
            for (size_t i = 0; i < new_args.size(); i++) {
                caller_args.push_back(al, new_args[i].m_value);
            }
            return_type = TYPE(ASR::make_String_t(al, loc, kind,
                longest_string_length(al, loc, caller_args.p, caller_args.size()),
                ASR::string_length_kindType::ExpressionLength,
                ASR::string_physical_typeType::DescriptorString));
        }
        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, return_type, nullptr);
    }

} // namespace Min

namespace Partition {

    static inline ASR::expr_t* eval_Partition(Allocator &al, const Location &loc,
            std::string &s_var, std::string &sep) {
        /*
            using KMP algorithm to find separator inside string
            res_tuple: stores the resulting 3-tuple expression --->
            (if separator exist)           tuple:   (left of separator, separator, right of separator)
            (if separator does not exist)  tuple:   (string, "", "")
            res_tuple_type: stores the type of each expression present in resulting 3-tuple
        */
        ASRBuilder b(al, loc);
        int sep_pos = ASRUtils::KMP_string_match(s_var, sep);
        std::string first_res, second_res, third_res;
        if(sep_pos == -1) {
            /* seperator does not exist */
            first_res = s_var;
            second_res = "";
            third_res = "";
        } else {
            first_res = s_var.substr(0, sep_pos);
            second_res = sep;
            third_res = s_var.substr(sep_pos + sep.size());
        }

        Vec<ASR::expr_t *> res_tuple; res_tuple.reserve(al, 3);
        ASR::ttype_t *first_res_type = character(first_res.size());
        ASR::ttype_t *second_res_type = character(second_res.size());
        ASR::ttype_t *third_res_type = character(third_res.size());
        return b.TupleConstant({ b.StringConstant(first_res, first_res_type),
            b.StringConstant(second_res, second_res_type),
            b.StringConstant(third_res, third_res_type) },
            b.Tuple({first_res_type, second_res_type, third_res_type}));
    }

    static inline ASR::asr_t *create_partition(Allocator &al, const Location &loc,
            Vec<ASR::expr_t*> &args, ASR::expr_t *s_var,
            diag::Diagnostics& diag) {
        ASRBuilder b(al, loc);
        if (args.size() != 1) {
            append_error(diag, "str.partition() takes exactly one argument", loc);
            return nullptr;
        }
        ASR::expr_t *arg = args[0];
        if (!ASRUtils::is_character(*expr_type(arg))) {
            append_error(diag, "str.partition() takes one arguments of type: str", arg->base.loc);
            return nullptr;
        }

        Vec<ASR::expr_t *> e_args; e_args.reserve(al, 2);
        e_args.push_back(al, s_var);
        e_args.push_back(al, arg);

        ASR::ttype_t *return_type = b.Tuple({character(-2), character(-2), character(-2)});
        ASR::expr_t *value = nullptr;
        if (ASR::is_a<ASR::StringConstant_t>(*s_var)
         && ASR::is_a<ASR::StringConstant_t>(*arg)) {
            std::string s_sep = string_value(ASR::down_cast<ASR::StringConstant_t>(arg));
            std::string s_str = string_value(ASR::down_cast<ASR::StringConstant_t>(s_var));
            if (s_sep.size() == 0) {
                append_error(diag, "Separator cannot be an empty string", arg->base.loc);
                return nullptr;
            }
            value = eval_Partition(al, loc, s_str, s_sep);
        }

        return ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::Partition),
            e_args.p, e_args.n, 0, return_type, value);
    }

    static inline ASR::expr_t *instantiate_Partition(Allocator &al,
            const Location &loc, SymbolTable *scope,
            Vec<ASR::ttype_t*>& /*arg_types*/, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        // TODO: show runtime error for empty separator or pattern
        declare_basic_variables("_lpython_str_partition");
        fill_func_arg("target_string", character(-2));
        fill_func_arg("pattern", character(-2));

        auto result = declare("result", return_type, ReturnVar);
        auto index = declare("index", int32, Local);
        body.push_back(al, b.Assignment(index, b.Call(UnaryIntrinsicFunction::
            create_KMP_function(al, loc, scope), args, int32)));
        body.push_back(al, b.If(b.Eq(index, b.i_neg(b.i32(-1), int32)), {
                b.Assignment(result, b.TupleConstant({ args[0],
                    b.StringConstant("", character(0)),
                    b.StringConstant("", character(0)) },
                b.Tuple({character(-2), character(0), character(0)})))
            }, {
                b.Assignment(result, b.TupleConstant({
                    b.StringSection(args[0], b.i32(1), index), args[1],
                    b.StringSection(args[0], b.Add(index, b.StringLen(args[1])),
                        b.StringLen(args[0]))}, return_type))
            }));
        body.push_back(al, b.Return());
        ASR::symbol_t *fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, fn_sym);
        return b.Call(fn_sym, new_args, return_type, nullptr);
    }

} // namespace Partition

namespace Epsilon {

    static ASR::expr_t *eval_Epsilon(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        double epsilon_val = -1;
        ASRUtils::ASRBuilder b(al, loc);
        int32_t kind = extract_kind_from_ttype_t(arg_type);
        switch ( kind ) {
            case 4: {
                epsilon_val = std::numeric_limits<float>::epsilon(); break;
            } case 8: {
                epsilon_val = std::numeric_limits<double>::epsilon(); break;
            } case 10: {
                return ASRUtils::make_RealConstant_r10(al, loc,
                    std::numeric_limits<long double>::epsilon(),
                    arg_type);
            } case 16: {
                return ASRUtils::make_RealConstant_r16(al, loc,
                    _lfortran_float128_from_str("1.92592994438723585305597794258492732e-34"),
                    arg_type);
            } default: {
                break;
            }
        }
        return b.f_t(epsilon_val, arg_type);
    }

}  // namespace Epsilon

namespace Precision {

    static ASR::expr_t *eval_Precision(Allocator &al, const Location &loc,
            ASR::ttype_t* /*return_type*/, Vec<ASR::expr_t*> &args, diag::Diagnostics& diag) {
        int64_t precision_val = -1;
        ASRUtils::ASRBuilder b(al, loc);
        ASR::ttype_t *arg_type = expr_type(args[0]);
        int32_t kind = extract_kind_from_ttype_t(arg_type);
        switch ( kind ) {
            case 4: {
                precision_val = 6; break;
            } case 8: {
                precision_val = 15; break;
            } case 10: {
                precision_val = 18; break;
            } case 16: {
                precision_val = 33; break;
            } default: {
                append_error(diag, "Kind " + std::to_string(kind) + " is not supported yet", loc);
                return nullptr;
            }
        }
        return b.i32(precision_val);
    }

}  // namespace Precision

namespace Tiny {

    static ASR::expr_t *eval_Tiny(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& diag) {
        double tiny_value = -1;
        ASRUtils::ASRBuilder b(al, loc);
        int32_t kind = extract_kind_from_ttype_t(arg_type);
        switch ( kind ) {
            case 4: {
                tiny_value = std::numeric_limits<float>::min(); break;
            } case 8: {
                tiny_value = std::numeric_limits<double>::min(); break;
            } case 10: {
                return ASRUtils::make_RealConstant_r10(al, loc,
                    std::numeric_limits<long double>::min(),
                    arg_type);
            } case 16: {
                return ASRUtils::make_RealConstant_r16(al, loc,
                    _lfortran_float128_from_str("3.36210314311209350626267781732175260e-4932"),
                    arg_type);
            } default: {
                append_error(diag, "Kind " + std::to_string(kind) + " is not supported yet", loc);
                    return nullptr;
            }
        }
        return b.f_t(tiny_value, arg_type);
    }

}  // namespace Tiny

namespace Conjg {

    static ASR::expr_t *eval_Conjg(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &args, diag::Diagnostics& /*diag*/) {
        std::complex<double> crv;
        std::complex<long double> c10;
        ASR::expr_t* value = ASRUtils::expr_value(args[0]);
        if( value && ASR::is_a<ASR::ComplexConstant_t>(*value) &&
                ASRUtils::complex_constant_is_r16(ASR::down_cast<ASR::ComplexConstant_t>(value)) ) {
            ASR::ComplexConstant_t* c = ASR::down_cast<ASR::ComplexConstant_t>(value);
            return ASRUtils::make_ComplexConstant_r16(al, loc,
                ASRUtils::complex_constant_re_r16(c),
                _lfortran_f128_neg(ASRUtils::complex_constant_im_r16(c)), arg_type);
        } else if( ASRUtils::extract_complex_r10(value, c10) ) {
            return ASRUtils::make_ComplexConstant_r10(al, loc, std::conj(c10), arg_type);
        } else if( extract_value(args[0], crv) ) {
            std::complex<double> val = std::conj(crv);
            return EXPR(ASRUtils::make_ComplexConstant_util(
                al, loc, val.real(), val.imag(), arg_type));
        } else {
            return nullptr;
        }
    }

    static inline ASR::expr_t* instantiate_Conjg(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types, ASR::ttype_t *return_type,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/, int /*index_kind*/) {
        ASR::ttype_t *arg_type = ASRUtils::type_get_past_allocatable_pointer(arg_types[0]);
        std::string func_name = "_lcompilers_conjg_" + type_to_str_python_expr(arg_type, new_args[0].m_value);
        declare_basic_variables(func_name);
        if (scope->get_symbol(func_name)) {
            ASR::symbol_t *s = scope->get_symbol(func_name);
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
            return b.Call(s, new_args, expr_type(f->m_return_var), nullptr);
        }
        fill_func_arg("x", arg_type);
        auto result = declare(fn_name, arg_type, ReturnVar);
        // * r = cmplx(real(x), -aimag(x)), which changes the sign of a zero
        ASR::ttype_t* part_type = TYPE(ASR::make_Real_t(al, loc,
            extract_kind_from_ttype_t(arg_type)));
        ASR::expr_t* re = EXPR(ASR::make_ComplexRe_t(al, loc, args[0], part_type, nullptr));
        ASR::expr_t* im = EXPR(ASR::make_ComplexIm_t(al, loc, args[0], part_type, nullptr));
        body.push_back(al, b.Assignment(result, EXPR(ASR::make_ComplexConstructor_t(al, loc,
            re, b.f_neg(im, part_type), arg_type, nullptr))));

        ASR::symbol_t *f_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, result, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, f_sym);
        return b.Call(f_sym, new_args, ASRUtils::extract_type(return_type), nullptr);
    }

} // namespace Conjg

namespace Huge {

    static ASR::expr_t *eval_Huge(Allocator &al, const Location &loc,
            ASR::ttype_t* arg_type, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& diag) {
        ASRUtils::ASRBuilder b(al, loc);
        int32_t kind = extract_kind_from_ttype_t(arg_type);
        if (ASR::is_a<ASR::Integer_t>(*arg_type)) {
            int64_t huge_value = -1;
            switch ( kind ) {
                case 1: {
                    huge_value = std::numeric_limits<int8_t>::max(); break;
                } case 2: {
                    huge_value = std::numeric_limits<int16_t>::max(); break;
                } case 4: {
                    huge_value = std::numeric_limits<int32_t>::max(); break;
                } case 8: {
                    huge_value = std::numeric_limits<int64_t>::max(); break;
                } case 16: {
                    return ASRUtils::make_IntegerConstant_i16(al, loc, lf_i128_max(), arg_type);
                } default: {
                    append_error(diag, "Kind " + std::to_string(kind) + " is not supported yet", loc);
                    return nullptr;
                }
            }
            return b.i_t(huge_value, arg_type);
        } else {
            double huge_value = -1;
            switch ( kind ) {
                case 4: {
                    huge_value = std::numeric_limits<float>::max(); break;
                } case 8: {
                    huge_value = std::numeric_limits<double>::max(); break;
                } case 10: {
                    return ASRUtils::make_RealConstant_r10(al, loc,
                        std::numeric_limits<long double>::max(),
                        arg_type);
                } case 16: {
                    return ASRUtils::make_RealConstant_r16(al, loc,
                        _lfortran_float128_from_str("1.18973149535723176508575932662800702e4932"),
                        arg_type);
                } default: {
                    append_error(diag, "Kind " + std::to_string(kind) + " is not supported yet", loc);
                    return nullptr;
                }
            }
            return b.f_t(huge_value, arg_type);
        }
    }

}  // namespace Huge

namespace SymbolicSymbol {

    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        const Location& loc = x.base.base.loc;
        ASRUtils::require_impl(x.n_args == 1,
            "SymbolicSymbol intrinsic must have exactly 1 input argument",
            loc, diagnostics);

        ASR::ttype_t* input_type = ASRUtils::expr_type(x.m_args[0]);
        ASRUtils::require_impl(ASR::is_a<ASR::String_t>(*input_type),
            "SymbolicSymbol intrinsic expects a character input argument",
            loc, diagnostics);
    }

    static inline ASR::expr_t *eval_SymbolicSymbol(Allocator &/*al*/,
    const Location &/*loc*/, ASR::ttype_t *, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& /*diag*/) {
        // TODO
        return nullptr;
    }

    static inline ASR::asr_t* create_SymbolicSymbol(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args,
            diag::Diagnostics& diag) {
        if (args.size() != 1) {
            append_error(diag, "Intrinsic Symbol function accepts exactly 1 argument", loc);
            return nullptr;
        }

        ASR::ttype_t *type = ASRUtils::expr_type(args[0]);
        if (!ASRUtils::is_character(*type)) {
            append_error(diag, "Argument of the Symbol function must be a String",
                args[0]->base.loc);
            return nullptr;
        }

        ASR::ttype_t *to_type = ASRUtils::TYPE(ASR::make_SymbolicExpression_t(al, loc));
        return UnaryIntrinsicFunction::create_UnaryFunction(al, loc, args, eval_SymbolicSymbol,
            static_cast<int64_t>(IntrinsicElementalFunctions::SymbolicSymbol), 0, to_type, diag);
    }

} // namespace SymbolicSymbol

#define create_symbolic_binary_macro(X)                                                    \
namespace X{                                                                               \
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x,             \
            diag::Diagnostics& diagnostics) {                                              \
        ASRUtils::require_impl(x.n_args == 2, "Intrinsic function `"#X"` accepts"          \
            "exactly 2 arguments", x.base.base.loc, diagnostics);                          \
                                                                                           \
        ASR::ttype_t* left_type = ASRUtils::expr_type(x.m_args[0]);                        \
        ASR::ttype_t* right_type = ASRUtils::expr_type(x.m_args[1]);                       \
                                                                                           \
        ASRUtils::require_impl(ASR::is_a<ASR::SymbolicExpression_t>(*left_type) &&         \
            ASR::is_a<ASR::SymbolicExpression_t>(*right_type),                             \
            "Both arguments of `"#X"` must be of type SymbolicExpression",                 \
            x.base.base.loc, diagnostics);                                                 \
    }                                                                                      \
                                                                                           \
    static inline ASR::expr_t* eval_##X(Allocator &/*al*/, const Location &/*loc*/,        \
            ASR::ttype_t *, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {    \
        /*TODO*/                                                                           \
        return nullptr;                                                                    \
    }                                                                                      \
                                                                                           \
    static inline ASR::asr_t* create_##X(Allocator& al, const Location& loc,               \
            Vec<ASR::expr_t*>& args,                                                       \
            diag::Diagnostics& diag) {                                                     \
        if (args.size() != 2) {                                                            \
            append_error(diag, "Intrinsic function `"#X"` accepts exactly 2 arguments",    \
                loc);                                                                      \
            return nullptr;                                                                \
        }                                                                                  \
                                                                                           \
        for (size_t i = 0; i < args.size(); i++) {                                         \
            ASR::ttype_t* argtype = ASRUtils::expr_type(args[i]);                          \
            if(!ASR::is_a<ASR::SymbolicExpression_t>(*argtype)) {                          \
                append_error(diag,                                                         \
                    "Arguments of `"#X"` function must be of type SymbolicExpression",     \
                    args[i]->base.loc);                                                    \
                return nullptr;                                                            \
            }                                                                              \
        }                                                                                  \
                                                                                           \
        Vec<ASR::expr_t*> arg_values;                                                      \
        arg_values.reserve(al, args.size());                                               \
        for( size_t i = 0; i < args.size(); i++ ) {                                        \
            arg_values.push_back(al, ASRUtils::expr_value(args[i]));                       \
        }                                                                                  \
        ASR::ttype_t *to_type = ASRUtils::TYPE(ASR::make_SymbolicExpression_t(al, loc));   \
        ASR::expr_t* compile_time_value = eval_##X(al, loc, to_type, arg_values, diag);    \
        return ASR::make_IntrinsicElementalFunction_t(al, loc,                             \
                static_cast<int64_t>(IntrinsicElementalFunctions::X),                      \
                args.p, args.size(), 0, to_type, compile_time_value);                      \
    }                                                                                      \
} // namespace X

create_symbolic_binary_macro(SymbolicAdd)
create_symbolic_binary_macro(SymbolicSub)
create_symbolic_binary_macro(SymbolicMul)
create_symbolic_binary_macro(SymbolicDiv)
create_symbolic_binary_macro(SymbolicPow)
create_symbolic_binary_macro(SymbolicDiff)

#define create_symbolic_constants_macro(X)                                                \
namespace X {                                                                             \
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x,            \
            diag::Diagnostics& diagnostics) {                                             \
        const Location& loc = x.base.base.loc;                                            \
        ASRUtils::require_impl(x.n_args == 0,                                             \
            #X " does not take arguments", loc, diagnostics);                             \
    }                                                                                     \
                                                                                          \
    static inline ASR::expr_t* eval_##X(Allocator &/*al*/, const Location &/*loc*/,       \
            ASR::ttype_t *, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {   \
        /*TODO*/                                                                          \
        return nullptr;                                                                   \
    }                                                                                     \
                                                                                          \
    static inline ASR::asr_t* create_##X(Allocator& al, const Location& loc,              \
            Vec<ASR::expr_t*>& args,                                                      \
            diag::Diagnostics& diag) {                                                    \
        ASR::ttype_t *to_type = ASRUtils::TYPE(ASR::make_SymbolicExpression_t(al, loc));  \
        ASR::expr_t* compile_time_value = eval_##X(al, loc, to_type, args, diag);         \
        return ASR::make_IntrinsicElementalFunction_t(al, loc,                            \
                static_cast<int64_t>(IntrinsicElementalFunctions::X),                     \
                nullptr, 0, 0, to_type, compile_time_value);                              \
    }                                                                                     \
} // namespace X

create_symbolic_constants_macro(SymbolicPi)
create_symbolic_constants_macro(SymbolicE)

namespace SymbolicInteger {

    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args == 1,
            "SymbolicInteger intrinsic must have exactly 1 input argument",
            x.base.base.loc, diagnostics);

        ASR::ttype_t* input_type = ASRUtils::expr_type(x.m_args[0]);
        ASRUtils::require_impl(ASR::is_a<ASR::Integer_t>(*input_type),
            "SymbolicInteger intrinsic expects an integer input argument",
            x.base.base.loc, diagnostics);
    }

    static inline ASR::expr_t* eval_SymbolicInteger(Allocator &/*al*/,
    const Location &/*loc*/, ASR::ttype_t *, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& /*diag*/) {
        // TODO
        return nullptr;
    }

    static inline ASR::asr_t* create_SymbolicInteger(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args,
            diag::Diagnostics& diag) {
        ASR::ttype_t *to_type = ASRUtils::TYPE(ASR::make_SymbolicExpression_t(al, loc));
        return UnaryIntrinsicFunction::create_UnaryFunction(al, loc, args, eval_SymbolicInteger,
            static_cast<int64_t>(IntrinsicElementalFunctions::SymbolicInteger), 0, to_type, diag);
    }

} // namespace SymbolicInteger

namespace SymbolicHasSymbolQ {
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x,
        diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args == 2, "Intrinsic function SymbolicHasSymbolQ"
            "accepts exactly 2 arguments", x.base.base.loc, diagnostics);

        ASR::ttype_t* left_type = ASRUtils::expr_type(x.m_args[0]);
        ASR::ttype_t* right_type = ASRUtils::expr_type(x.m_args[1]);

        ASRUtils::require_impl(ASR::is_a<ASR::SymbolicExpression_t>(*left_type) &&
            ASR::is_a<ASR::SymbolicExpression_t>(*right_type),
            "Both arguments of SymbolicHasSymbolQ must be of type SymbolicExpression",
                x.base.base.loc, diagnostics);
    }

    static inline ASR::expr_t* eval_SymbolicHasSymbolQ(Allocator &/*al*/,
        const Location &/*loc*/, ASR::ttype_t *, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        /*TODO*/
        return nullptr;
    }

    static inline ASR::asr_t* create_SymbolicHasSymbolQ(Allocator& al,
        const Location& loc, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& diag) {

        if (args.size() != 2) {
            append_error(diag, "Intrinsic function SymbolicHasSymbolQ accepts exactly 2 arguments", loc);
            return nullptr;
        }

        for (size_t i = 0; i < args.size(); i++) {
            ASR::ttype_t* argtype = ASRUtils::expr_type(args[i]);
            if(!ASR::is_a<ASR::SymbolicExpression_t>(*argtype)) {
                append_error(diag, "Arguments of SymbolicHasSymbolQ function must be of type SymbolicExpression",
                    args[i]->base.loc);
                return nullptr;
            }
        }

        Vec<ASR::expr_t*> arg_values;
        arg_values.reserve(al, args.size());
        for( size_t i = 0; i < args.size(); i++ ) {
            arg_values.push_back(al, ASRUtils::expr_value(args[i]));
        }

        ASR::expr_t* compile_time_value = eval_SymbolicHasSymbolQ(al, loc, logical, arg_values, diag);
        return ASR::make_IntrinsicElementalFunction_t(al, loc,
            static_cast<int64_t>(IntrinsicElementalFunctions::SymbolicHasSymbolQ),
            args.p, args.size(), 0, logical, compile_time_value);
    }
} // namespace SymbolicHasSymbolQ

namespace SymbolicGetArgument {
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x,
        diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args == 2, "Intrinsic function SymbolicGetArgument"
            "accepts exactly 2 argument", x.base.base.loc, diagnostics);

        ASR::ttype_t* arg1_type = ASRUtils::expr_type(x.m_args[0]);
        ASR::ttype_t* arg2_type = ASRUtils::expr_type(x.m_args[1]);
        ASRUtils::require_impl(ASR::is_a<ASR::SymbolicExpression_t>(*arg1_type),
            "SymbolicGetArgument expects the first argument to be of type SymbolicExpression",
                x.base.base.loc, diagnostics);
        ASRUtils::require_impl(ASR::is_a<ASR::Integer_t>(*arg2_type),
            "SymbolicGetArgument expects the second argument to be of type Integer",
                x.base.base.loc, diagnostics);
    }

    static inline ASR::expr_t* eval_SymbolicGetArgument(Allocator &/*al*/,
        const Location &/*loc*/, ASR::ttype_t *, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {
        /*TODO*/
        return nullptr;
    }

    static inline ASR::asr_t* create_SymbolicGetArgument(Allocator& al,
        const Location& loc, Vec<ASR::expr_t*>& args,
        diag::Diagnostics& diag) {

        if (args.size() != 2) {
            append_error(diag, "Intrinsic function SymbolicGetArguments accepts exactly 2 argument", loc);
            return nullptr;
        }

        ASR::ttype_t* arg1_type = ASRUtils::expr_type(args[0]);
        ASR::ttype_t* arg2_type = ASRUtils::expr_type(args[1]);
        if (!ASR::is_a<ASR::SymbolicExpression_t>(*arg1_type)) {
            append_error(diag, "The first argument of SymbolicGetArgument function must be of type SymbolicExpression",
                    args[0]->base.loc);
                return nullptr;
        }
        if (!ASR::is_a<ASR::Integer_t>(*arg2_type)) {
            append_error(diag, "The second argument of SymbolicGetArgument function must be of type Integer",
                    args[1]->base.loc);
                return nullptr;
        }

        ASR::ttype_t *to_type = ASRUtils::TYPE(ASR::make_SymbolicExpression_t(al, loc));
        return UnaryIntrinsicFunction::create_UnaryFunction(al, loc, args, eval_SymbolicGetArgument,
            static_cast<int64_t>(IntrinsicElementalFunctions::SymbolicGetArgument),
            0, to_type, diag);
    }
} // namespace SymbolicGetArgument

#define create_symbolic_query_macro(X)                                                    \
namespace X {                                                                             \
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x,            \
            diag::Diagnostics& diagnostics) {                                             \
        const Location& loc = x.base.base.loc;                                            \
        ASRUtils::require_impl(x.n_args == 1,                                             \
            #X " must have exactly 1 input argument", loc, diagnostics);                  \
                                                                                          \
        ASR::ttype_t* input_type = ASRUtils::expr_type(x.m_args[0]);                      \
        ASRUtils::require_impl(ASR::is_a<ASR::SymbolicExpression_t>(*input_type),         \
            #X " expects an argument of type SymbolicExpression", loc, diagnostics);      \
    }                                                                                     \
                                                                                          \
    static inline ASR::expr_t* eval_##X(Allocator &/*al*/, const Location &/*loc*/,       \
            ASR::ttype_t *, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {   \
        /*TODO*/                                                                          \
        return nullptr;                                                                   \
    }                                                                                     \
                                                                                          \
    static inline ASR::asr_t* create_##X(Allocator& al, const Location& loc,              \
            Vec<ASR::expr_t*>& args,                                                      \
            diag::Diagnostics& diag) {                                                    \
        if (args.size() != 1) {                                                           \
            append_error(diag, "Intrinsic " #X " function accepts exactly 1 argument",    \
                loc);                                                                     \
            return nullptr;                                                               \
        }                                                                                 \
                                                                                          \
        ASR::ttype_t* argtype = ASRUtils::expr_type(args[0]);                             \
        if (!ASR::is_a<ASR::SymbolicExpression_t>(*argtype)) {                            \
            append_error(diag,                                                            \
                "Argument of " #X " function must be of type SymbolicExpression",         \
                args[0]->base.loc);                                                       \
            return nullptr;                                                               \
        }                                                                                 \
                                                                                          \
        return UnaryIntrinsicFunction::create_UnaryFunction(al, loc, args, eval_##X,      \
            static_cast<int64_t>(IntrinsicElementalFunctions::X), 0, logical, diag);      \
    }                                                                                     \
} // namespace X

create_symbolic_query_macro(SymbolicAddQ)
create_symbolic_query_macro(SymbolicMulQ)
create_symbolic_query_macro(SymbolicPowQ)
create_symbolic_query_macro(SymbolicLogQ)
create_symbolic_query_macro(SymbolicSinQ)

#define create_symbolic_unary_macro(X)                                                    \
namespace X {                                                                             \
    static inline void verify_args(const ASR::IntrinsicElementalFunction_t& x,            \
            diag::Diagnostics& diagnostics) {                                             \
        const Location& loc = x.base.base.loc;                                            \
        ASRUtils::require_impl(x.n_args == 1,                                             \
            #X " must have exactly 1 input argument", loc, diagnostics);                  \
                                                                                          \
        ASR::ttype_t* input_type = ASRUtils::expr_type(x.m_args[0]);                      \
        ASRUtils::require_impl(ASR::is_a<ASR::SymbolicExpression_t>(*input_type),         \
            #X " expects an argument of type SymbolicExpression", loc, diagnostics);      \
    }                                                                                     \
                                                                                          \
    static inline ASR::expr_t* eval_##X(Allocator &/*al*/, const Location &/*loc*/,       \
            ASR::ttype_t *, Vec<ASR::expr_t*> &/*args*/, diag::Diagnostics& /*diag*/) {   \
        /*TODO*/                                                                          \
        return nullptr;                                                                   \
    }                                                                                     \
                                                                                          \
    static inline ASR::asr_t* create_##X(Allocator& al, const Location& loc,              \
            Vec<ASR::expr_t*>& args,                                                      \
            diag::Diagnostics& diag) {                                                    \
        if (args.size() != 1) {                                                           \
            append_error(diag, "Intrinsic " #X " function accepts exactly 1 argument",    \
                loc);                                                                     \
            return nullptr;                                                               \
        }                                                                                 \
                                                                                          \
        ASR::ttype_t* argtype = ASRUtils::expr_type(args[0]);                             \
        if (!ASR::is_a<ASR::SymbolicExpression_t>(*argtype)) {                            \
            append_error(diag,                                                            \
                "Argument of " #X " function must be of type SymbolicExpression",         \
                args[0]->base.loc);                                                       \
            return nullptr;                                                               \
        }                                                                                 \
                                                                                          \
        ASR::ttype_t *to_type = ASRUtils::TYPE(ASR::make_SymbolicExpression_t(al, loc));  \
        return UnaryIntrinsicFunction::create_UnaryFunction(al, loc, args, eval_##X,      \
            static_cast<int64_t>(IntrinsicElementalFunctions::X), 0, to_type, diag);      \
    }                                                                                     \
} // namespace X

create_symbolic_unary_macro(SymbolicSin)
create_symbolic_unary_macro(SymbolicCos)
create_symbolic_unary_macro(SymbolicLog)
create_symbolic_unary_macro(SymbolicExp)
create_symbolic_unary_macro(SymbolicAbs)
create_symbolic_unary_macro(SymbolicExpand)

} // namespace LCompilers::ASRUtils

#endif // LIBASR_PASS_INTRINSIC_FUNCTIONS_H
