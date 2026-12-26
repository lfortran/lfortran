#ifndef LIBASR_PASS_INTRINSIC_SUBROUTINES_H
#define LIBASR_PASS_INTRINSIC_SUBROUTINES_H


#include "libasr/pass/intrinsic_function_registry.h"
#include <libasr/asr_builder.h>
#include <libasr/casting_utils.h>

namespace LCompilers::ASRUtils {

/*
To add a new subroutine implementation,

1. Create a new namespace like, `Sin`, `LogGamma` in this file.
2. In the above created namespace add `eval_*`, `instantiate_*`, and `create_*`.
3. Then register in the maps present in `IntrinsicImpureSubroutineRegistry`.

You can use helper macros and define your own helper macros to reduce
the code size.
*/

enum class IntrinsicImpureSubroutines : int64_t {
    RandomNumber,
    RandomInit,
    RandomSeed,
    GetCommand,
    GetEnvironmentVariable,
    ExecuteCommandLine,
    GetCommandArgument,
    CpuTime,
    Srand,
    SystemClock,
    DateAndTime,
    MoveAlloc,
    Mvbits,
    Abort,
    System,
    Sleep,
    CoSum,
    CoMax,
    CoMin,
    CoBroadcast,
    Exit,
    GetCwd,
    Pause,
    Chdir,
    Rename,
    Etime,
    GetLog,
    Itime,
    FDate,
    HostNm,
    Tokenize,
    AtomicDefine,
    AtomicRef,
    Dtime,
    EventQuery,
    RegisterStartupInitializer,
    // ...
};

typedef ASR::stmt_t* (*impl_subroutine)(
    Allocator&, const Location &,
    SymbolTable*, Vec<ASR::ttype_t*>&,
    Vec<ASR::call_arg_t>&, int64_t);

typedef ASR::asr_t* (*create_intrinsic_subroutine)(
    Allocator&, const Location&,
    Vec<ASR::expr_t*>&,
    diag::Diagnostics&);

typedef void (*verify_subroutine)(
    const ASR::IntrinsicImpureSubroutine_t&,
    diag::Diagnostics&);

typedef ASR::expr_t* (*get_initial_value_sub)(Allocator&, ASR::ttype_t*);

namespace GetCwd {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 1 || x.n_args == 2,
            "getcwd requires one or two arguments", x.base.base.loc, diagnostics);
        if (x.n_args > 0) {
            require_impl(valid_output(x.m_args[0]),
                "getcwd requires a scalar default-kind character output variable", x.base.base.loc, diagnostics);
        }
        if (x.n_args == 2) {
            ASR::ttype_t* type = expr_type(x.m_args[1]);
            require_impl(is_integer(*type) && !is_array(type) && definable_output(x.m_args[1]),
                "getcwd status must be a scalar integer output variable", x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_GetCwdSubroutine(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (!valid_output(args[0])) {
            append_error(diag, "getcwd requires a scalar default-kind character output variable", loc);
            return nullptr;
        }
        Vec<ASR::expr_t*> actuals; actuals.reserve(al, 2);
        actuals.push_back(al, args[0]);
        if (args[1]) {
            ASR::ttype_t* type = expr_type(args[1]);
            if (!is_integer(*type) || is_array(type) || !definable_output(args[1])) {
                append_error(diag, "getcwd status must be a scalar integer output variable", loc);
                return nullptr;
            }
            actuals.push_back(al, args[1]);
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::GetCwd), actuals.p, actuals.n, 0);
    }

    static inline ASR::stmt_t* instantiate_GetCwdSubroutine(Allocator& al, const Location& loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        declare_basic_variables("_lcompilers_getcwd_subroutine");
        fill_func_arg_sub("buffer", b.String(nullptr, ASR::AssumedLength), Out);
        ASR::expr_t* status = runtime_call(al, loc, fn_symtab, args[0], dep);
        if (arg_types.n == 2) {
            fill_func_arg_sub("status", arg_types[1], Out);
            status = CastingUtil::perform_casting(status, arg_types[1], al, loc);
            body.push_back(al, b.Assignment(args[1], status));
        } else {
            ASR::expr_t* ignored = declare("status", int32, Local);
            body.push_back(al, b.Assignment(ignored, status));
        }
        ASR::symbol_t* subroutine = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, subroutine);
        return b.SubroutineCall(subroutine, new_args);
    }

} // namespace GetCwd

namespace FDate {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 1,
            "fdate requires one argument", x.base.base.loc, diagnostics);
        if (x.n_args == 1) {
            require_impl(GetCwd::valid_output(x.m_args[0]),
                "fdate requires a scalar default-kind character output variable", x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_FDateSubroutine(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (!GetCwd::valid_output(args[0])) {
            append_error(diag, "fdate requires a scalar default-kind character output variable", loc);
            return nullptr;
        }
        Vec<ASR::expr_t*> actuals; actuals.reserve(al, 1);
        actuals.push_back(al, args[0]);
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::FDate), actuals.p, actuals.n, 0);
    }

    static inline ASR::stmt_t* instantiate_FDateSubroutine(Allocator& al, const Location& loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& /*arg_types*/,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        declare_basic_variables("_lcompilers_fdate_subroutine");
        fill_func_arg_sub("date", b.String(nullptr, ASR::AssumedLength), Out);
        body.push_back(al, runtime_call(al, loc, fn_symtab, args[0], dep));
        ASR::symbol_t* subroutine = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, subroutine);
        return b.SubroutineCall(subroutine, new_args);
    }

} // namespace FDate

namespace HostNm {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 1 || x.n_args == 2,
            "hostnm requires one or two arguments", x.base.base.loc, diagnostics);
        if (x.n_args > 0) {
            require_impl(GetCwd::valid_output(x.m_args[0]),
                "hostnm requires a scalar default-kind character output variable", x.base.base.loc, diagnostics);
        }
        if (x.n_args == 2) {
            ASR::ttype_t* type = expr_type(x.m_args[1]);
            require_impl(is_integer(*type) && !is_array(type) && GetCwd::definable_output(x.m_args[1]),
                "hostnm status must be a scalar integer output variable", x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_HostNmSubroutine(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (!GetCwd::valid_output(args[0])) {
            append_error(diag, "hostnm requires a scalar default-kind character output variable", loc);
            return nullptr;
        }
        Vec<ASR::expr_t*> actuals; actuals.reserve(al, 2);
        actuals.push_back(al, args[0]);
        if (args[1]) {
            ASR::ttype_t* type = expr_type(args[1]);
            if (!is_integer(*type) || is_array(type) || !GetCwd::definable_output(args[1])) {
                append_error(diag, "hostnm status must be a scalar integer output variable", loc);
                return nullptr;
            }
            actuals.push_back(al, args[1]);
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::HostNm), actuals.p, actuals.n, 0);
    }

    static inline ASR::stmt_t* instantiate_HostNmSubroutine(Allocator& al, const Location& loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        declare_basic_variables("_lcompilers_hostnm_subroutine");
        fill_func_arg_sub("buffer", b.String(nullptr, ASR::AssumedLength), Out);
        ASR::expr_t* status = runtime_call(al, loc, fn_symtab, args[0], dep);
        if (arg_types.n == 2) {
            fill_func_arg_sub("status", arg_types[1], Out);
            status = CastingUtil::perform_casting(status, arg_types[1], al, loc);
            body.push_back(al, b.Assignment(args[1], status));
        } else {
            ASR::expr_t* ignored = declare("status", int32, Local);
            body.push_back(al, b.Assignment(ignored, status));
        }
        ASR::symbol_t* subroutine = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, subroutine);
        return b.SubroutineCall(subroutine, new_args);
    }

} // namespace HostNm

namespace GetLog {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 1,
            "getlog requires one argument", x.base.base.loc, diagnostics);
        if (x.n_args == 1) {
            require_impl(GetCwd::valid_output(x.m_args[0]),
                "getlog requires a scalar default-kind character output variable", x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_GetLog(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (args.n != 1 || !GetCwd::valid_output(args[0])) {
            append_error(diag, "getlog requires a scalar default-kind character output variable", loc);
            return nullptr;
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::GetLog), args.p, args.n, 0);
    }

    static inline ASR::stmt_t* runtime_call(Allocator& al, const Location& loc,
            SymbolTable* scope, ASR::expr_t* buffer, SetChar& dep) {
        ASRBuilder b(al, loc);
        std::string name = "_lfortran_getlog";
        Vec<ASR::ttype_t*> types; types.reserve(al, 2);
        types.push_back(al, b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1));
        types.push_back(al, int64);
        ASR::symbol_t* interface = b.create_c_subroutine_interface(
            name, scope, types, {"buffer", "length"}, {false, true});
        ASR::Variable_t* output = EXPR2VAR(ASR::down_cast<ASR::Function_t>(interface)->m_args[0]);
        output->m_intent = ASR::intentType::Out;
        scope->add_symbol(name, interface);
        dep.push_back(al, s2c(al, name));
        Vec<ASR::call_arg_t> actuals; actuals.reserve(al, 2);
        actuals.push_back(al, {loc, create_string_physical_cast(al, buffer, ASR::CChar)});
        actuals.push_back(al, {loc, EXPR(ASR::make_StringLen_t(al, loc, buffer, int64, nullptr))});
        return b.SubroutineCall(interface, actuals);
    }

    static inline ASR::stmt_t* instantiate_GetLog(Allocator& al, const Location& loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& /*arg_types*/,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        declare_basic_variables("_lcompilers_getlog_subroutine");
        fill_func_arg_sub("buffer", b.String(nullptr, ASR::AssumedLength), Out);
        body.push_back(al, runtime_call(al, loc, fn_symtab, args[0], dep));
        ASR::symbol_t* subroutine = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, subroutine);
        return b.SubroutineCall(subroutine, new_args);
    }

} // namespace GetLog

namespace Etime {

    static inline void verify_subroutine_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics, const std::string& name) {
        require_impl(x.n_args == 2,
            name + " requires two arguments", x.base.base.loc, diagnostics);
        if (x.n_args > 0) {
            require_impl(valid_values(x.m_args[0]),
                name + " values argument must be a rank-1 real(4) output array of size at least 2",
                x.base.base.loc, diagnostics);
        }
        if (x.n_args == 2) {
            require_impl(valid_time(x.m_args[1]),
                name + " time argument must be a scalar real(4) output variable",
                x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_subroutine(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag,
            IntrinsicImpureSubroutines id, const std::string& name) {
        if (args.n != 2 || !valid_values(args[0])) {
            append_error(diag, name + " values argument must be a rank-1 real(4) output array of size at least 2", loc);
            return nullptr;
        }
        if (!valid_time(args[1])) {
            append_error(diag, name + " time argument must be a scalar real(4) output variable", loc);
            return nullptr;
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(id), args.p, args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_subroutine(Allocator& al, const Location& loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, const std::string& name) {
        declare_basic_variables("_lcompilers_" + name + "_subroutine");
        ASR::ttype_t* values_type = elementwise_array_dummy_type(al, loc, arg_types[0]);
        fill_func_arg_sub("values", values_type, Out);
        fill_func_arg_sub("time", real32, Out);
        ASR::expr_t* user_time = declare("user_time", real32, Local);
        ASR::expr_t* sys_time = declare("sys_time", real32, Local);
        body.push_back(al, b.Assignment(args[1],
            runtime_call(al, loc, fn_symtab, user_time, sys_time, dep, name)));
        body.push_back(al, b.Assignment(b.ArrayItem_01(args[0], {b.i32(1)}), user_time));
        body.push_back(al, b.Assignment(b.ArrayItem_01(args[0], {b.i32(2)}), sys_time));
        ASR::symbol_t* subroutine = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, subroutine);
        return b.SubroutineCall(subroutine, new_args);
    }

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        verify_subroutine_args(x, diagnostics, "etime");
    }

    static inline ASR::asr_t* create_EtimeSubroutine(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        return create_subroutine(al, loc, args, diag, IntrinsicImpureSubroutines::Etime, "etime");
    }

    static inline ASR::stmt_t* instantiate_EtimeSubroutine(Allocator& al, const Location& loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        return instantiate_subroutine(al, loc, scope, arg_types, new_args, "etime");
    }

} // namespace Etime

namespace Dtime {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        Etime::verify_subroutine_args(x, diagnostics, "dtime");
    }

    static inline ASR::asr_t* create_DtimeSubroutine(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        return Etime::create_subroutine(al, loc, args, diag, IntrinsicImpureSubroutines::Dtime, "dtime");
    }

    static inline ASR::stmt_t* instantiate_DtimeSubroutine(Allocator& al, const Location& loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        return Etime::instantiate_subroutine(al, loc, scope, arg_types, new_args, "dtime");
    }

} // namespace Dtime

namespace Itime {

    static inline bool valid_values(ASR::expr_t* arg) {
        if (!arg) return false;
        ASR::ttype_t* type = expr_type(arg);
        if (!is_integer(*type) || extract_n_dims_from_ttype(type) != 1 ||
                !GetCwd::definable_output(arg)) {
            return false;
        }
        ASR::ttype_t* bare = type_get_past_allocatable_pointer(type);
        if (is_fixed_size_array(bare) && get_fixed_size_of_array(bare) < 3) {
            return false;
        }
        return true;
    }

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 1,
            "itime requires one argument", x.base.base.loc, diagnostics);
        if (x.n_args == 1) {
            require_impl(valid_values(x.m_args[0]),
                "itime values argument must be a rank-1 integer output array of size at least 3",
                x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_Itime(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (args.n != 1 || !valid_values(args[0])) {
            append_error(diag,
                "itime values argument must be a rank-1 integer output array of size at least 3",
                loc);
            return nullptr;
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::Itime), args.p, args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_Itime(Allocator& al, const Location& loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        declare_basic_variables("_lcompilers_itime_subroutine");
        ASR::ttype_t* values_type = elementwise_array_dummy_type(al, loc, arg_types[0]);
        fill_func_arg_sub("values", values_type, Out);

        std::string c_func_name = "_lfortran_itime";
        Vec<ASR::ttype_t*> param_types; param_types.reserve(al, 3);
        param_types.push_back(al, int32);
        param_types.push_back(al, int32);
        param_types.push_back(al, int32);
        ASR::symbol_t* c_sym = b.create_c_subroutine_interface(
            c_func_name, fn_symtab, param_types, {"hour", "minute", "second"});
        fn_symtab->add_symbol(c_func_name, c_sym);
        dep.push_back(al, s2c(al, c_func_name));

        ASR::expr_t* hour = declare("hour", int32, Local);
        ASR::expr_t* minute = declare("minute", int32, Local);
        ASR::expr_t* second = declare("second", int32, Local);
        Vec<ASR::call_arg_t> c_args; c_args.reserve(al, 3);
        c_args.push_back(al, {loc, hour});
        c_args.push_back(al, {loc, minute});
        c_args.push_back(al, {loc, second});
        body.push_back(al, b.SubroutineCall(c_sym, c_args));

        ASR::ttype_t* element_type = ASRUtils::type_get_past_array(extract_type(arg_types[0]));
        ASR::expr_t* hour_cast = CastingUtil::perform_casting(hour, element_type, al, loc);
        ASR::expr_t* minute_cast = CastingUtil::perform_casting(minute, element_type, al, loc);
        ASR::expr_t* second_cast = CastingUtil::perform_casting(second, element_type, al, loc);
        body.push_back(al, b.Assignment(b.ArrayItem_01(args[0], {b.i32(1)}), hour_cast));
        body.push_back(al, b.Assignment(b.ArrayItem_01(args[0], {b.i32(2)}), minute_cast));
        body.push_back(al, b.Assignment(b.ArrayItem_01(args[0], {b.i32(3)}), second_cast));

        ASR::symbol_t* subroutine = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, subroutine);
        return b.SubroutineCall(subroutine, new_args);
    }

} // namespace Itime

namespace Chdir {

    static inline bool scalar_default_character(ASR::expr_t* arg) {
        if (!arg) return false;
        ASR::ttype_t* type = expr_type(arg);
        return is_character(*type) && !is_array(type) &&
            extract_kind_from_ttype_t(type) == 1;
    }

    static inline bool scalar_integer_status(ASR::expr_t* arg) {
        if (!arg) return false;
        ASR::ttype_t* type = expr_type(arg);
        return is_integer(*type) && !is_array(type) &&
            GetCwd::definable_output(arg);
    }

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 1 || x.n_args == 2,
            "chdir requires one or two arguments", x.base.base.loc, diagnostics);
        if (x.n_args > 0) {
            require_impl(scalar_default_character(x.m_args[0]),
                "chdir name must be a scalar default-kind character",
                x.base.base.loc, diagnostics);
        }
        if (x.n_args == 2) {
            require_impl(scalar_integer_status(x.m_args[1]),
                "chdir status must be a scalar integer variable",
                x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_Chdir(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (!scalar_default_character(args[0])) {
            append_error(diag,
                "chdir name must be a scalar default-kind character", loc);
            return nullptr;
        }
        Vec<ASR::expr_t*> actuals; actuals.reserve(al, 2);
        actuals.push_back(al, args[0]);
        if (args[1]) {
            if (!scalar_integer_status(args[1])) {
                append_error(diag,
                    "chdir status must be a scalar integer variable", loc);
                return nullptr;
            }
            actuals.push_back(al, args[1]);
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::Chdir),
            actuals.p, actuals.n, 0);
    }

    // The runtime trims trailing blanks, as gfortran does, then calls chdir.
    static inline ASR::expr_t* runtime_call(Allocator& al, const Location& loc,
            SymbolTable* scope, ASR::expr_t* name, SetChar& dep) {
        ASRBuilder b(al, loc);
        std::string c_name = "_lfortran_chdir";
        Vec<ASR::ttype_t*> types; types.reserve(al, 2);
        types.push_back(al, b.UnboundedArray(b.String(b.i32(1),
            ASR::ExpressionLength, ASR::CChar), 1));
        types.push_back(al, int64);
        ASR::symbol_t* interface = b.create_c_func(c_name, scope, int32, 2, types);
        ASR::Variable_t* path = EXPR2VAR(ASR::down_cast<ASR::Function_t>(
            interface)->m_args[0]);
        path->m_intent = ASR::intentType::In;
        path->m_value_attr = false;
        scope->add_symbol(c_name, interface);
        dep.push_back(al, s2c(al, c_name));
        Vec<ASR::expr_t*> actuals; actuals.reserve(al, 2);
        actuals.push_back(al, create_string_physical_cast(al, name, ASR::CChar));
        actuals.push_back(al, EXPR(ASR::make_StringLen_t(al, loc, name, int64,
            nullptr)));
        return b.Call(interface, actuals, int32);
    }

    static inline ASR::stmt_t* instantiate_Chdir(Allocator& al, const Location& loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        declare_basic_variables("_lcompilers_chdir_subroutine");
        fill_func_arg_sub("name", b.String(nullptr, ASR::AssumedLength), In);
        ASR::expr_t* status = runtime_call(al, loc, fn_symtab, args[0], dep);
        if (arg_types.n == 2) {
            fill_func_arg_sub("status", arg_types[1], Out);
            status = CastingUtil::perform_casting(status, arg_types[1], al, loc);
            body.push_back(al, b.Assignment(args[1], status));
        } else {
            ASR::expr_t* ignored = declare("status", int32, Local);
            body.push_back(al, b.Assignment(ignored, status));
        }
        ASR::symbol_t* subroutine = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, subroutine);
        return b.SubroutineCall(subroutine, new_args);
    }

} // namespace Chdir

namespace Rename {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        require_impl(x.n_args == 2 || x.n_args == 3,
            "rename requires two or three arguments", x.base.base.loc, diagnostics);
        if (x.n_args > 0) {
            require_impl(Chdir::scalar_default_character(x.m_args[0]),
                "rename path1 must be a scalar default-kind character",
                x.base.base.loc, diagnostics);
        }
        if (x.n_args > 1) {
            require_impl(Chdir::scalar_default_character(x.m_args[1]),
                "rename path2 must be a scalar default-kind character",
                x.base.base.loc, diagnostics);
        }
        if (x.n_args == 3) {
            require_impl(Chdir::scalar_integer_status(x.m_args[2]),
                "rename status must be a scalar integer variable",
                x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_Rename(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (!Chdir::scalar_default_character(args[0])) {
            append_error(diag,
                "rename path1 must be a scalar default-kind character", loc);
            return nullptr;
        }
        if (!Chdir::scalar_default_character(args[1])) {
            append_error(diag,
                "rename path2 must be a scalar default-kind character", loc);
            return nullptr;
        }
        Vec<ASR::expr_t*> actuals; actuals.reserve(al, 3);
        actuals.push_back(al, args[0]);
        actuals.push_back(al, args[1]);
        if (args[2]) {
            if (!Chdir::scalar_integer_status(args[2])) {
                append_error(diag,
                    "rename status must be a scalar integer variable", loc);
                return nullptr;
            }
            actuals.push_back(al, args[2]);
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::Rename),
            actuals.p, actuals.n, 0);
    }

    // The runtime trims trailing blanks, as gfortran does, then calls rename.
    static inline ASR::expr_t* runtime_call(Allocator& al, const Location& loc,
            SymbolTable* scope, ASR::expr_t* path1, ASR::expr_t* path2,
            SetChar& dep) {
        ASRBuilder b(al, loc);
        std::string c_name = "_lfortran_rename";
        Vec<ASR::ttype_t*> types; types.reserve(al, 4);
        ASR::ttype_t* c_char_arr = b.UnboundedArray(b.String(b.i32(1),
            ASR::ExpressionLength, ASR::CChar), 1);
        types.push_back(al, c_char_arr);
        types.push_back(al, int64);
        types.push_back(al, c_char_arr);
        types.push_back(al, int64);
        ASR::symbol_t* interface = b.create_c_func(c_name, scope, int32, 4, types);
        ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(interface);
        ASR::Variable_t* p1 = EXPR2VAR(fn->m_args[0]);
        p1->m_intent = ASR::intentType::In;
        p1->m_value_attr = false;
        ASR::Variable_t* p2 = EXPR2VAR(fn->m_args[2]);
        p2->m_intent = ASR::intentType::In;
        p2->m_value_attr = false;
        scope->add_symbol(c_name, interface);
        dep.push_back(al, s2c(al, c_name));
        Vec<ASR::expr_t*> actuals; actuals.reserve(al, 4);
        actuals.push_back(al, create_string_physical_cast(al, path1, ASR::CChar));
        actuals.push_back(al, EXPR(ASR::make_StringLen_t(al, loc, path1, int64,
            nullptr)));
        actuals.push_back(al, create_string_physical_cast(al, path2, ASR::CChar));
        actuals.push_back(al, EXPR(ASR::make_StringLen_t(al, loc, path2, int64,
            nullptr)));
        return b.Call(interface, actuals, int32);
    }

    static inline ASR::stmt_t* instantiate_Rename(Allocator& al, const Location& loc,
            SymbolTable* scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        declare_basic_variables("_lcompilers_rename_subroutine");
        fill_func_arg_sub("path1", b.String(nullptr, ASR::AssumedLength), In);
        fill_func_arg_sub("path2", b.String(nullptr, ASR::AssumedLength), In);
        ASR::expr_t* status = runtime_call(al, loc, fn_symtab, args[0], args[1], dep);
        if (arg_types.n == 3) {
            fill_func_arg_sub("status", arg_types[2], Out);
            status = CastingUtil::perform_casting(status, arg_types[2], al, loc);
            body.push_back(al, b.Assignment(args[2], status));
        } else {
            ASR::expr_t* ignored = declare("status", int32, Local);
            body.push_back(al, b.Assignment(ignored, status));
        }
        ASR::symbol_t* subroutine = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, subroutine);
        return b.SubroutineCall(subroutine, new_args);
    }

} // namespace Rename

namespace RandomInit {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        if (x.n_args == 2) {
            ASRUtils::require_impl(x.m_overload_id == 0, "Overload Id for random_init expected to be 0, found " + std::to_string(x.m_overload_id), x.base.base.loc, diagnostics);
            ASRUtils::require_impl(ASRUtils::is_logical(*ASRUtils::expr_type(x.m_args[0])), "First argument must be of logical type", x.base.base.loc, diagnostics);
            ASRUtils::require_impl(ASRUtils::is_logical(*ASRUtils::expr_type(x.m_args[1])), "Second argument must be of logical type", x.base.base.loc, diagnostics);
        } else {
            ASRUtils::require_impl(false, "Unexpected number of args, random_init takes 2 arguments, found " + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_RandomInit(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 2);
        m_args.push_back(al, args[0]);
        m_args.push_back(al, args[1]);
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::RandomInit), m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_RandomInit(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        std::string c_func_name = "_lfortran_random_init";
        std::string new_name = "_lcompilers_random_init_";

        declare_basic_variables(new_name);
        fill_func_arg_sub("repeatable", arg_types[0], In);
        fill_func_arg_sub("image_distinct", arg_types[1], In);

        SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
        Vec<ASR::expr_t*> args_1; args_1.reserve(al, 2);
        ASR::ttype_t* logical_type = ASRUtils::extract_type(arg_types[0]);
        {
            ASR::expr_t *rep_arg = b.Variable(fn_symtab_1, "repeatable_c",
                logical_type, ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
            args_1.push_back(al, rep_arg);
            ASR::expr_t *img_arg = b.Variable(fn_symtab_1, "image_distinct_c",
                logical_type, ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
            args_1.push_back(al, img_arg);
        }
        ASR::expr_t *return_var_1 = b.Variable(fn_symtab_1, c_func_name,
           logical_type,
           ASRUtils::intent_return_var, nullptr, ASR::abiType::BindC, false);
        SetChar dep_1; dep_1.reserve(al, 1);
        Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 1);
        ASR::symbol_t *s = make_ASR_Function_t(c_func_name, fn_symtab_1, dep_1, args_1,
            body_1, return_var_1, ASR::abiType::BindC, ASR::deftypeType::Interface, s2c(al, c_func_name));
        fn_symtab->add_symbol(c_func_name, s);
        dep.push_back(al, s2c(al, c_func_name));
        Vec<ASR::expr_t*> call_args; call_args.reserve(al, 2);
        call_args.push_back(al, args[0]);
        call_args.push_back(al, args[1]);
        ASR::expr_t* discard = declare("_lcompilers_random_init_result", logical_type, Local);
        body.push_back(al, b.Assignment(discard, b.Call(s, call_args, logical_type)));
        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }
} // namespace RandomInit

namespace RandomSeed {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args <= 3, "random_seed can have maximum 3 args", x.base.base.loc, diagnostics);
        if (x.n_args == 1) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0])), "Arguments to random_seed must be of integer type", x.base.base.loc, diagnostics);
        } else if (x.n_args == 2) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0])) && ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0])), "Arguments to random_seed must be of integer type", x.base.base.loc, diagnostics);
        } else if (x.n_args == 3) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0])) && ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[1])) && ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[2])), "Arguments to random_seed must be of integer type", x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_RandomSeed(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 0);
        ASRBuilder b(al, loc);
        for (int i = 0; i < int(args.size()); i++) {
            if(args[i]) {
                m_args.push_back(al, args[i]);
            } else {
                m_args.push_back(al, b.f32(1));
            }
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::RandomSeed), m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_RandomSeed(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {

        std::string c_func_name_1 = "_lfortran_random_seed";
        std::string new_name = "_lcompilers_random_seed_";
        declare_basic_variables(new_name);
        int flag = 0;
        if (!is_real(*arg_types[0])) {
            fill_func_arg_sub("size", arg_types[0], Out);
            ASR::ttype_t* size_type = ASRUtils::extract_type(arg_types[0]);
            ASR::symbol_t *s_1 = b.create_c_func_subroutines(c_func_name_1, fn_symtab, 1, int32);
            fn_symtab->add_symbol(c_func_name_1, s_1);
            dep.push_back(al, s2c(al, c_func_name_1));
            Vec<ASR::expr_t*> call_args; call_args.reserve(al, 1);
            call_args.push_back(al, b.i32(8));
            body.push_back(al, b.Assignment(args[0],
                b.t2t(b.Call(s_1, call_args, int32), int32, size_type)));
        } else {
            fill_func_arg_sub("size", real32, In);
        }
        if (!is_real(*arg_types[1])) {
            flag = 1;
            ASR::ttype_t* put_type = elementwise_array_dummy_type(al, loc, arg_types[1]);
            fill_func_arg_sub("put", put_type, In);
            std::string put_func_name = "_lfortran_random_seed_put_i32";
            if (fn_symtab->get_symbol(put_func_name) == nullptr) {
                Vec<ASR::ttype_t*> put_param_types; put_param_types.reserve(al, 2);
                put_param_types.push_back(al, int32);
                put_param_types.push_back(al, int32);
                std::vector<std::string> put_param_names = {"value", "index"};
                std::vector<bool> put_value = {true, true};
                ASR::symbol_t* s_put = b.create_c_subroutine_interface(
                    put_func_name, fn_symtab, put_param_types, put_param_names, put_value);
                fn_symtab->add_symbol(put_func_name, s_put);
                dep.push_back(al, s2c(al, put_func_name));
            }
            ASR::symbol_t* s_put = fn_symtab->get_symbol(put_func_name);
            ASR::ttype_t* put_elem_type = ASRUtils::extract_type(arg_types[1]);
            for (int i = 1; i <= 8; i++) {
                std::vector<ASR::expr_t*> idx = {b.i32(i)};
                auto elem_var = declare("_put_elem_" + std::to_string(i),
                    int32, Local);
                body.push_back(al, b.Assignment(elem_var,
                    b.t2t(b.ArrayItem_01(args[1], idx), put_elem_type, int32)));
                Vec<ASR::call_arg_t> put_call_args; put_call_args.reserve(al, 2);
                put_call_args.push_back(al, ASR::call_arg_t{loc, elem_var});
                put_call_args.push_back(al, ASR::call_arg_t{loc, b.i32(i)});
                body.push_back(al, b.SubroutineCall(s_put, put_call_args));
            }
        } else {
            fill_func_arg_sub("put", real32, In);
        }
        if (!is_real(*arg_types[2])) {
            ASR::ttype_t* get_type = elementwise_array_dummy_type(al, loc, arg_types[2]);
            fill_func_arg_sub("get", get_type, Out);
            if (flag == 1) {
                body.push_back(al, b.Assignment(args[2], args[1]));
            } else {
                std::string get_func_name = "_lfortran_random_seed_get_i32";
                if (fn_symtab->get_symbol(get_func_name) == nullptr) {
                    ASR::symbol_t* s_get = b.create_c_func_subroutines_with_return_type(
                        get_func_name, fn_symtab, 1, {int32}, int32);
                    fn_symtab->add_symbol(get_func_name, s_get);
                    dep.push_back(al, s2c(al, get_func_name));
                }
                ASR::symbol_t* s_get = fn_symtab->get_symbol(get_func_name);
                ASR::ttype_t* elem_type = extract_type(arg_types[2]);
                std::vector<LCompilers::ASR::expr_t *> vals;
                for (int i = 1; i <= 8; i++) {
                    auto xx = declare("seed_" + std::to_string(i), elem_type, Local);
                    Vec<ASR::expr_t*> get_call_args; get_call_args.reserve(al, 1);
                    get_call_args.push_back(al, b.i32(i));
                    body.push_back(al, b.Assignment(xx, b.t2t(
                        b.Call(s_get, get_call_args, int32), int32, elem_type)));
                    vals.push_back(xx);
                }
                // `get` can be larger than the seed, which is stored into
                // its first elements
                for (size_t i = 0; i < vals.size(); i++) {
                    std::vector<ASR::expr_t*> idx = {b.i32(i + 1)};
                    body.push_back(al, b.Assignment(b.ArrayItem_01(args[2], idx), vals[i]));
                }
            }
        } else {
            fill_func_arg_sub("get", real32, In);
        }

        if (is_real(*arg_types[0]) && is_real(*arg_types[1]) && is_real(*arg_types[2])) {
            // `call random_seed()` with no arguments must reseed the RNG and
            // refresh the internal seed buffer, matching
            // `random_init(repeatable=.false., image_distinct=.false.)`.
            std::string c_func_name_2 = "_lfortran_random_init";
            SymbolTable *fn_symtab_2 = al.make_new<SymbolTable>(fn_symtab);
            Vec<ASR::expr_t*> args_2; args_2.reserve(al, 2);
            ASR::expr_t *rep_arg = b.Variable(fn_symtab_2, "repeatable_c",
                logical, ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
            args_2.push_back(al, rep_arg);
            ASR::expr_t *img_arg = b.Variable(fn_symtab_2, "image_distinct_c",
                logical, ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
            args_2.push_back(al, img_arg);
            ASR::expr_t *return_var_2 = b.Variable(fn_symtab_2, c_func_name_2,
                logical, ASRUtils::intent_return_var, nullptr, ASR::abiType::BindC, false);
            SetChar dep_2; dep_2.reserve(al, 1);
            Vec<ASR::stmt_t*> body_2; body_2.reserve(al, 1);
            ASR::symbol_t *s_2 = make_ASR_Function_t(c_func_name_2, fn_symtab_2, dep_2, args_2,
                body_2, return_var_2, ASR::abiType::BindC, ASR::deftypeType::Interface, s2c(al, c_func_name_2));
            fn_symtab->add_symbol(c_func_name_2, s_2);
            dep.push_back(al, s2c(al, c_func_name_2));
            Vec<ASR::expr_t*> call_args_2; call_args_2.reserve(al, 2);
            call_args_2.push_back(al, b.bool_t(false, logical));
            call_args_2.push_back(al, b.bool_t(false, logical));
            ASR::expr_t* discard_2 = declare("_lcompilers_random_seed_init_result", logical, Local);
            body.push_back(al, b.Assignment(discard_2, b.Call(s_2, call_args_2, logical)));
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }

} // namespace RandomSeed

namespace Srand {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args == 1, "srand takes 1 argument only", x.base.base.loc, diagnostics);
        if (x.n_args == 1) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0])), "Arguments to srand must be of integer type", x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_Srand(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        diag.semantic_warning_label(
                "`srand` is an LFortran extension", { loc }, "Use `random_init` instead");
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1); m_args.push_back(al, args[0]);
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::Srand), m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_Srand(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {

        std::string c_func_name = "_lfortran_init_random_seed";
        std::string new_name = "_lcompilers_srand_";
        declare_basic_variables(new_name);
        fill_func_arg_sub("r", arg_types[0], In);
        ASR::ttype_t* seed_type = ASRUtils::extract_type(arg_types[0]);
        SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
        Vec<ASR::expr_t*> args_1; args_1.reserve(al, 1);
        ASR::expr_t *arg = b.Variable(fn_symtab_1, "n", seed_type,
            ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
        args_1.push_back(al, arg);

        ASR::expr_t *return_var_1 = b.Variable(fn_symtab_1, c_func_name,
           seed_type,
           ASRUtils::intent_return_var, nullptr, ASR::abiType::BindC, false);

        SetChar dep_1; dep_1.reserve(al, 1);
        Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 1);
        ASR::symbol_t *s = make_ASR_Function_t(c_func_name, fn_symtab_1, dep_1, args_1,
            body_1, return_var_1, ASR::abiType::BindC, ASR::deftypeType::Interface, s2c(al, c_func_name));
        fn_symtab->add_symbol(c_func_name, s);
        dep.push_back(al, s2c(al, c_func_name));

        Vec<ASR::expr_t*> call_args; call_args.reserve(al, 1);
        call_args.push_back(al, args[0]);
        ASR::expr_t* discard = declare("_lcompilers_srand_result", seed_type, Local);
        body.push_back(al, b.Assignment(discard, b.Call(s, call_args, seed_type)));

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }

} // namespace Srand

namespace RandomNumber {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        if (x.n_args == 1)  {
            ASRUtils::require_impl(x.m_overload_id == 0, "Overload Id for random_number expected to be 0, found " + std::to_string(x.m_overload_id), x.base.base.loc, diagnostics);
        }
        else {
            ASRUtils::require_impl(false, "Unexpected number of args, random_number takes 1 arguments, found " + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_RandomNumber(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1); m_args.push_back(al, args[0]);
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::RandomNumber), m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_RandomNumber(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        std::string c_func_name;
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_types[0]);
        if ( kind == 4 ) {
            c_func_name = "_lfortran_sp_rand_num";
        } else if ( kind == 16 ) {
            c_func_name = "_lfortran_qp_rand_num";
        } else {
            c_func_name = "_lfortran_dp_rand_num";
        }
        std::string new_name = "_lcompilers_random_number_";

        declare_basic_variables(new_name);
        fill_func_arg_sub("r", ASRUtils::duplicate_type_with_empty_dims(al, arg_types[0]), Out);
        SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
        Vec<ASR::expr_t*> args_1; args_1.reserve(al, 1);
        ASR::expr_t *return_var_1 = nullptr;
        if (kind == 16) {
            // real(16) values are returned through a pointer argument to avoid
            // depending on the platform's fp128 return convention
            args_1.push_back(al, b.Variable(fn_symtab_1, "r",
                ASRUtils::extract_type(arg_types[0]), ASR::intentType::Out,
                nullptr, ASR::abiType::BindC, false));
        } else {
            return_var_1 = b.Variable(fn_symtab_1, c_func_name,
                ASRUtils::extract_type(arg_types[0]),
                ASRUtils::intent_return_var, nullptr, ASR::abiType::BindC, false);
        }
        SetChar dep_1; dep_1.reserve(al, 1);
        Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 1);
        ASR::symbol_t *s = make_ASR_Function_t(c_func_name, fn_symtab_1, dep_1, args_1,
            body_1, return_var_1, ASR::abiType::BindC, ASR::deftypeType::Interface, s2c(al, c_func_name));
        fn_symtab->add_symbol(c_func_name, s);
        dep.push_back(al, s2c(al, c_func_name));

        if (ASRUtils::is_array(ASRUtils::expr_type(args[0]))) {
            /*
                real :: b(3)
                call random_number(b)
                    To
                real :: b(3)
                do i=lbound(b,1),ubound(b,1)
                    call random_number(b(i))
                end do
            */
            ASR::dimension_t* array_dims = nullptr;
            int array_rank = checked_integer_cast<int>(extract_dimensions_from_ttype(arg_types[0], array_dims));
            std::vector<ASR::expr_t*> do_loop_variables;
            for (int i = 0; i < array_rank; i++) {
                do_loop_variables.push_back(declare("i_" + std::to_string(i), int32, Local));
            }
            ASR::stmt_t* func_call = b.CallIntrinsicSubroutine(scope, {ASRUtils::extract_type(arg_types[0])},
                                    {b.ArrayItem_01(args[0], do_loop_variables)}, 0, RandomNumber::instantiate_RandomNumber);
            fn_name = scope->get_unique_name(fn_name, false);
            body.push_back(al, PassUtils::create_do_loop_helper_random_number(al, loc, do_loop_variables, s, args[0],
                    ASRUtils::extract_type(arg_types[0]),
                    b.ArrayItem_01(args[0], do_loop_variables), func_call, 1));
        } else if (kind == 16) {
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 1);
            ASR::call_arg_t arg; arg.loc = loc; arg.m_value = args[0];
            call_args.push_back(al, arg);
            body.push_back(al, b.SubroutineCall(s, call_args));
        } else {
            Vec<ASR::expr_t*> call_args; call_args.reserve(al, 0);
            body.push_back(al, b.Assignment(args[0], b.Call(s, call_args, ASRUtils::extract_type(arg_types[0]))));
        }
        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }

} // namespace RandomNumber

namespace GetCommand {
    // kwarg_names_order = {"command", "length", "status"} -- Min = 0, Max = 3
    const int64_t COMMAND_BIT = 1 << 0;
    const int64_t LENGTH_BIT  = 1 << 1;
    const int64_t STATUS_BIT  = 1 << 2;
    const int64_t MAX_ARGS    = 3;

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        int64_t oid = x.m_overload_id;
        const bool has_command = (oid & COMMAND_BIT) != 0;
        const bool has_length  = (oid & LENGTH_BIT)  != 0;
        const bool has_status  = (oid & STATUS_BIT)  != 0;
        int64_t expected_n_args = has_command + has_length + has_status;
        ASRUtils::require_impl((int64_t)x.n_args == expected_n_args,
            "Unexpected number of args for get_command, expected " + std::to_string(expected_n_args) +
            " but found " + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        int idx = 0;
        if (has_command) {
            ASRUtils::require_impl(ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[idx])),
                "command argument must be of character type", x.base.base.loc, diagnostics);
            idx++;
        }
        if (has_length) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[idx])),
                "length argument must be of integer type", x.base.base.loc, diagnostics);
            idx++;
        }
        if (has_status) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[idx])),
                "status argument must be of integer type", x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_GetCommand(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        // Args are expected to be in order. 
        // Encode presence + Push
        int64_t overload_id = 0;
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, MAX_ARGS);
        if (args[0]) {overload_id |= COMMAND_BIT; m_args.push_back(al, args[0]);}
        if (args[1]) {overload_id |= LENGTH_BIT ; m_args.push_back(al, args[1]);}
        if (args[2]) {overload_id |= STATUS_BIT ; m_args.push_back(al, args[2]);}

        return ASR::make_IntrinsicImpureSubroutine_t(
            al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::GetCommand),
            m_args.p, m_args.n, overload_id
        );
    }

    static inline ASR::stmt_t* instantiate_GetCommand(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id) {

        std::string c_func_name_1 = "_lfortran_get_command_command";
        std::string c_func_name_2 = "_lfortran_get_command_length";
        std::string c_func_name_3 = "_lfortran_get_command_status";

        std::string new_name = "_lcompilers_get_command_";
        declare_basic_variables(new_name);
        Vec<ASR::expr_t*> call_args; call_args.reserve(al, 0);
        /*
            interface
                function _lfortran_get_command_length() result(ret) bind(c)
                    integer :: ret
                end function

                subroutine lfortran_get_command_command(receiver) bind(c)
                    character(len=1, kind=c_char), intent(out) :: receiver(*)
                end subroutine lfortran_get_command_command
            end interface

            integer :: length_to_allocate
            length_to_allocate = _lfortran_get_command_length()

            character(:), allocatable :: string_holder
            allocate(character(len=length_to_allocate) :: string_holder)
            call lfortran_get_command_command(string_holder)

            character(len=*), intent(inout) :: command
            command = string_holder
            deallocate(string_holder)

            status = _lfortran_get_command_status(len(command), length_to_allocate)

        */
        const int64_t ZERO = 0;
        const bool has_command = (overload_id & COMMAND_BIT) != ZERO;
        const bool has_length  = (overload_id & LENGTH_BIT)  != ZERO;
        const bool has_status  = (overload_id & STATUS_BIT)  != ZERO;

        int arg_idx = 0; // Tracks index (min = 0, max = 2)

        ASR::expr_t* length_to_allocate = nullptr;
        // Create _lfortran_get_command_length interface + call it (required by command, length and status)
        if (has_command || has_length || has_status) {
            ASR::symbol_t *get_length = b.create_c_func_subroutines(c_func_name_2, fn_symtab, 0, int32);
            fn_symtab->add_symbol(c_func_name_2, get_length);
            dep.push_back(al, s2c(al, c_func_name_2));
            length_to_allocate = declare("length_to_allocate", int32, Local);
            body.push_back(al, b.Assignment(length_to_allocate, b.Call(get_length, call_args, int32)));
        }

        if (has_command) {
            /* Create interface to _lfortran_get_command_command + call it */
            ASR::ttype_t* array_type = b.UnboundedArray(b.String(b.i64(1), ASR::ExpressionLength, ASR::CChar), 1);
            Vec<ASR::ttype_t*> parameter_types; parameter_types.reserve(al, 1);
            parameter_types.push_back(al, array_type);
            ASR::symbol_t *get_cmd = b.create_c_subroutine_interface(c_func_name_1, fn_symtab, parameter_types, {"receiver"});
            fn_symtab->add_symbol(c_func_name_1, get_cmd);
            dep.push_back(al, s2c(al, c_func_name_1));
            /*Allocate string with the length returned by _lfortran_get_command_length */
            ASR::expr_t* string_holder = declare("string_holder",
                b.allocatable(b.String(nullptr, ASR::DeferredLength, ASR::DescriptorString)), Local);
            body.push_back(al, b.Allocate(string_holder, nullptr, 0, length_to_allocate));

            Vec<ASR::call_arg_t> cmd_call_args; cmd_call_args.reserve(al, 1);
            cmd_call_args.push_back(al, ASR::call_arg_t{loc,
                ASRUtils::create_string_physical_cast(al, string_holder, ASR::CChar)});
            body.push_back(al, b.SubroutineCall(get_cmd, cmd_call_args));
            /*Create an argument `command` + assign the allocated string to it */
            fill_func_arg_sub("command", arg_types[arg_idx], Out);
            body.push_back(al, b.Assignment(args[arg_idx], string_holder));
            body.push_back(al, b.Deallocate(string_holder));
            ++arg_idx;
        }

        if (has_length) {
            fill_func_arg_sub("length", arg_types[arg_idx], Out);
            body.push_back(al, b.Assignment(args[arg_idx], length_to_allocate));
            ++arg_idx;
        }

        if (has_status) {
            fill_func_arg_sub("status", arg_types[arg_idx], Out);
            ASR::symbol_t *get_status = b.create_c_func_subroutines(c_func_name_3, fn_symtab, 2, int32);
            fn_symtab->add_symbol(c_func_name_3, get_status);
            dep.push_back(al, s2c(al, c_func_name_3));
            // status is -1 if `command` is too short to hold the command, 0 otherwise
            Vec<ASR::expr_t*> status_args; status_args.reserve(al, 2);
            status_args.push_back(al, has_command ? b.StringLen(args[0]) : length_to_allocate);
            status_args.push_back(al, length_to_allocate);
            ASR::expr_t* status = b.Call(get_status, status_args, int32);
            if (ASRUtils::extract_kind_from_ttype_t(arg_types[arg_idx]) != 4) {
                status = b.i2i_t(status, arg_types[arg_idx]);
            }
            body.push_back(al, b.Assignment(args[arg_idx], status));
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        LCOMPILERS_ASSERT(arg_idx <= MAX_ARGS - 1)
        return b.SubroutineCall(new_symbol, new_args);
    }

} // namespace GetCommand

namespace GetCommandArgument {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        if (x.n_args > 0) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0])), "First argument must be of integer type", x.base.base.loc, diagnostics);
        } 
        if (x.n_args > 1) {
            ASRUtils::require_impl(ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[1])), "Second argument must be of character type", x.base.base.loc, diagnostics);
        }
        if (x.n_args > 2) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[2])), "Third argument must be of integer type", x.base.base.loc, diagnostics);
        } 
        if (x.n_args == 4) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[3])), "Fourth argument must be of integer type", x.base.base.loc, diagnostics);
        } else {
            ASRUtils::require_impl(false, "Unexpected number of args, get_command_argument takes atmost 4 arguments, found " + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_GetCommandArgument(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, args.size());
        ASRBuilder b(al, loc);
        int64_t overload_id = 0;
        if (args[1]) overload_id |= 1 << 0; // VALUE
        if (args[2]) overload_id |= 1 << 1; // LENGTH
        if (args[3]) overload_id |= 1 << 2; // STATUS
        m_args.push_back(al, args[0]);
        for (int i = 1; i < int(args.size()); i++) {
            if(args[i]) m_args.push_back(al, args[i]);
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::GetCommandArgument), m_args.p, m_args.n, overload_id);
    }

    static inline ASR::stmt_t* instantiate_GetCommandArgument(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id) {
        
        std::string c_func_name_1 = "_lfortran_get_command_argument_value";
        std::string c_func_name_2 = "_lfortran_get_command_argument_length";
        std::string c_func_name_3 = "_lfortran_get_command_argument_status";

        std::string new_name = "_lcompilers_get_command_argument_";
        declare_basic_variables(new_name);
        fill_func_arg_sub("number", arg_types[0], In);
        constexpr int VALUE_BIT  = 1 << 0;
        constexpr int LENGTH_BIT = 1 << 1;
        constexpr int STATUS_BIT = 1 << 2;
        int optional_arg_index = 1;
        ASR::expr_t* length_to_allocate = declare("length_to_allocate", int32, Local);
        body.push_back(al, b.Assignment(length_to_allocate, b.i32(0)));

        /*
            subroutine _lcompilers_get_command_argument_(number, value)
                integer(4), intent(in) :: number
                character(*), intent(inout) :: value

                character(:), allocatable :: command_argument_holder
                integer :: length_to_allocate
                interface
                    subroutine _lfortran_get_command_argument_value(n, receiver) bind(c)
                        integer(4), intent(in), value :: n
                        character(1, c_char) :: receiver(*)
                    end subroutine
                
                    integer(4) function _lfortran_get_command_argument_length(x_0) bind(c)
                        integer(4), intent(inout), value :: x_0
                    end function _lfortran_get_command_argument_length
                end interface
                length_to_allocate = _lfortran_get_command_argument_length(number)
                allocate(character(len=length_to_allocate) :: command_argument_holder)
                call _lfortran_get_command_argument_value(number, command_argument_holder)
                value = command_argument_holder
            end subroutine
        */

        ASR::expr_t* number_i32 = CastingUtil::perform_casting(args[0], int32, al, loc);

            // Declare `_lfortran_get_command_argument_length` interface
        ASR::symbol_t *_lfortran_get_command_argument_length_interface = 
        b.create_c_func_subroutines(c_func_name_2, fn_symtab, 1, int32);
        fn_symtab->add_symbol(c_func_name_2, _lfortran_get_command_argument_length_interface);
        dep.push_back(al, s2c(al, c_func_name_2));
        Vec<ASR::expr_t*> call_args; call_args.reserve(al, 1);
        call_args.push_back(al, number_i32);
        body.push_back(al, b.Assignment(length_to_allocate,
            b.Call(_lfortran_get_command_argument_length_interface, call_args, int32)));
            
        if (overload_id & VALUE_BIT) {
            ASR::ttype_t* value_type = arg_types[optional_arg_index];
            if (!ASRUtils::is_allocatable(value_type)) {
                value_type = b.String(nullptr, ASR::AssumedLength);
            }
            fill_func_arg_sub("value", value_type, Out);
            ASR::expr_t* command_argument_holder = 
                declare("command_argument_holder", b.allocatable(b.String(nullptr, ASR::DeferredLength)), Local);
            body.push_back(al, b.Allocate(command_argument_holder, nullptr, 0, length_to_allocate));
            {
                Vec<ASR::ttype_t*> parameter_types; parameter_types.reserve(al, 1);
                parameter_types.push_back(al, int32);
                parameter_types.push_back(al, b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1));
                std::vector<std::string> parameter_names = {"n", "receiver"};
                std::vector<bool> is_parameter_value = {true, false};
                ASR::symbol_t* _lfortran_get_command_argument_value = 
                    b.create_c_subroutine_interface(
                        c_func_name_1, fn_symtab,
                        parameter_types, parameter_names, is_parameter_value);
                fn_symtab->add_symbol(c_func_name_1, _lfortran_get_command_argument_value);
                dep.push_back(al, s2c(al, c_func_name_1));
                Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 1);
                call_args.push_back(al, {loc, number_i32});
                call_args.push_back(al, {loc, ASRUtils::create_string_physical_cast(al, command_argument_holder,
                        get_string_type(parameter_types[1])->m_physical_type)});
                body.push_back(al, b.SubroutineCall(_lfortran_get_command_argument_value, call_args));
            }
            // assign `command_argument_holder` into `value`
            body.push_back(al, b.Assignment(args[optional_arg_index], command_argument_holder));
            optional_arg_index++;
        }
        if (overload_id & LENGTH_BIT) {
            fill_func_arg_sub("length", arg_types[optional_arg_index], Out);
            body.push_back(al, b.Assignment(args[optional_arg_index],
                CastingUtil::perform_casting(b.Var(fn_symtab->resolve_symbol("length_to_allocate")),
                    arg_types[optional_arg_index], al, loc)));
            optional_arg_index++;
        }
        if (overload_id & STATUS_BIT) {
            fill_func_arg_sub("status", arg_types[optional_arg_index], Out);
            {
                ASR::symbol_t* _lfortran_get_command_argument_status = 
                    b.create_c_func_subroutines( c_func_name_3, fn_symtab, 3, int32);
                fn_symtab->add_symbol(c_func_name_3, _lfortran_get_command_argument_status);
                dep.push_back(al, s2c(al, c_func_name_3));
                ASR::expr_t* stat = declare("stat", int32, Local);
                Vec<ASR::expr_t*> call_args; call_args.reserve(al, 1);
                call_args.push_back(al, number_i32);
                if (overload_id & VALUE_BIT) call_args.push_back(al, CastingUtil::perform_casting(b.StringLen(args[1]), int32, al, loc));
                else call_args.push_back(al, length_to_allocate);
                call_args.push_back(al, length_to_allocate);
                body.push_back(al, b.Assignment(stat, b.Call(_lfortran_get_command_argument_status, call_args, int32)));
            }
            body.push_back(al, b.Assignment(args[optional_arg_index],
                CastingUtil::perform_casting(b.Var(fn_symtab->resolve_symbol("stat")),
                    arg_types[optional_arg_index], al, loc)));
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }
    
} // namespace GetCommandArgument

namespace SystemClock {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        if (x.n_args > 0) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0])), "`count` argument must be of integer type", x.base.base.loc, diagnostics);
        }
        if (x.n_args > 1) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[1])) || ASRUtils::is_real(*ASRUtils::expr_type(x.m_args[1])), "`count_rate` argument must be of integer or real type", x.base.base.loc, diagnostics);
        }
        if (x.n_args > 2) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[2])), "`count_max` argument must be of integer type", x.base.base.loc, diagnostics);
        } 
        if (x.n_args > 3) {
            ASRUtils::require_impl(false, "Unexpected number of args, system_clock takes atmost 3 arguments, found " + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_SystemClock(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        int64_t count_id = 0, count_rate_id = 1, count_max_id = 2, count_count_rate_id = 3, count_count_max_id = 4, count_rate_count_max_id = 5, count_count_rate_count_max_id = 6;
        int64_t overload_id = -1;
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, args.size());
        ASRBuilder b(al, loc);
        if(args[0]) overload_id = count_id;
        if(args[1]) overload_id = count_rate_id;
        if(args[2]) overload_id = count_max_id;
        if(args[0] && args[1]) overload_id = count_count_rate_id;
        if(args[0] && args[2]) overload_id = count_count_max_id;
        if(args[1] && args[2]) overload_id = count_rate_count_max_id;
        if(args[0] && args[1] && args[2]) overload_id = count_count_rate_count_max_id;
        for (int i = 0; i < int(args.size()); i++) {
            if(args[i]) m_args.push_back(al, args[i]);
            else m_args.push_back(al, b.i32(1));
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::SystemClock), m_args.p, m_args.n, overload_id);
    }

    static inline bool has_count(int64_t overload_id) {
        return overload_id == 0 || overload_id == 3 || overload_id == 4 || overload_id == 6;
    }

    static inline bool has_count_rate(int64_t overload_id) {
        return overload_id == 1 || overload_id == 3 || overload_id == 5 || overload_id == 6;
    }

    static inline bool has_count_max(int64_t overload_id) {
        return overload_id == 2 || overload_id == 4 || overload_id == 5 || overload_id == 6;
    }

    /*
        All values of one call describe the same clock. Its integer kind is the
        smallest kind of the present integer arguments, so that
        0 <= COUNT <= COUNT_MAX holds in every argument's kind. A real
        COUNT_RATE selects the clock only when it is the sole argument.
        Only 32-bit and 64-bit clocks exist, so if an integer argument has a
        kind smaller than default integer, the processor-dependent choice is
        that no clock is available for the call; 0 is returned in that case.
    */
    static inline int clock_kind(Vec<ASR::ttype_t*>& arg_types, int64_t overload_id) {
        int kind = 0;
        auto use_integer_kind = [&](ASR::ttype_t* type) {
            if (ASRUtils::is_integer(*type)) {
                int k = ASRUtils::extract_kind_from_ttype_t(type);
                if (kind == 0 || k < kind) kind = k;
            }
        };
        if (has_count(overload_id)) use_integer_kind(arg_types[0]);
        if (has_count_rate(overload_id)) use_integer_kind(arg_types[1]);
        if (has_count_max(overload_id)) use_integer_kind(arg_types[2]);
        if (kind == 0) {
            kind = ASRUtils::extract_kind_from_ttype_t(arg_types[1]);
        }
        if (kind < 4) return 0;
        return kind >= 8 ? 8 : 4;
    }

    static inline ASR::stmt_t* instantiate_SystemClock(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id) {

        std::string new_name = "_lcompilers_system_clock_";
        declare_basic_variables(new_name);
        int kind = clock_kind(arg_types, overload_id);
        bool no_clock = kind == 0;
        ASR::ttype_t* clock_type = kind == 8 ? int64 : int32;
        std::string prefix = kind == 8 ? "_lfortran_i64" : "_lfortran_i32";
        // Runtime helpers are declared with their C return types.
        auto clock_value = [&](const std::string& c_func_name, ASR::ttype_t* type) {
            ASR::symbol_t* s = b.create_c_func_subroutines(c_func_name, fn_symtab, 0, type);
            fn_symtab->add_symbol(c_func_name, s);
            dep.push_back(al, s2c(al, c_func_name));
            Vec<ASR::expr_t*> call_args; call_args.reserve(al, 0);
            return b.Call(s, call_args, type);
        };
        auto convert = [&](ASR::expr_t* x, ASR::ttype_t* type) {
            ASR::ttype_t* x_type = ASRUtils::expr_type(x);
            if (x_type->type == type->type && ASRUtils::extract_kind_from_ttype_t(x_type)
                    == ASRUtils::extract_kind_from_ttype_t(type)) {
                return x;
            }
            return b.t2t(x, x_type, type);
        };
        if (has_count(overload_id)) {
            fill_func_arg_sub("count", arg_types[0], Out);
            ASR::ttype_t* count_type = ASRUtils::extract_type(arg_types[0]);
            int count_kind = ASRUtils::extract_kind_from_ttype_t(count_type);
            // Without a clock, COUNT is -HUGE(COUNT) in COUNT's kind.
            int64_t count_huge = static_cast<int64_t>(
                (uint64_t(1) << (8 * count_kind - 1)) - 1);
            if (no_clock) {
                body.push_back(al, b.Assignment(args[0], b.i_t(-count_huge, count_type)));
            } else if (count_kind == kind) {
                body.push_back(al, b.Assignment(args[0],
                    clock_value(prefix + "sys_clock_count", clock_type)));
            } else {
                // A negative count means no clock.
                ASR::expr_t* count = clock_value(prefix + "sys_clock_count", clock_type);
                ASR::expr_t* clock_count = declare("clock_count", clock_type, Local);
                body.push_back(al, b.Assignment(clock_count, count));
                body.push_back(al, b.If(b.Lt(clock_count, b.i_t(0, clock_type)), {
                        b.Assignment(args[0], b.i_t(-count_huge, count_type))
                    }, {
                        b.Assignment(args[0], convert(clock_count, count_type))
                    }));
            }
        } else {
            fill_func_arg_sub("count", int32, In);
        }
        if (has_count_rate(overload_id)) {
            fill_func_arg_sub("count_rate", arg_types[1], Out);
            ASR::ttype_t* rate_type = ASRUtils::extract_type(arg_types[1]);
            ASR::expr_t* rate = nullptr;
            if (no_clock) {
                rate = b.constant_t(0, rate_type);
            } else if (ASRUtils::is_real(*rate_type)) {
                rate = kind == 8
                    ? clock_value("_lfortran_i64r64sys_clock_count_rate", real64)
                    : clock_value("_lfortran_i32r32sys_clock_count_rate", real32);
            } else {
                rate = clock_value(prefix + "sys_clock_count_rate", clock_type);
            }
            body.push_back(al, b.Assignment(args[1], convert(rate, rate_type)));
        } else {
            fill_func_arg_sub("count_rate", int32, In);
        }
        if (has_count_max(overload_id)) {
            fill_func_arg_sub("count_max", arg_types[2], Out);
            ASR::ttype_t* max_type = ASRUtils::extract_type(arg_types[2]);
            ASR::expr_t* count_max = no_clock ? b.i_t(0, max_type)
                : clock_value(prefix + "sys_clock_count_max", clock_type);
            body.push_back(al, b.Assignment(args[2], convert(count_max, max_type)));
        } else {
            fill_func_arg_sub("count_max", int32, In);
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }
    
} // namespace SystemClock

namespace DateAndTime {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        if (x.n_args > 0) {
            ASRUtils::require_impl(ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[0])), "`date` argument must be of character type", x.base.base.loc, diagnostics);
        }
        if (x.n_args > 1) {
            ASRUtils::require_impl(ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[1])), "`time` argument must be of character or real type", x.base.base.loc, diagnostics);
        }
        if (x.n_args > 2) {
            ASRUtils::require_impl(ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[2])), "`zone` argument must be of character type", x.base.base.loc, diagnostics);
        } 
        if (x.n_args > 3) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[3])), "`values` argument must be of integer array type", x.base.base.loc, diagnostics);
        } 
        if (x.n_args > 4) {
            ASRUtils::require_impl(false, "Unexpected number of args, date_and_time takes atmost 4 arguments, found " + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_DateAndTime(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, args.size());
        ASRBuilder b(al, loc);
        for (int i = 0; i < int(args.size()); i++) {
            if(args[i]) {
                m_args.push_back(al, args[i]);
            } else {
                m_args.push_back(al, b.f32(1));
            }
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::DateAndTime), m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_DateAndTime(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {

        std::string c_func_name_1 = "_lfortran_date";
        std::string c_func_name_2 = "_lfortran_time";
        std::string c_func_name_3 = "_lfortran_zone";
        std::string c_func_name_4 = "_lfortran_values";
        std::string new_name = "_lcompilers_date_and_time_";
        declare_basic_variables(new_name);
        Vec<ASR::expr_t*> call_args; call_args.reserve(al, 0);

        if (!is_real(*arg_types[0])) {
            /*
                interface 
                    subroutine _lfortran_date(string_receiver) bind(c)
                        character(len=1, c_char) :: string_receiver(*)
                    end subroutine
                end interface
                character(*) :: date
                character(32) :: date_string_holder
                call _lfortran_date(date_string_holder)
                ! CCYYMMDD is 8 characters. The C buffer is NUL-terminated,
                ! so assign that value and let this assignment blank-pad.
                date = date_string_holder(1:8)
            */

            // Create `_lfortran_date` interface
            Vec<ASR::ttype_t*> parameter_types; parameter_types.reserve(al, 1);
            parameter_types.push_back(al, b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1));
            
            ASR::symbol_t *_lfortran_date = b.create_c_subroutine_interface(c_func_name_1, fn_symtab, parameter_types, {"string_receiver"});
            fn_symtab->add_symbol(c_func_name_1, _lfortran_date);
            dep.push_back(al, s2c(al, c_func_name_1));

            // Create a `date_string_holder` variable + call subroutine `_lfortran_date` 
            ASR::expr_t* date_string_holder = declare("date_string_holder", b.String(b.i32(32), ASR::ExpressionLength, ASR::DescriptorString), Local);
            Vec<ASR::call_arg_t> call_to_lfortran_date; call_to_lfortran_date.reserve(al, 1);
            call_to_lfortran_date.push_back(al, {loc, ASRUtils::create_string_physical_cast(al, date_string_holder, ASR::CChar)});
            body.push_back(al, b.SubroutineCall(_lfortran_date, call_to_lfortran_date));

            // Declare func_arg `date` + assign the 8-character value.
            fill_func_arg_sub("date", arg_types[0], Out);
            body.push_back(al, b.Assignment(args[0],
                b.StringSection(date_string_holder, b.i32(1), b.i32(8))));

        } else {
            fill_func_arg_sub("date", real32, In);
        }
        if (!is_real(*arg_types[1])) {
            /*
                interface 
                    subroutine _lfortran_time(string_receiver) bind(c)
                        character(len=1, c_char) :: string_receiver(*)
                    end subroutine
                end interface
                character(*) :: time
                character(13) :: time_string_holder
                call _lfortran_time(time_string_holder)
                ! hhmmss.sss is 10 characters. The C buffer is NUL-terminated,
                ! so assign that value and let this assignment blank-pad.
                time = time_string_holder(1:10)
            */

            // Create `_lfortran_time` interface
            Vec<ASR::ttype_t*> parameter_types; parameter_types.reserve(al, 1);
            parameter_types.push_back(al, b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1));
            
            ASR::symbol_t *_lfortran_time = b.create_c_subroutine_interface(c_func_name_2, fn_symtab, parameter_types, {"string_receiver"});
            fn_symtab->add_symbol(c_func_name_2, _lfortran_time);
            dep.push_back(al, s2c(al, c_func_name_2));

            // Create a `time_string_holder` variable + call subroutine `_lfortran_time` 
            ASR::expr_t* time_string_holder = declare("time_string_holder", b.String(b.i32(13), ASR::ExpressionLength, ASR::DescriptorString), Local);
            Vec<ASR::call_arg_t> call_to_lfortran_time; call_to_lfortran_time.reserve(al, 1);
            call_to_lfortran_time.push_back(al, {loc, ASRUtils::create_string_physical_cast(al, time_string_holder, ASR::CChar)});
            body.push_back(al, b.SubroutineCall(_lfortran_time, call_to_lfortran_time));

            // Declare func_arg `time` + assign the 10-character value.
            fill_func_arg_sub("time", arg_types[1], Out);
            body.push_back(al, b.Assignment(args[1],
                b.StringSection(time_string_holder, b.i32(1), b.i32(10))));
        }  else {
            fill_func_arg_sub("time", real32, In);
        }
        if (!is_real(*arg_types[2])) {
            /*
                interface 
                    subroutine _lfortran_zone(string_receiver) bind(c)
                        character(len=1, c_char) :: string_receiver(*)
                    end subroutine
                end interface
                character(*), intent(inout) :: zone
                character(12) :: zone_string_holder
                call _lfortran_zone(zone_string_holder)
                ! Shhmm is 5 characters. The C buffer is NUL-terminated,
                ! so assign that value and let this assignment blank-pad.
                zone = zone_string_holder(1:5)
            */

            // Create `_lfortran_zone` interface
            Vec<ASR::ttype_t*> parameter_types; parameter_types.reserve(al, 1);
            parameter_types.push_back(al, b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1));
            
            ASR::symbol_t *_lfortran_zone = b.create_c_subroutine_interface(c_func_name_3, fn_symtab, parameter_types, {"string_receiver"});
            fn_symtab->add_symbol(c_func_name_3, _lfortran_zone);
            dep.push_back(al, s2c(al, c_func_name_1));

            // Create a `zone_string_holder` variable + call subroutine `_lfortran_zone` 
            ASR::expr_t* zone_string_holder = declare("zone_string_holder", b.String(b.i32(12), ASR::ExpressionLength, ASR::DescriptorString), Local);
            Vec<ASR::call_arg_t> call_to_lfortran_zone; call_to_lfortran_zone.reserve(al, 1);
            call_to_lfortran_zone.push_back(al, {loc, ASRUtils::create_string_physical_cast(al, zone_string_holder, ASR::CChar)});
            body.push_back(al, b.SubroutineCall(_lfortran_zone, call_to_lfortran_zone));

            // Declare func_arg `zone` + assign the 5-character value.
            fill_func_arg_sub("zone", arg_types[2], Out);
            body.push_back(al, b.Assignment(args[2],
                b.StringSection(zone_string_holder, b.i32(1), b.i32(5))));
        } else {
            fill_func_arg_sub("zone", real32, In);
        }
        if (!is_real(*arg_types[3])) {
            ASR::ttype_t* values_type = elementwise_array_dummy_type(al, loc, arg_types[3]);
            fill_func_arg_sub("values", values_type, Out);
            std::vector<LCompilers::ASR::expr_t *> vals;
            ASR::symbol_t *s_4 = b.create_c_func_subroutines(c_func_name_4, fn_symtab, 1, int32);
            fn_symtab->add_symbol(c_func_name_4, s_4);
            dep.push_back(al, s2c(al, c_func_name_4));
            ASR::ttype_t* element_type = ASRUtils::type_get_past_array(extract_type(arg_types[3]));
            for (int i = 0; i < 8; i++) {
                Vec<ASR::expr_t*> call_args2; call_args2.reserve(al, 1);
                call_args2.push_back(al, b.i32(i+1));
                auto xx = declare("i_" + std::to_string(i), int32, Local);
                body.push_back(al, b.Assignment(xx, b.Call(s_4, call_args2, int32)));
                ASR::expr_t* xx_casted = xx;
                if (!ASRUtils::check_equal_type(ASRUtils::expr_type(xx), element_type, nullptr, nullptr, false)) {
                    xx_casted = ASRUtils::EXPR(ASR::make_Cast_t(al, loc, xx, ASR::cast_kindType::IntegerToInteger, element_type, nullptr, nullptr));
                }
                vals.push_back(xx_casted);
            }
            // `values` can be larger than 8, the values are stored into its
            // first elements
            for (size_t i = 0; i < vals.size(); i++) {
                std::vector<ASR::expr_t*> idx = {b.i32(i + 1)};
                body.push_back(al, b.Assignment(b.ArrayItem_01(args[3], idx), vals[i]));
            }
        } else {
            fill_func_arg_sub("values", real32, In);
        }
        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }
    
} // namespace DateAndTime

namespace GetEnvironmentVariable {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        if (x.n_args == 1) {
            ASRUtils::require_impl(ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[0])), "First argument must be of character type", x.base.base.loc, diagnostics);
        } else if (x.n_args == 2) {
            ASRUtils::require_impl(ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[0])) && ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[1])), "First two arguments of `get_environment_variable` must be of character type", x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_GetEnvironmentVariable(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        // Encode which optional parameters are present in overload_id
        // Bit 0: value present, Bit 1: length present, Bit 2: status present, Bit 3: trim_name present
        int64_t overload_id = 0;
        if (args.size() > 1 && args[1]) overload_id |= (1 << 0); // value
        if (args.size() > 2 && args[2]) overload_id |= (1 << 1); // length
        if (args.size() > 3 && args[3]) overload_id |= (1 << 2); // status
        if (args.size() > 4 && args[4]) overload_id |= (1 << 3); // trim_name

        Vec<ASR::expr_t*> m_args; m_args.reserve(al, args.size());
        m_args.push_back(al, args[0]);
        for (int i = 1; i < int(args.size()); i++) {
            if(args[i]) m_args.push_back(al, args[i]);
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::GetEnvironmentVariable), m_args.p, m_args.n, overload_id);
    }

    static inline ASR::asr_t* create_GetEnv(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (args.size() != 2 || !Chdir::scalar_default_character(args[0])) {
            append_error(diag, "getenv name must be a scalar default-kind character",
                (args.size() > 0 && args[0]) ? args[0]->base.loc : loc);
            return nullptr;
        }
        if (!args[1] || !GetCwd::valid_output(args[1])) {
            append_error(diag, "getenv value must be a scalar default-kind character output variable",
                args[1] ? args[1]->base.loc : loc);
            return nullptr;
        }
        return create_GetEnvironmentVariable(al, loc, args, diag);
    }

    static inline ASR::stmt_t* instantiate_GetEnvironmentVariable(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id) {

        // Decode which optional parameters are present from overload_id
        // Bit 0: value, Bit 1: length, Bit 2: status, Bit 3: trim_name
        bool has_value = (overload_id & (1 << 0)) != 0;
        bool has_length = (overload_id & (1 << 1)) != 0;
        bool has_status = (overload_id & (1 << 2)) != 0;
        bool has_trim_name = (overload_id & (1 << 3)) != 0;

        std::string c_func_name = "_lfortran_get_environment_variable";
        std::string new_name = "_lcompilers_get_environment_variable_";
        declare_basic_variables(new_name);

        auto get_assumed_len_string = [&](ASR::ttype_t* type) -> ASR::ttype_t* {
            if (ASR::is_a<ASR::String_t>(*type)) {
                ASR::String_t* str_t = ASR::down_cast<ASR::String_t>(type);
                if (str_t->m_len) {
                    return ASRUtils::TYPE(ASR::make_String_t(
                        al, str_t->base.base.loc, str_t->m_kind, nullptr,
                        ASR::string_length_kindType::AssumedLength,
                        str_t->m_physical_type));
                }
            }
            return type;
        };

        fill_func_arg_sub("name", get_assumed_len_string(arg_types[0]), In);
        // Trailing blanks in `name` are insignificant unless `trim_name` is .false.
        ASR::expr_t* trim_name = has_trim_name ? declare("trim_name", arg_types[arg_types.size() - 1], In) : nullptr;
        ASR::expr_t* name_len = declare("name_len", int32, Local);
        ASR::stmt_t* set_trimmed_name_len = b.Assignment(name_len, StringLenTrim::StringLenTrim(b, args[0], int32, scope));
        if (trim_name) {
            body.push_back(al, b.If(trim_name, {set_trimmed_name_len},
                {b.Assignment(name_len, b.StringLen(args[0]))}));
        } else {
            body.push_back(al, set_trimmed_name_len);
        }
        if ( arg_types.size() >= 2 && ASRUtils::is_character(*arg_types[1]) ) {// this is the case where args[1] is `value`
            /*
            interface 
                subroutine _lfortran_get_environment_variable(name, name_len, string_receiver) bind(c)
                    character(len=1, c_char) :: name(*)
                    integer :: name_len
                    character(len=1, c_char) :: string_receiver(*)
                end subroutine

                integer function _lfortran_get_length_of_environment_variable(name, name_len) bind(c)
                    character(len=1, c_char) :: name(*)
                    integer :: name_len
                end function 
            end interface

            integer :: length_to_allocate
            length_to_allocate =  _lfortran_get_length_of_environment_variable(name, len(name))

            character(:), allocatable :: envVar_string_holder
            allocate(character(length_to_allocate) :: envVar_string_holder)

            call _lfortran_get_environment_variable(name, len(name), envVar_string_holder)
            value = envVar_string_holder

            deallocate(envVar_string_holder)
            */
           
           // Declare interface `_lfortran_get_environment_variable`
            Vec<ASR::ttype_t*> parameter_types; parameter_types.reserve(al, 1);
            parameter_types.push_back(al, b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1));
            parameter_types.push_back(al, int32);
            parameter_types.push_back(al, b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1));
            ASR::symbol_t* _lfortran_get_environment_variable = 
                                                        b.create_c_subroutine_interface(
                                                            c_func_name,
                                                            fn_symtab,
                                                            parameter_types,
                                                            {"name", "name_len", "string_receiver"},
                                                            {false , true      , false            });
            fn_symtab->add_symbol(c_func_name, _lfortran_get_environment_variable);
            dep.push_back(al, s2c(al, c_func_name));

            // Declare interface `_lfortran_get_length_of_environment_variable`
            std::string c_func_name = "_lfortran_get_length_of_environment_variable";
            ASR::symbol_t *_lfortran_get_length_of_environment_variable = b.create_c_func_subroutines_with_return_type(
                c_func_name, fn_symtab, 2,
                {   b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1),
                    int32},
                int32);
            fn_symtab->add_symbol(c_func_name, _lfortran_get_length_of_environment_variable);
            dep.push_back(al, s2c(al, c_func_name));

            // `length_to_allocate = _lfortran_get_length_of_environment_variable(name, len(name))`
            ASR::expr_t* length_to_allocate = declare("length_to_allocate", int32, Local);
            Vec<ASR::expr_t*> call_args; call_args.reserve(al, 1);
            call_args.push_back(al, ASRUtils::create_string_physical_cast(al, args[0], ASR::CChar));
            call_args.push_back(al, name_len);
            body.push_back(al, b.Assignment(length_to_allocate, b.Call(_lfortran_get_length_of_environment_variable, call_args, int32)));

            // Declare allocatable string_holder + allocate
            ASR::expr_t* envVar_string_holder = declare("envVar_string_holder", b.allocatable(b.String(nullptr, ASR::DeferredLength, ASR::DescriptorString)), Local);
            body.push_back(al, b.Allocate(envVar_string_holder, nullptr, 0, length_to_allocate));

            // Call `_lfortran_get_environment_variable`
            Vec<ASR::call_arg_t> call_to_lfortran_get_environment_variable; call_to_lfortran_get_environment_variable.reserve(al, 2);
            call_to_lfortran_get_environment_variable.push_back(al, {loc, ASRUtils::create_string_physical_cast(al, args[0], ASR::CChar)});
            call_to_lfortran_get_environment_variable.push_back(al, {loc, name_len});
            call_to_lfortran_get_environment_variable.push_back(al, {loc, ASRUtils::create_string_physical_cast(al, envVar_string_holder, ASR::CChar)});
            body.push_back(al, b.SubroutineCall(_lfortran_get_environment_variable, call_to_lfortran_get_environment_variable));

            // Declare `value` +  Assign `envVar_string_holder` into func arg `value`
            fill_func_arg_sub("value", get_assumed_len_string(arg_types[1]), Out);
            body.push_back(al, b.Assignment(args[1], envVar_string_holder));
            // Deallocate `envVar_string_holder`
            body.push_back(al, b.Deallocate(envVar_string_holder));

            // Handle optional parameters based on which ones are present
            int arg_idx = 2; // Start after name and value
            if (has_length) {
                fill_func_arg_sub("length", arg_types[arg_idx], Out);
                body.push_back(al, b.Assignment(args[arg_idx],
                    CastingUtil::perform_casting(length_to_allocate, arg_types[arg_idx], al, loc)));
                arg_idx++;
            }
            if (has_status) {
                fill_func_arg_sub("status", arg_types[arg_idx], Out);
                std::string status_func_name = "_lfortran_get_environment_variable_status_value";
                ASR::symbol_t *_lfortran_get_environment_variable_status = b.create_c_func_subroutines_with_return_type(
                    status_func_name, fn_symtab, 3,
                    {b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1),
                     int32, int32},
                    int32);
                fn_symtab->add_symbol(status_func_name, _lfortran_get_environment_variable_status);
                dep.push_back(al, s2c(al, status_func_name));
                Vec<ASR::expr_t*> status_call_args; status_call_args.reserve(al, 3);
                status_call_args.push_back(al, ASRUtils::create_string_physical_cast(al, args[0], ASR::CChar));
                status_call_args.push_back(al, name_len);
                status_call_args.push_back(al, CastingUtil::perform_casting(b.StringLen(args[1] /* value */), int32, al, loc));
                body.push_back(al, b.Assignment(args[arg_idx],
                    CastingUtil::perform_casting(b.Call(_lfortran_get_environment_variable_status, status_call_args, int32),
                        arg_types[arg_idx], al, loc)));
                arg_idx++;
            }
            if (has_trim_name) {
                args.push_back(al, trim_name);
            }
        } else if ( !has_value && arg_types.size() >= 2 ) {
            // this is the case where value is not provided
            // args[1] onwards could be: length, status, or trim_name
            int arg_idx = 1;

            if (has_length) {
                c_func_name = "_lfortran_get_length_of_environment_variable";
                fill_func_arg_sub("length", arg_types[arg_idx], Out);
                ASR::symbol_t *s = b.create_c_func_subroutines_with_return_type(c_func_name, fn_symtab, 2,
                    {b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1),
                    int32},
                    int32);
                fn_symtab->add_symbol(c_func_name, s);
                dep.push_back(al, s2c(al, c_func_name));
                Vec<ASR::expr_t*> call_args; call_args.reserve(al, 1);
                call_args.push_back(al,  ASRUtils::create_string_physical_cast(al, args[0], ASR::CChar));
                call_args.push_back(al, name_len);
                body.push_back(al, b.Assignment(args[arg_idx],
                    CastingUtil::perform_casting(b.Call(s, call_args, int32), arg_types[arg_idx], al, loc)));
                arg_idx++;
            }

            if (has_status) {
                fill_func_arg_sub("status", arg_types[arg_idx], Out);
                // Declare interface `_lfortran_get_environment_variable_status`
                std::string status_func_name = "_lfortran_get_environment_variable_status";
                ASR::symbol_t *_lfortran_get_environment_variable_status = b.create_c_func_subroutines_with_return_type(
                    status_func_name, fn_symtab, 2,
                    {b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1),
                     int32},
                    int32);
                fn_symtab->add_symbol(status_func_name, _lfortran_get_environment_variable_status);
                dep.push_back(al, s2c(al, status_func_name));
                // Call the status function and assign result
                Vec<ASR::expr_t*> status_call_args; status_call_args.reserve(al, 2);
                status_call_args.push_back(al, ASRUtils::create_string_physical_cast(al, args[0], ASR::CChar));
                status_call_args.push_back(al, name_len);
                body.push_back(al, b.Assignment(args[arg_idx],
                    CastingUtil::perform_casting(b.Call(_lfortran_get_environment_variable_status, status_call_args, int32),
                        arg_types[arg_idx], al, loc)));
                arg_idx++;
            }

            if (has_trim_name) {
                args.push_back(al, trim_name);
            }
        }
        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }

} // namespace GetEnvironmentVariable

namespace ExecuteCommandLine {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        if (x.n_args == 1) {
            ASRUtils::require_impl(ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[0])), "First argument must be of character type", x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_ExecuteCommandLine(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, args.size());
        ASRBuilder b(al, loc);
        int64_t overload_id = 0;
        if (args[1]) overload_id |= 1 << 0; // WAIT
        if (args[2]) overload_id |= 1 << 1; // EXITSTAT
        if (args[3]) overload_id |= 1 << 2; // CMDSTAT
        if (args[4]) overload_id |= 1 << 3; // CMDMSG
        m_args.push_back(al, args[0]);
        if (args[1]) m_args.push_back(al, args[1]);
        else m_args.push_back(al, b.logical_true()); // default value for WAIT is true
        for (int i = 2; i < int(args.size()); i++) {
            if(args[i]) m_args.push_back(al, args[i]);
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::ExecuteCommandLine), m_args.p, m_args.n, overload_id);
    }

    static inline ASR::stmt_t* instantiate_ExecuteCommandLine(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id) {

        std::string c_func_name = "_lfortran_exec_command";
        std::string new_name = "_lcompilers_execute_command_line_";
        ASR::ttype_t* ret_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        ASR::ttype_t* str_type = ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString));
        declare_basic_variables(new_name);
        fill_func_arg_sub("command", str_type, In);
        ASR::expr_t* exit_status_local = declare("_lcompilers_exit_status", ret_type, Local);
        constexpr int WAIT_BIT     = 1 << 0;
        constexpr int EXITSTAT_BIT = 1 << 1;
        constexpr int CMDSTAT_BIT  = 1 << 2;
        constexpr int CMDMSG_BIT   = 1 << 3;
        int optional_arg_index = 1;
        fill_func_arg_sub("wait", arg_types[optional_arg_index++], In);
        if (overload_id & EXITSTAT_BIT) {
            fill_func_arg_sub("exitstat", arg_types[optional_arg_index++], InOut);
        }
        if (overload_id & CMDSTAT_BIT) {
            fill_func_arg_sub("cmdstat", arg_types[optional_arg_index++], Out);
        }
        if (overload_id & CMDMSG_BIT) {
            fill_func_arg_sub("cmdmsg", arg_types[optional_arg_index], InOut);
        }

        SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
        Vec<ASR::expr_t*> args_1; args_1.reserve(al, 1);

        {
            ASR::expr_t *str_arg = b.Variable(fn_symtab_1, "m",
                b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1),
                ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
            args_1.push_back(al, str_arg);

            ASR::expr_t *len_arg = b.Variable(fn_symtab_1, "n", int64,
                    ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
            args_1.push_back(al, len_arg);
        }

        ASR::expr_t *return_var_1 = b.Variable(fn_symtab_1, c_func_name,
        ret_type, ASRUtils::intent_return_var, nullptr, ASR::abiType::BindC, false);

        SetChar dep_1; dep_1.reserve(al, 1);
        Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 1);
        ASR::symbol_t *s = make_ASR_Function_t(c_func_name, fn_symtab_1, dep_1, args_1,
            body_1, return_var_1, ASR::abiType::BindC, ASR::deftypeType::Interface, s2c(al, c_func_name));
        fn_symtab->add_symbol(c_func_name, s);
        dep.push_back(al, s2c(al, c_func_name));

        Vec<ASR::expr_t*> call_args; call_args.reserve(al, 1);

        // Push the arguments to call_args vector, the string and its length
        {
            call_args.push_back(al, create_string_physical_cast(al, args[0], ASR::CChar));
            call_args.push_back(al, ASRUtils::EXPR(ASR::make_StringLen_t(al, loc,
                args[0], int64, nullptr)));
        }

        optional_arg_index = 2;
        if (overload_id & WAIT_BIT) {
            // TODO: handle this
        }
        body.push_back(al, b.Assignment(exit_status_local, b.Call(s, call_args, ret_type)));
        if (overload_id & EXITSTAT_BIT) {
            body.push_back(al, b.Assignment(args[optional_arg_index], exit_status_local));
            optional_arg_index++;
        }

        std::vector<ASR::stmt_t*> failure_handlers;
        if (overload_id & CMDSTAT_BIT) {
            ASR::expr_t *cmdstat_arg = args[optional_arg_index];
            ASR::ttype_t *cmdstat_type = ASRUtils::expr_type(cmdstat_arg);
            body.push_back(al, b.Assignment(cmdstat_arg, b.i_t(0, cmdstat_type)));
            failure_handlers.push_back(b.Assignment(cmdstat_arg, b.i_t(3, cmdstat_type)));
            optional_arg_index++;
        }
        if (overload_id & CMDMSG_BIT) {
            ASR::expr_t *cmdmsg_arg = args[optional_arg_index];
            failure_handlers.push_back(b.Assignment(cmdmsg_arg,
                b.StringConstant("Invalid command line", character(20))));
            optional_arg_index++;
        }
        if (!failure_handlers.empty()) {
            ASR::expr_t *cmd_not_found = b.Eq(exit_status_local, b.i_t(127, ret_type));
            ASR::expr_t *cmd_not_exec = b.Eq(exit_status_local, b.i_t(126, ret_type));
            ASR::expr_t *system_call_failed = b.Eq(exit_status_local, b.i_t(-1, ret_type));
            ASR::expr_t *system_failed = b.Or(b.Or(cmd_not_found, cmd_not_exec), system_call_failed);
            body.push_back(al, b.If(system_failed, failure_handlers, {}));
        }
        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }

} // namespace ExecuteCommandLine

namespace CpuTime {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        if (x.n_args == 1) {
            ASRUtils::require_impl(ASRUtils::is_real(*ASRUtils::expr_type(x.m_args[0])), "First argument must be of real type", x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_CpuTime(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1); m_args.push_back(al, args[0]);
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::CpuTime), m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_CpuTime(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
                
        std::string c_func_name;
        if (ASRUtils::extract_kind_from_ttype_t(arg_types[0]) == 4) {
            c_func_name = "_lfortran_s_cpu_time";
        } else {
            c_func_name = "_lfortran_d_cpu_time";
        }
        // TIME is neither a pointer nor allocatable, even if the actual argument is.
        ASR::ttype_t* time_type = ASRUtils::type_get_past_allocatable_pointer(arg_types[0]);
        std::string new_name = "_lcompilers_cpu_time_" + type_to_str_python_expr(time_type, new_args[0].m_value);
        declare_basic_variables(new_name);
        fill_func_arg_sub("time", time_type, Out);

        ASR::symbol_t *s = b.create_c_func_subroutines(c_func_name, fn_symtab, 0, time_type);
        fn_symtab->add_symbol(c_func_name, s);
        dep.push_back(al, s2c(al, c_func_name));

        Vec<ASR::expr_t*> call_args; call_args.reserve(al, 0);
        body.push_back(al, b.Assignment(args[0], b.Call(s, call_args, time_type)));
        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }

} // namespace CpuTime

namespace MoveAlloc {

    constexpr int64_t STAT_BIT = 1 << 0;
    constexpr int64_t ERRMSG_BIT = 1 << 1;

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        bool has_stat = (x.m_overload_id & STAT_BIT) != 0;
        bool has_errmsg = (x.m_overload_id & ERRMSG_BIT) != 0;
        size_t expected_args = 2 + (has_stat ? 1 : 0) + (has_errmsg ? 1 : 0);
        if ((x.m_overload_id & ~(STAT_BIT | ERRMSG_BIT)) != 0 || x.n_args != expected_args) {
            ASRUtils::require_impl(false, "MoveAlloc expects 2 to 4 arguments matching its overload_id", x.base.base.loc, diagnostics);
        }
        ASRUtils::require_impl(ASRUtils::is_allocatable(ASRUtils::expr_type(x.m_args[0])), "First argument must be an allocatable type", x.base.base.loc, diagnostics);
        ASRUtils::require_impl(ASRUtils::is_allocatable(ASRUtils::expr_type(x.m_args[1])), "Second argument must be an allocatable type", x.base.base.loc, diagnostics);
        size_t idx = 2;
        if (has_stat) {
            ASR::ttype_t* stat_type = ASRUtils::expr_type(x.m_args[idx]);
            ASRUtils::require_impl(ASRUtils::is_integer(*stat_type) && !ASRUtils::is_array(stat_type) &&
                ASRUtils::extract_kind_from_ttype_t(stat_type) >= 2,
                "`stat` argument of `move_alloc` must be a scalar integer with kind >= 2",
                x.base.base.loc, diagnostics);
            idx++;
        }
        if (has_errmsg) {
            ASR::ttype_t* errmsg_type = ASRUtils::expr_type(x.m_args[idx]);
            ASRUtils::require_impl(ASRUtils::is_character(*errmsg_type) && !ASRUtils::is_array(errmsg_type) &&
                ASRUtils::extract_kind_from_ttype_t(errmsg_type) == 1,
                "`errmsg` argument of `move_alloc` must be a scalar default-kind character",
                x.base.base.loc, diagnostics);
        }
    }

    static inline bool check_arguments(ASR::expr_t* from, ASR::expr_t* to,
            diag::Diagnostics& diag) {
        ASR::expr_t* move_args[2] = {from, to};
        const std::string arg_names[2] = {"from", "to"};
        for (size_t i = 0; i < 2; i++) {
            if (!ASRUtils::is_allocatable(move_args[i])) {
                diag.add(diag::Diagnostic(
                    "`" + arg_names[i] + "` argument of `move_alloc` must be allocatable",
                    diag::Level::Error, diag::Stage::Semantic,
                    {diag::Label("must be allocatable", { move_args[i]->base.loc })}));
                return false;
            }
        }
        ASR::ttype_t* from_type = ASRUtils::expr_type(from);
        ASR::ttype_t* to_type = ASRUtils::expr_type(to);
        auto declared_type_str = [](ASR::expr_t* arg) {
            ASR::ttype_t* type = ASRUtils::extract_type(ASRUtils::expr_type(arg));
            std::string str = ASRUtils::type_to_str_with_kind(type, arg);
            if (ASR::is_a<ASR::String_t>(*type)) {
                str = "character(kind=" + std::to_string(
                    ASRUtils::extract_kind_from_ttype_t(type)) + ")";
            } else if (ASR::is_a<ASR::StructType_t>(*type) &&
                    !ASRUtils::is_unlimited_polymorphic_type(type)) {
                str = (ASRUtils::is_class_type(type) ? "class(" : "type(") + str + ")";
            }
            return str;
        };
        std::string from_type_str = declared_type_str(from);
        std::string to_type_str = declared_type_str(to);
        if (!ASRUtils::is_move_alloc_type_compatible(from, to)) {
            ASR::ttype_t* from_base = ASRUtils::extract_type(from_type);
            ASR::ttype_t* to_base = ASRUtils::extract_type(to_type);
            if (from_base->type == to_base->type &&
                    !ASR::is_a<ASR::StructType_t>(*from_base) &&
                    ASRUtils::extract_kind_from_ttype_t(from_base) !=
                    ASRUtils::extract_kind_from_ttype_t(to_base)) {
                diag.add(diag::Diagnostic(
                    "`to` argument of `move_alloc` must have the same kind as "
                    "`from` argument, but `to` is " + to_type_str +
                    " and `from` is " + from_type_str,
                    diag::Level::Error, diag::Stage::Semantic,
                    {diag::Label("kind differs from " + from_type_str,
                        { to->base.loc })}));
                return false;
            }
            diag.add(diag::Diagnostic(
                "`to` argument of `move_alloc` must be type compatible with "
                "`from` argument, but `to` is " + to_type_str +
                " and `from` is " + from_type_str,
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("not type compatible with " + from_type_str,
                    { to->base.loc })}));
            return false;
        }
        if (ASRUtils::is_class_type(ASRUtils::extract_type(from_type)) &&
                !ASRUtils::is_class_type(ASRUtils::extract_type(to_type))) {
            diag.add(diag::Diagnostic(
                "`to` argument of `move_alloc` must be polymorphic because "
                "`from` argument is polymorphic",
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label(to_type_str + " is not polymorphic",
                    { to->base.loc })}));
            return false;
        }
        size_t from_rank = ASRUtils::extract_n_dims_from_ttype(from_type);
        size_t to_rank = ASRUtils::extract_n_dims_from_ttype(to_type);
        if (from_rank != to_rank) {
            diag.add(diag::Diagnostic(
                "`from` and `to` arguments of `move_alloc` must have the "
                "same rank, but `from` has rank " + std::to_string(from_rank) +
                " and `to` has rank " + std::to_string(to_rank),
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("rank " + std::to_string(to_rank),
                    { to->base.loc })}));
            return false;
        }
        return true;
    }

    static inline ASR::asr_t* create_MoveAlloc(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        if (args.size() < 2 || !args[0]) {
            diag.add(diag::Diagnostic(
                "missing required `from` argument in call to `move_alloc`",
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("", { loc })}));
            return nullptr;
        }
        if (!args[1]) {
            diag.add(diag::Diagnostic(
                "missing required `to` argument in call to `move_alloc`",
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("", { loc })}));
            return nullptr;
        }
        for (size_t i = 0; i < 2; i++) {
            ASR::symbol_t *sym = nullptr;
            ASR::expr_t* expr = args[i];
            
            if (expr->type == ASR::exprType::ArrayPhysicalCast) {
                expr = ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_arg;
            }
            
            if (expr->type == ASR::exprType::Var) {
                sym = ASR::down_cast<ASR::Var_t>(expr)->m_v;
            } else if (expr->type == ASR::exprType::StructInstanceMember) {
                sym = ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_m;
            }

            if (sym && ASRUtils::is_coarray(sym)) {
                diag.add(diag::Diagnostic(
                    "move_alloc is not yet supported for coarrays",
                    diag::Level::Error, diag::Stage::Semantic,
                    {diag::Label("", { loc })}));
                return nullptr;
            }
        }
        if (!check_arguments(args[0], args[1], diag)) {
            return nullptr;
        }
        int64_t overload_id = 0;
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 4);
        m_args.push_back(al, args[0]);
        m_args.push_back(al, args[1]);
        if (args.size() > 2 && args[2]) {
            ASR::expr_t* stat_arg = args[2];
            ASR::ttype_t* stat_type = ASRUtils::expr_type(stat_arg);
            if (!ASRUtils::is_integer(*stat_type) || ASRUtils::is_array(stat_type)) {
                diag.add(diag::Diagnostic(
                    "`stat` argument of `move_alloc` must be a scalar integer variable",
                    diag::Level::Error, diag::Stage::Semantic,
                    {diag::Label("must be a scalar integer", { stat_arg->base.loc })}));
                return nullptr;
            }
            int stat_kind = ASRUtils::extract_kind_from_ttype_t(stat_type);
            if (stat_kind < 2) {
                diag.add(diag::Diagnostic(
                    "`stat` argument of `move_alloc` must have a decimal exponent range of at least four, got integer("
                        + std::to_string(stat_kind) + ")",
                    diag::Level::Error, diag::Stage::Semantic,
                    {diag::Label("kind must be at least 2", { stat_arg->base.loc })}));
                return nullptr;
            }
            if (!GetCwd::definable_output(stat_arg)) {
                diag.add(diag::Diagnostic(
                    "`stat` argument of `move_alloc` must be a definable variable",
                    diag::Level::Error, diag::Stage::Semantic,
                    {diag::Label("not definable", { stat_arg->base.loc })}));
                return nullptr;
            }
            overload_id |= STAT_BIT;
            m_args.push_back(al, stat_arg);
        }
        if (args.size() > 3 && args[3]) {
            ASR::expr_t* errmsg_arg = args[3];
            ASR::ttype_t* errmsg_type = ASRUtils::expr_type(errmsg_arg);
            if (!ASRUtils::is_character(*errmsg_type) || ASRUtils::is_array(errmsg_type) ||
                    ASRUtils::extract_kind_from_ttype_t(errmsg_type) != 1) {
                diag.add(diag::Diagnostic(
                    "`errmsg` argument of `move_alloc` must be a scalar default-kind character variable",
                    diag::Level::Error, diag::Stage::Semantic,
                    {diag::Label("must be a scalar default-kind character", { errmsg_arg->base.loc })}));
                return nullptr;
            }
            if (!GetCwd::definable_output(errmsg_arg)) {
                diag.add(diag::Diagnostic(
                    "`errmsg` argument of `move_alloc` must be a definable variable",
                    diag::Level::Error, diag::Stage::Semantic,
                    {diag::Label("not definable", { errmsg_arg->base.loc })}));
                return nullptr;
            }
            overload_id |= ERRMSG_BIT;
            m_args.push_back(al, errmsg_arg);
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::MoveAlloc), m_args.p, m_args.n, overload_id);
    }

    static inline ASR::stmt_t* instantiate_MoveAlloc(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id) {

        bool has_stat = (overload_id & STAT_BIT) != 0;
        bool has_errmsg = (overload_id & ERRMSG_BIT) != 0;

        std::string new_name = "_lcompilers_move_alloc_" + type_to_str_fortran_expr(arg_types[0], new_args[0].m_value);
        bool is_struct_type_from = ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(arg_types[0]));
        bool is_struct_type_to = ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(arg_types[1]));
        declare_basic_variables(new_name);

        auto get_safe_type = [&](ASR::ttype_t* type) -> ASR::ttype_t* {
            if (ASR::is_a<ASR::Allocatable_t>(*type)) {
                ASR::Allocatable_t* alloc = ASR::down_cast<ASR::Allocatable_t>(type);
                ASR::ttype_t* inner = alloc->m_type;
                
                if (ASR::is_a<ASR::Array_t>(*inner)) {
                    ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(inner);
                    if (ASR::is_a<ASR::String_t>(*arr->m_type)) {
                        ASR::String_t* str_t = ASR::down_cast<ASR::String_t>(arr->m_type);
                        if (str_t->m_len && !ASR::is_a<ASR::IntegerConstant_t>(*str_t->m_len)) {
                            ASR::ttype_t* deferred_str = ASRUtils::TYPE(ASR::make_String_t(
                                al, str_t->base.base.loc, str_t->m_kind, nullptr,
                                ASR::string_length_kindType::DeferredLength,
                                str_t->m_physical_type));
                            ASR::ttype_t* new_array = ASRUtils::TYPE(ASR::make_Array_t(
                                al, arr->base.base.loc, deferred_str, arr->m_dims, arr->n_dims,
                                arr->m_physical_type, arr->m_memory_space));
                            return ASRUtils::TYPE(ASR::make_Allocatable_t(al, type->base.loc, new_array));
                        }
                    }
                }
                else if (ASR::is_a<ASR::String_t>(*inner)) {
                    ASR::String_t* str_t = ASR::down_cast<ASR::String_t>(inner);
                    if (str_t->m_len && !ASR::is_a<ASR::IntegerConstant_t>(*str_t->m_len)) {
                        ASR::ttype_t* deferred_str = ASRUtils::TYPE(ASR::make_String_t(
                            al, str_t->base.base.loc, str_t->m_kind, nullptr,
                            ASR::string_length_kindType::DeferredLength,
                            str_t->m_physical_type));
                        return ASRUtils::TYPE(ASR::make_Allocatable_t(al, type->base.loc, deferred_str));
                    }
                }
            }
            return type;
        };
        
        ASR::ttype_t* safe_arg_type_0 = get_safe_type(arg_types[0]);
        ASR::ttype_t* safe_arg_type_1 = get_safe_type(arg_types[1]);
        
        if (is_struct_type_from) {
            fill_func_arg_sub_struct_type("from", safe_arg_type_0, In, new_args[0].m_value);
        } else {
            fill_func_arg_sub("from", safe_arg_type_0, In);
        }
        if (is_struct_type_to) {
            fill_func_arg_sub_struct_type("to", safe_arg_type_1, InOut, new_args[1].m_value);
        } else {
            fill_func_arg_sub("to", safe_arg_type_1, InOut);
        }

        Vec<ASR::expr_t*> allocated_args_from; allocated_args_from.reserve(al, 1);
        allocated_args_from.push_back(al, args[0]);

        // ASR node for `allocated(from)`
        ASR::expr_t* is_from_allocated = ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(al, loc,
                static_cast<int64_t>(IntrinsicImpureFunctions::Allocated),
                allocated_args_from.p, allocated_args_from.n, 0, logical, nullptr));

        Vec<ASR::expr_t*> allocated_args_to; allocated_args_to.reserve(al, 1);
        allocated_args_to.push_back(al, args[1]);

        // ASR node for `allocated(to)`
        ASR::expr_t* is_to_allocated = ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(al, loc,
                static_cast<int64_t>(IntrinsicImpureFunctions::Allocated),
                allocated_args_to.p, allocated_args_to.n, 0, logical, nullptr));

        // If `to` is already allocated, deallocate it first.
        // This matches standard MOVE_ALLOC semantics and avoids double-allocation at runtime.
        Vec<ASR::expr_t*> deallocate_to_args; deallocate_to_args.reserve(al, 1);
        deallocate_to_args.push_back(al, args[1]);
        ASR::stmt_t* deallocate_to = ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
            al, loc, deallocate_to_args.p, deallocate_to_args.n, nullptr, nullptr));
        std::vector<ASR::stmt_t*> deallocate_to_body;
        deallocate_to_body.push_back(deallocate_to);
        body.push_back(al, b.If(is_to_allocated, deallocate_to_body, {}));

        std::vector<ASR::stmt_t*> if_body;

        // The allocation is transferred, not copied: the object is neither
        // finalized nor deallocated, and pointers associated with `from`
        // become associated with `to` (F2018 16.9.137).
        if (ASRUtils::is_move_allocation_pair(args[1], args[0])) {
            ASR::stmt_t* move_assign = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                al, loc, args[1], args[0], nullptr, false, true));
            if_body.push_back(move_assign);
        } else {
            int n_dims = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(args[0]));
            Vec<ASR::dimension_t> alloc_dims; alloc_dims.reserve(al, n_dims);
            ASR::ttype_t* integer_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            for(int i=0; i<n_dims; i++) {
                ASR::dimension_t dim;
                dim.loc = loc;
                dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, loc, 1, integer_type));
                dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
        al, loc, args[0], ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, i+1, integer_type)), integer_type, nullptr));
                alloc_dims.push_back(al, dim);
            }

            ASR::expr_t* len_expr = nullptr;
            if (ASRUtils::is_character(*arg_types[0])) {
                len_expr = ASRUtils::EXPR(ASR::make_StringLen_t(al, loc, args[0], integer_type, nullptr));
            }

            ASR::symbol_t* from_struct = nullptr;
            if (ASRUtils::is_class_type(ASRUtils::extract_type(arg_types[1]))) {
                from_struct = ASRUtils::symbol_get_past_external(
                    ASRUtils::get_struct_sym_from_struct_expr(new_args[0].m_value));
            }

            Vec<ASR::alloc_arg_t> alloc_args; alloc_args.reserve(al, 1);
            ASR::alloc_arg_t alloc_arg;
            alloc_arg.loc = loc;
            alloc_arg.m_a = args[1];
            alloc_arg.m_dims = alloc_dims.p;
            alloc_arg.n_dims = alloc_dims.n;
            alloc_arg.m_type = from_struct ? ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::symbol_type(from_struct)) : nullptr;
            alloc_arg.m_len_expr = len_expr;
            alloc_arg.m_sym_subclass = from_struct;
            alloc_arg.m_codims = nullptr;
            alloc_arg.n_codims = 0;
            alloc_args.push_back(al, alloc_arg);
            if_body.push_back(ASRUtils::STMT(ASR::make_Allocate_t(al, loc, alloc_args.p, 1,
                nullptr, nullptr, nullptr)));
            if_body.push_back(b.Assignment(args[1], args[0]));
            Vec<ASR::expr_t*> explicit_deallocate_args; explicit_deallocate_args.reserve(al, 1);
            explicit_deallocate_args.push_back(al, args[0]);
            ASR::stmt_t* explicit_deallocate = ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
                al, loc, explicit_deallocate_args.p, explicit_deallocate_args.n, nullptr, nullptr));
            if_body.push_back(explicit_deallocate);
        }

        ASR::stmt_t* if_stmt = b.If(is_from_allocated, if_body, {});
        body.push_back(al, if_stmt);

        size_t opt_idx = 2;
        if (has_stat) {
            ASR::ttype_t* stat_type = ASRUtils::type_get_past_allocatable_pointer(arg_types[opt_idx]);
            fill_func_arg_sub("stat", stat_type, Out);
            body.push_back(al, b.Assignment(args[opt_idx],
                ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, stat_type))));
            opt_idx++;
        }
        if (has_errmsg) {
            ASR::ttype_t* raw_errmsg_type = ASRUtils::type_get_past_allocatable_pointer(arg_types[opt_idx]);
            ASR::ttype_t* errmsg_type = raw_errmsg_type;
            if (ASR::is_a<ASR::String_t>(*raw_errmsg_type)) {
                ASR::String_t* str_t = ASR::down_cast<ASR::String_t>(raw_errmsg_type);
                if (str_t->m_len_kind != ASR::string_length_kindType::AssumedLength) {
                    errmsg_type = ASRUtils::TYPE(ASR::make_String_t(
                        al, str_t->base.base.loc, str_t->m_kind, nullptr,
                        ASR::string_length_kindType::AssumedLength,
                        str_t->m_physical_type));
                }
            }
            fill_func_arg_sub("errmsg", errmsg_type, InOut);
            opt_idx++;
        }

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }

} // namespace MoveAlloc


namespace Mvbits {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        if (x.n_args != 5) {
            ASRUtils::require_impl(false, "Mvbits requires exactly 5 arguments", x.base.base.loc, diagnostics);
        }
        for (int i = 0; i < 5; i++) {
            ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[i])), "All arguments of Mvbits must be of integer type", x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::asr_t* create_Mvbits(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& /*diag*/) {
        ASRBuilder b(al, loc);
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, args.size());
        for (int i = 0; i < int(args.size()); i++) {
            m_args.push_back(al, args[i]);
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::Mvbits), m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_Mvbits(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& actual_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        // The dummy arguments are neither pointers nor allocatable, even if
        // the actual arguments are.
        Vec<ASR::ttype_t*> arg_types; arg_types.reserve(al, actual_types.size());
        for (size_t i = 0; i < actual_types.size(); i++) {
            arg_types.push_back(al,
                ASRUtils::type_get_past_allocatable_pointer(actual_types[i]));
        }
        std::string c_func_name;
        if (ASRUtils::extract_kind_from_ttype_t(arg_types[0]) == 4) {
            c_func_name = "_lfortran_mvbits32";
        } else {
            c_func_name = "_lfortran_mvbits64";
        }
        std::string new_name = "_lcompilers_mvbits_" + type_to_str_fortran_expr(arg_types[0], new_args[0].m_value);
        declare_basic_variables(new_name);
        fill_func_arg_sub("from", arg_types[0], In);
        fill_func_arg_sub("frompos", arg_types[1], In);
        fill_func_arg_sub("len", arg_types[2], In);
        fill_func_arg_sub("to", arg_types[3], InOut);
        fill_func_arg_sub("topos", arg_types[4], In);
        // TO may be the same variable as FROM (F2018 16.9.135), which
        // other dummy arguments may not be when one of them is modified
        // (F2018 15.5.2.13) unless they have the TARGET attribute.
        ASRUtils::EXPR2VAR(args[0])->m_target_attr = true;
        ASRUtils::EXPR2VAR(args[3])->m_target_attr = true;
        {
            SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
            Vec<ASR::expr_t*> args_1;
            {
                args_1.reserve(al, 5);
                ASR::expr_t *arg = b.Variable(fn_symtab_1, "from", arg_types[0],
                    ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
                args_1.push_back(al, arg);
                arg = b.Variable(fn_symtab_1, "frompos", arg_types[1],
                    ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
                args_1.push_back(al, arg);
                arg = b.Variable(fn_symtab_1, "len", arg_types[2],
                    ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
                args_1.push_back(al, arg);
                arg = b.Variable(fn_symtab_1, "to", arg_types[3],
                    ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
                args_1.push_back(al, arg);
                arg = b.Variable(fn_symtab_1, "topos", arg_types[4],
                    ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
                args_1.push_back(al, arg);
            }

            ASR::expr_t *return_var_1 = b.Variable(fn_symtab_1, c_func_name,
                arg_types[3], ASRUtils::intent_return_var, nullptr, ASR::abiType::BindC, false);

            SetChar dep_1; dep_1.reserve(al, 1);
            Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 1);
            ASR::symbol_t *s = make_ASR_Function_t(c_func_name, fn_symtab_1, dep_1, args_1,
                body_1, return_var_1, ASR::abiType::BindC, ASR::deftypeType::Interface, s2c(al, c_func_name));
            fn_symtab->add_symbol(c_func_name, s);
            dep.push_back(al, s2c(al, c_func_name));
            body.push_back(al, b.Assignment(args[3], b.Call(s, args, arg_types[3])));
        }
        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }

} // namespace Mvbits

// Remember the procedure `m_args[0]`, which has no arguments, until a Fortran
// main program starts, which runs it. A pass creates this for initializers that
// the target's startup must not run itself; there is no source name.
namespace RegisterStartupInitializer {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args == 1 && ASR::is_a<ASR::FunctionType_t>(
            *ASRUtils::expr_type(x.m_args[0])),
            "the argument of register_startup_initializer must be one procedure",
            x.base.base.loc, diagnostics);
    }

    static inline ASR::stmt_t* instantiate_RegisterStartupInitializer(Allocator &al,
            const Location &loc, SymbolTable *scope, Vec<ASR::ttype_t*>& /*arg_types*/,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        ASRBuilder b(al, loc);
        std::string c_func_name = "_lfortran_register_startup_initializer";
        ASR::symbol_t *fn = scope->get_symbol(c_func_name);
        if (fn == nullptr) {
            SetChar dep; dep.reserve(al, 1);
            Vec<ASR::stmt_t*> body; body.reserve(al, 1);
            Vec<ASR::expr_t*> no_args; no_args.reserve(al, 1);
            Vec<ASR::expr_t*> args; args.reserve(al, 1);
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(scope);
            SymbolTable *arg_symtab = al.make_new<SymbolTable>(fn_symtab);
            ASR::symbol_t *arg = make_ASR_Function_t("initializer", arg_symtab,
                dep, no_args, body, nullptr, ASR::abiType::BindC,
                ASR::deftypeType::Interface, nullptr);
            fn_symtab->add_symbol("initializer", arg);
            args.push_back(al, b.Var(arg));
            fn = make_ASR_Function_t(c_func_name, fn_symtab, dep, args, body,
                nullptr, ASR::abiType::BindC, ASR::deftypeType::Interface,
                s2c(al, c_func_name));
            scope->add_symbol(c_func_name, fn);
        }
        return b.SubroutineCall(fn, new_args);
    }

} // namespace RegisterStartupInitializer

namespace Abort {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args == 0, "Unexpected number of args, abort takes 0 arguments, found ", x.base.base.loc, diagnostics);
    }

    static inline ASR::asr_t* create_Abort(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& /*args*/, diag::Diagnostics& diag) {
        diag.semantic_warning_label(
                "`abort` is an LFortran extension", { loc }, "Use `error stop` instead");
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 0);
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::Abort), m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_Abort(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& /*arg_types*/,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {

        const std::string c_func_name = "_lfortran_abort";
        const std::string new_name = "_lcompilers_abort_";
        declare_basic_variables(new_name);
        SymbolTable *c_symtab = al.make_new<SymbolTable>(fn_symtab);
        Vec<ASR::expr_t*> c_args;
        c_args.reserve(al, 0);
        Vec<ASR::stmt_t*> c_body;
        c_body.reserve(al, 0);
        SetChar c_dep;
        c_dep.reserve(al, 0);
        ASR::symbol_t *c_sym = make_ASR_Function_t(
            s2c(al, c_func_name),
            c_symtab,
            c_dep,
            c_args,
            c_body,
            nullptr,
            ASR::abiType::BindC,
            ASR::deftypeType::Interface,
            s2c(al, c_func_name)
        );
        fn_symtab->add_symbol(c_func_name, c_sym);
        dep.push_back(al, s2c(al, c_func_name));
        Vec<ASR::call_arg_t> call_args;
        call_args.reserve(al, 0);
        body.push_back(al, b.SubroutineCall(c_sym, call_args));
        ASR::symbol_t *fn_sym = make_ASR_Function_t(
            s2c(al, fn_name),
            fn_symtab,
            dep,
            args,
            body,
            nullptr,
            ASR::abiType::Source,
            ASR::deftypeType::Implementation,
            nullptr
        );
        scope->add_symbol(fn_name, fn_sym);
        return b.SubroutineCall(fn_sym, new_args);
    }
} // namespace Abort

namespace System {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args == 1, "Unexpected number of args, system takes 1 argument, found ", x.base.base.loc, diagnostics);
        ASRUtils::require_impl(ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[0])), "First argument must be of character type", x.base.base.loc, diagnostics);
    }

    static inline ASR::asr_t* create_System(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        diag.semantic_warning_label(
                "`system` is a non-standard extension for legacy codes", { loc }, "Use `execute_command_line` instead");
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1);
        m_args.push_back(al, args[0]);
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::System), m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_System(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& /*arg_types*/,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {

        std::string c_func_name = "_lfortran_exec_command";
        std::string new_name = "_lcompilers_system_";
        ASR::ttype_t* ret_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        ASR::ttype_t* str_type = ASRUtils::TYPE(ASR::make_String_t(al, loc, 1, nullptr, ASR::string_length_kindType::AssumedLength, ASR::string_physical_typeType::DescriptorString));
        declare_basic_variables(new_name);
        fill_func_arg_sub("command", str_type, In);

        SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
        Vec<ASR::expr_t*> args_1; args_1.reserve(al, 2);

        {
            ASR::expr_t *str_arg = b.Variable(fn_symtab_1, "m",
                b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1),
                ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
            args_1.push_back(al, str_arg);

            ASR::expr_t *len_arg = b.Variable(fn_symtab_1, "n", int64,
                    ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
            args_1.push_back(al, len_arg);
        }

        ASR::expr_t *return_var_1 = b.Variable(fn_symtab_1, c_func_name,
            ret_type, ASRUtils::intent_return_var, nullptr, ASR::abiType::BindC, false);

        SetChar dep_1; dep_1.reserve(al, 1);
        Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 1);
        ASR::symbol_t *s = make_ASR_Function_t(c_func_name, fn_symtab_1, dep_1, args_1,
            body_1, return_var_1, ASR::abiType::BindC, ASR::deftypeType::Interface, s2c(al, c_func_name));
        fn_symtab->add_symbol(c_func_name, s);
        dep.push_back(al, s2c(al, c_func_name));

        Vec<ASR::expr_t*> call_args; call_args.reserve(al, 2);

        {
            call_args.push_back(al, create_string_physical_cast(al, args[0], ASR::CChar));
            call_args.push_back(al, ASRUtils::EXPR(ASR::make_StringLen_t(al, loc,
                args[0], int64, nullptr)));
        }

        body.push_back(al, b.Assignment(declare("_lcompilers_exit_status", ret_type, Local), b.Call(s, call_args, ret_type)));

        ASR::symbol_t *new_symbol = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, new_symbol);
        return b.SubroutineCall(new_symbol, new_args);
    }

} // namespace System

namespace Sleep {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args == 1, "Unexpected number of args, sleep takes 1 argument, found " + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0])), "Argument to sleep must be of integer type", x.base.base.loc, diagnostics);
    }

    static inline ASR::asr_t* create_Sleep(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        diag.semantic_warning_label(
                "`sleep` is a non-standard extension", { loc }, "not part of the Fortran standard");
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1);
        m_args.push_back(al, args[0]);
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::Sleep), m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_Sleep(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {

        const std::string c_func_name = "_lfortran_sleep";
        const std::string new_name = "_lcompilers_sleep_";
        declare_basic_variables(new_name);
        fill_func_arg_sub("seconds", arg_types[0], In);

        SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
        Vec<ASR::expr_t*> args_1; args_1.reserve(al, 1);
        ASR::expr_t *arg = b.Variable(fn_symtab_1, "n",
            ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)),
            ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
        args_1.push_back(al, arg);

        SetChar dep_1; dep_1.reserve(al, 0);
        Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 0);
        ASR::symbol_t *c_sym = make_ASR_Function_t(
            s2c(al, c_func_name),
            fn_symtab_1,
            dep_1,
            args_1,
            body_1,
            nullptr,
            ASR::abiType::BindC,
            ASR::deftypeType::Interface,
            s2c(al, c_func_name)
        );
        fn_symtab->add_symbol(c_func_name, c_sym);
        dep.push_back(al, s2c(al, c_func_name));

        Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 1);
        {
            ASR::call_arg_t arg0; arg0.loc = loc; arg0.m_value = CastingUtil::perform_casting(args[0],
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), al, loc);
            call_args.push_back(al, arg0);
        }
        body.push_back(al, b.SubroutineCall(c_sym, call_args));

        ASR::symbol_t *fn_sym = make_ASR_Function_t(
            s2c(al, fn_name),
            fn_symtab,
            dep,
            args,
            body,
            nullptr,
            ASR::abiType::Source,
            ASR::deftypeType::Implementation,
            nullptr
        );
        scope->add_symbol(fn_name, fn_sym);
        return b.SubroutineCall(fn_sym, new_args);
    }

} // namespace Sleep

// The legacy PAUSE statement: write the stop code, if any, to stderr and wait
// for a line on stdin; "go" resumes execution, anything else terminates it.
namespace Pause {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args <= 1, "Unexpected number of args, pause takes at most 1 argument, found " + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        if (x.n_args == 1) {
            ASR::ttype_t* type = ASRUtils::expr_type(x.m_args[0]);
            ASRUtils::require_impl(!ASRUtils::is_array(type) &&
                (ASRUtils::is_integer(*type) || ASRUtils::is_character(*type)),
                "The pause code must be a scalar integer or character", x.base.base.loc, diagnostics);
        }
    }

    static inline ASR::stmt_t* instantiate_Pause(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        declare_basic_variables("_lcompilers_pause_");
        bool numeric = arg_types.n == 1 && ASRUtils::is_integer(*arg_types[0]);
        std::string c_func_name = numeric ? "_lfortran_pause_numeric" : "_lfortran_pause_string";
        Vec<ASR::ttype_t*> c_types; c_types.reserve(al, 2);
        Vec<ASR::expr_t*> c_args; c_args.reserve(al, 2);
        if (numeric) {
            fill_func_arg_sub("code", arg_types[0], In);
            c_types.push_back(al, int64);
            c_args.push_back(al, CastingUtil::perform_casting(args[0], int64, al, loc));
        } else {
            ASR::expr_t* code;
            if (arg_types.n == 1) {
                fill_func_arg_sub("code", b.String(nullptr, ASR::AssumedLength), In);
                code = args[0];
            } else {
                code = b.StringConstant("", b.String(b.i32(0), ASR::ExpressionLength));
            }
            c_types.push_back(al, b.UnboundedArray(b.String(b.i32(1), ASR::ExpressionLength, ASR::CChar), 1));
            c_types.push_back(al, int64);
            c_args.push_back(al, create_string_physical_cast(al, code, ASR::CChar));
            c_args.push_back(al, EXPR(ASR::make_StringLen_t(al, loc, code, int64, nullptr)));
        }
        std::vector<std::string> c_arg_names(c_types.size(), "x");
        std::vector<bool> c_arg_value(c_types.size(), true);
        ASR::symbol_t* c_sym = b.create_c_subroutine_interface(c_func_name, fn_symtab,
            c_types, c_arg_names, c_arg_value);
        fn_symtab->add_symbol(c_func_name, c_sym);
        dep.push_back(al, s2c(al, c_func_name));
        Vec<ASR::call_arg_t> call_args; call_args.reserve(al, c_args.size());
        for (size_t i = 0; i < c_args.size(); i++) {
            ASR::call_arg_t arg; arg.loc = loc; arg.m_value = c_args[i];
            call_args.push_back(al, arg);
        }
        body.push_back(al, b.SubroutineCall(c_sym, call_args));
        ASR::symbol_t* subroutine = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, subroutine);
        return b.SubroutineCall(subroutine, new_args);
    }

} // namespace Pause

namespace Exit {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args == 1, "Unexpected number of args, exit takes 1 argument, found " + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0])), "Argument to exit must be of integer type", x.base.base.loc, diagnostics);
    }

    static inline ASR::asr_t* create_Exit(Allocator& al, const Location& loc, Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        diag.semantic_warning_label(
                "Routine `exit` is a non-standard function", { loc }, "");
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1);
        if (args.size() >= 1 && args[0] != nullptr) {
            ASR::ttype_t* arg_type = ASRUtils::expr_type(args[0]);
            if (!ASRUtils::is_integer(*arg_type)) {
                diag.add(diag::Diagnostic(
                    "`status` argument of `exit` must be of integer type, but got " +
                        ASRUtils::type_to_str_fortran_expr(arg_type, args[0]),
                    diag::Level::Error, diag::Stage::Semantic,
                    {diag::Label("must be of integer type", { args[0]->base.loc })}));
                return nullptr;
            }
            m_args.push_back(al, args[0]);
        } else {
            // `call exit` / `call exit()` exits with status 0
            m_args.push_back(al, ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0,
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))));
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc, static_cast<int64_t>(IntrinsicImpureSubroutines::Exit), m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_Exit(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {

        const std::string c_func_name = "_lfortran_exit";
        const std::string new_name = "_lcompilers_exit_";
        declare_basic_variables(new_name);
        fill_func_arg_sub("status", arg_types[0], In);

        SymbolTable *fn_symtab_1 = al.make_new<SymbolTable>(fn_symtab);
        Vec<ASR::expr_t*> args_1; args_1.reserve(al, 1);
        ASR::expr_t *arg = b.Variable(fn_symtab_1, "n",
            ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)),
            ASR::intentType::In, nullptr, ASR::abiType::BindC, true);
        args_1.push_back(al, arg);

        SetChar dep_1; dep_1.reserve(al, 0);
        Vec<ASR::stmt_t*> body_1; body_1.reserve(al, 0);
        ASR::symbol_t *c_sym = make_ASR_Function_t(
            s2c(al, c_func_name),
            fn_symtab_1,
            dep_1,
            args_1,
            body_1,
            nullptr,
            ASR::abiType::BindC,
            ASR::deftypeType::Interface,
            s2c(al, c_func_name)
        );
        fn_symtab->add_symbol(c_func_name, c_sym);
        dep.push_back(al, s2c(al, c_func_name));

        Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 1);
        {
            ASR::call_arg_t arg0; arg0.loc = loc; arg0.m_value = CastingUtil::perform_casting(args[0],
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), al, loc);
            call_args.push_back(al, arg0);
        }
        body.push_back(al, b.SubroutineCall(c_sym, call_args));

        ASR::symbol_t *fn_sym = make_ASR_Function_t(
            s2c(al, fn_name),
            fn_symtab,
            dep,
            args,
            body,
            nullptr,
            ASR::abiType::Source,
            ASR::deftypeType::Implementation,
            nullptr
        );
        scope->add_symbol(fn_name, fn_sym);
        return b.SubroutineCall(fn_sym, new_args);
    }

} // namespace Exit

namespace CoSum {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x, diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args >= 1 && x.n_args <= 4,
            "Unexpected number of args, co_sum takes 1 to 4 arguments, found " + std::to_string(x.n_args),
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0])) ||
            ASRUtils::is_real(*ASRUtils::expr_type(x.m_args[0])) ||
            ASRUtils::is_complex(*ASRUtils::expr_type(x.m_args[0])),
            "First argument must be of integer, real, or complex type",
            x.base.base.loc, diagnostics);
    }

    static inline ASR::asr_t* create_CoSum(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::ttype_t* arg_type = ASRUtils::expr_type(args[0]);
        if (!ASRUtils::is_integer(*arg_type) && !ASRUtils::is_real(*arg_type)
                && !ASRUtils::is_complex(*arg_type)) {
            diag.add(diag::Diagnostic(
                "`a` argument of `co_sum` must be of integer, real or complex type, but got " +
                    ASRUtils::type_to_str_fortran_expr(arg_type, args[0]),
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("must be integer, real or complex type", { args[0]->base.loc })}));
            return nullptr;
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1);
        m_args.push_back(al, args[0]);
        for (size_t i = 1; i < args.size(); i++) {
            if (args[i]) {
                m_args.push_back(al, args[i]);
            }
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::CoSum),
            m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_CoSum(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        // co_sum is a no-op in single-image (non-coarray) mode
        const std::string new_name = "_lcompilers_co_sum_"
            + std::to_string(arg_types.n);
        declare_basic_variables(new_name);
        fill_func_arg_sub("a", arg_types[0], InOut);
        if (arg_types.n >= 2) {
            fill_func_arg_sub("result_image", arg_types[1], In);
        }
        if (arg_types.n >= 3) {
            fill_func_arg_sub("stat", arg_types[2], In);
        }
        if (arg_types.n >= 4) {
            fill_func_arg_sub("errmsg", arg_types[3], In);
        }

        ASR::symbol_t *fn_sym = make_ASR_Function_t(
            s2c(al, fn_name),
            fn_symtab,
            dep,
            args,
            body,
            nullptr,
            ASR::abiType::Source,
            ASR::deftypeType::Implementation,
            nullptr
        );
        scope->add_symbol(fn_name, fn_sym);
        return b.SubroutineCall(fn_sym, new_args);
    }

} // namespace CoSum

namespace AtomicAccess {

    // atomic_define(atom, value [, stat]) and atomic_ref(value, atom [, stat]).
    // For now only a scalar coarray of type integer(atomic_int_kind), accessed
    // with a coindex (a[1]), is supported.
    static inline ASR::asr_t* create(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag, bool is_define) {
        const std::string name = is_define ? "atomic_define" : "atomic_ref";
        auto report = [&](const std::string &msg, const Location &l) -> ASR::asr_t* {
            diag.add(diag::Diagnostic(msg, diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("", {l})}));
            return nullptr;
        };
        if (args.size() < 2 || args.size() > 3 || args[0] == nullptr || args[1] == nullptr) {
            return report("`" + name + "` takes 2 or 3 arguments", loc);
        }
        ASR::expr_t *atom = args[is_define ? 0 : 1];
        ASR::expr_t *value = args[is_define ? 1 : 0];
        ASR::expr_t *stat = args.size() == 3 ? args[2] : nullptr;
        ASR::ttype_t *atom_type = ASRUtils::expr_type(atom);
        if (ASRUtils::is_logical(*atom_type)) {
            return report("`atom` argument of `" + name
                + "` of logical type is not supported yet", atom->base.loc);
        }
        if (!ASRUtils::is_integer(*atom_type) || ASRUtils::is_array(atom_type)
                || ASRUtils::extract_kind_from_ttype_t(atom_type) != 8) {
            return report("`atom` argument of `" + name
                + "` must be a scalar of type `integer(atomic_int_kind)`", atom->base.loc);
        }
        if (!ASR::is_a<ASR::CoarrayRef_t>(*atom)) {
            return report("`atom` argument of `" + name + "` must have a coindex, such as `a[1]`;"
                " an atom without a coindex is not supported yet", atom->base.loc);
        }
        ASR::CoarrayRef_t *cref = ASR::down_cast<ASR::CoarrayRef_t>(atom);
        if (!ASR::is_a<ASR::Var_t>(*cref->m_var)) {
            return report("`atom` argument of `" + name + "` must be a scalar coarray;"
                " array elements and components are not supported yet", atom->base.loc);
        }
        ASR::ttype_t *value_type = ASRUtils::expr_type(value);
        if (!ASRUtils::is_integer(*value_type) || ASRUtils::is_array(value_type)) {
            return report("`value` argument of `" + name + "` must be a scalar integer",
                value->base.loc);
        }
        if (!is_define && ASRUtils::extract_kind_from_ttype_t(value_type) != 8) {
            return report("`value` argument of `atomic_ref` must be of kind `atomic_int_kind`;"
                " other kinds are not supported yet", value->base.loc);
        }
        if (stat) {
            ASR::ttype_t *stat_type = ASRUtils::expr_type(stat);
            if (!ASRUtils::is_integer(*stat_type) || ASRUtils::is_array(stat_type)) {
                return report("`stat` argument of `" + name + "` must be a scalar integer",
                    stat->base.loc);
            }
            if (ASRUtils::extract_kind_from_ttype_t(stat_type) != 4) {
                return report("`stat` argument of `" + name
                    + "` must be of default integer kind; other kinds are not supported yet",
                    stat->base.loc);
            }
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 3);
        m_args.push_back(al, args[0]);
        m_args.push_back(al, args[1]);
        if (stat) {
            m_args.push_back(al, stat);
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(is_define ? IntrinsicImpureSubroutines::AtomicDefine
                                           : IntrinsicImpureSubroutines::AtomicRef),
            m_args.p, m_args.n, 0);
    }

} // namespace AtomicAccess

namespace AtomicDefine {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args >= 2 && x.n_args <= 3,
            "Unexpected number of args, atomic_define takes 2 or 3 arguments, found "
            + std::to_string(x.n_args), x.base.base.loc, diagnostics);
    }

    static inline ASR::asr_t* create_AtomicDefine(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        return AtomicAccess::create(al, loc, args, diag, true);
    }

    static inline ASR::stmt_t* instantiate_AtomicDefine(Allocator &, const Location &,
            SymbolTable *, Vec<ASR::ttype_t*>&,
            Vec<ASR::call_arg_t>&, int64_t) {
        throw LCompilersException("`atomic_define` is only supported with --coarray=true");
    }

} // namespace AtomicDefine

namespace AtomicRef {

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args >= 2 && x.n_args <= 3,
            "Unexpected number of args, atomic_ref takes 2 or 3 arguments, found "
            + std::to_string(x.n_args), x.base.base.loc, diagnostics);
    }

    static inline ASR::asr_t* create_AtomicRef(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        return AtomicAccess::create(al, loc, args, diag, false);
    }

    static inline ASR::stmt_t* instantiate_AtomicRef(Allocator &, const Location &,
            SymbolTable *, Vec<ASR::ttype_t*>&,
            Vec<ASR::call_arg_t>&, int64_t) {
        throw LCompilersException("`atomic_ref` is only supported with --coarray=true");
    }

} // namespace AtomicRef

namespace EventQuery {

    // event_query(event, count [, stat]). The event argument is checked by
    // the frontend: a scalar of type event_type from iso_fortran_env, on the
    // executing image.
    static inline ASR::asr_t* create_EventQuery(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        auto report = [&](const std::string &msg, const Location &l) -> ASR::asr_t* {
            diag.add(diag::Diagnostic(msg, diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("", {l})}));
            return nullptr;
        };
        if (args.size() < 2 || args.size() > 3 || args[0] == nullptr || args[1] == nullptr) {
            return report("`event_query` takes 2 or 3 arguments", loc);
        }
        ASR::expr_t *count = args[1];
        ASR::expr_t *stat = args.size() == 3 ? args[2] : nullptr;
        // The decimal exponent range of count is at least that of default
        // integer (F2023 16.9.82), so its kind is at least 4.
        ASR::ttype_t *count_type = ASRUtils::expr_type(count);
        if (!ASRUtils::is_integer(*count_type) || ASRUtils::is_array(count_type)
                || ASRUtils::extract_kind_from_ttype_t(count_type) < 4) {
            return report("`count` argument of `event_query` must be a scalar integer"
                " of default or larger kind, found "
                + ASRUtils::type_to_str_with_kind(count_type, count), count->base.loc);
        }
        // stat is noncoindexed and has a decimal exponent range of at least
        // four, so its kind is at least 2.
        if (stat) {
            ASR::ttype_t *stat_type = ASRUtils::expr_type(stat);
            if (!ASRUtils::is_integer(*stat_type) || ASRUtils::is_array(stat_type)
                    || ASRUtils::extract_kind_from_ttype_t(stat_type) < 2) {
                return report("`stat` argument of `event_query` must be a scalar integer"
                    " of kind 2 or larger, found "
                    + ASRUtils::type_to_str_with_kind(stat_type, stat), stat->base.loc);
            }
            if (ASR::is_a<ASR::CoarrayRef_t>(*stat)) {
                return report("`stat` argument of `event_query` must not be coindexed",
                    stat->base.loc);
            }
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 3);
        m_args.push_back(al, args[0]);
        m_args.push_back(al, count);
        if (stat) {
            m_args.push_back(al, stat);
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::EventQuery),
            m_args.p, m_args.n, 0);
    }

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        ASRUtils::require_impl(x.n_args >= 2 && x.n_args <= 3,
            "Unexpected number of args, event_query takes 2 or 3 arguments, found "
            + std::to_string(x.n_args), x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.n_args < 1 || !ASR::is_a<ASR::CoarrayRef_t>(*x.m_args[0]),
            "event argument of event_query must not be coindexed",
            x.base.base.loc, diagnostics);
        ASRUtils::require_impl(x.n_args < 3 || !ASR::is_a<ASR::CoarrayRef_t>(*x.m_args[2]),
            "stat argument of event_query must not be coindexed",
            x.base.base.loc, diagnostics);
    }

    static inline ASR::stmt_t* instantiate_EventQuery(Allocator &, const Location &,
            SymbolTable *, Vec<ASR::ttype_t*>&,
            Vec<ASR::call_arg_t>&, int64_t) {
        throw LCompilersException("`event_query` is only supported with --coarray=true");
    }

} // namespace EventQuery
namespace CoMax {
    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
             diag::Diagnostics& diagnostics) {

        ASRUtils::require_impl(x.n_args >= 1 && x.n_args <= 4,
            "Unexpected number of args, co_max takes 1 to 4 arguments, found "
             + std::to_string(x.n_args),
            x.base.base.loc, diagnostics);
            
        ASRUtils::require_impl(
            ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0])) ||
            ASRUtils::is_real(*ASRUtils::expr_type(x.m_args[0])) ||
            ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[0])) ,
            "First argument must be of integer, real or character type",
            x.base.base.loc, diagnostics);
    }

    static inline ASR::asr_t* create_CoMax(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::ttype_t* arg_type = ASRUtils::expr_type(args[0]);
        if (!ASRUtils::is_integer(*arg_type) && !ASRUtils::is_real(*arg_type) && !ASRUtils::is_character(*arg_type)) {
            diag.add(diag::Diagnostic(
                "`a` argument of `co_max` must be of integer, real or character type, but got " +
                    ASRUtils::type_to_str_fortran_expr(arg_type, args[0]),
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("must be integer, real or character type", { args[0]->base.loc })}));
            return nullptr;
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1);
        m_args.push_back(al, args[0]);
        for (size_t i = 1; i < args.size(); i++) {
            if (args[i]) {
                m_args.push_back(al, args[i]);
            }
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::CoMax),
            m_args.p, m_args.n, 0);
    }

     static inline ASR::stmt_t* instantiate_CoMax(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        const std::string new_name = "_lcompilers_co_max_"
            + std::to_string(arg_types.n);
        declare_basic_variables(new_name);
        fill_func_arg_sub("a", arg_types[0], InOut);
        if (arg_types.n >= 2) {
            fill_func_arg_sub("result_image", arg_types[1], In);
        }
        if (arg_types.n >= 3) {
            fill_func_arg_sub("stat", arg_types[2], In);
        }
        if (arg_types.n >= 4) {
            fill_func_arg_sub("errmsg", arg_types[3], In);
        }

        ASR::symbol_t *fn_sym = make_ASR_Function_t(
            s2c(al, fn_name),
            fn_symtab,
            dep,
            args,
            body,
            nullptr,
            ASR::abiType::Source,
            ASR::deftypeType::Implementation,
            nullptr
        );
        scope->add_symbol(fn_name, fn_sym);
        return b.SubroutineCall(fn_sym, new_args);
    }

}

namespace CoMin {
    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
             diag::Diagnostics& diagnostics) {

        ASRUtils::require_impl(x.n_args >= 1 && x.n_args <= 4,
            "Unexpected number of args, co_min takes 1 to 4 arguments, found "
             + std::to_string(x.n_args),
            x.base.base.loc, diagnostics);
            
        ASRUtils::require_impl(
            ASRUtils::is_integer(*ASRUtils::expr_type(x.m_args[0])) ||
            ASRUtils::is_real(*ASRUtils::expr_type(x.m_args[0])) ||
            ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[0])) ,
            "First argument must be of integer, real or character type",
            x.base.base.loc, diagnostics);
    }

    static inline ASR::asr_t* create_CoMin(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::ttype_t* arg_type = ASRUtils::expr_type(args[0]);
        if (!ASRUtils::is_integer(*arg_type) && !ASRUtils::is_real(*arg_type) && !ASRUtils::is_character(*arg_type)) {
            diag.add(diag::Diagnostic(
                "`a` argument of `co_min` must be of integer, real or character type, but got " +
                    ASRUtils::type_to_str_fortran_expr(arg_type, args[0]),
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("must be integer, real or character type", { args[0]->base.loc })}));
            return nullptr;
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1);
        m_args.push_back(al, args[0]);
        for (size_t i = 1; i < args.size(); i++) {
            if (args[i]) {
                m_args.push_back(al, args[i]);
            }
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::CoMin),
            m_args.p, m_args.n, 0);
    }

     static inline ASR::stmt_t* instantiate_CoMin(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        const std::string new_name = "_lcompilers_co_min_"
            + std::to_string(arg_types.n);
        declare_basic_variables(new_name);
        fill_func_arg_sub("a", arg_types[0], InOut);
        if (arg_types.n >= 2) {
            fill_func_arg_sub("result_image", arg_types[1], In);
        }
        if (arg_types.n >= 3) {
            fill_func_arg_sub("stat", arg_types[2], In);
        }
        if (arg_types.n >= 4) {
            fill_func_arg_sub("errmsg", arg_types[3], In);
        }

        ASR::symbol_t *fn_sym = make_ASR_Function_t(
            s2c(al, fn_name),
            fn_symtab,
            dep,
            args,
            body,
            nullptr,
            ASR::abiType::Source,
            ASR::deftypeType::Implementation,
            nullptr
        );
        scope->add_symbol(fn_name, fn_sym);
        return b.SubroutineCall(fn_sym, new_args);
    }

}

namespace CoBroadcast {
   static inline bool is_static_pod_type(ASR::ttype_t* t, bool is_component = false) {
        if (!t) return false;

        switch (t->type) {
            case ASR::ttypeType::Integer:
            case ASR::ttypeType::Real:
            case ASR::ttypeType::Complex:
            case ASR::ttypeType::Logical:
                return true;

            case ASR::ttypeType::Array: {
                ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(t);
                if (is_component && arr->m_physical_type != ASR::array_physical_typeType::FixedSizeArray) {
                    return false;
                }
                return is_static_pod_type(arr->m_type, is_component);
            }

            case ASR::ttypeType::Allocatable: {
                if (is_component) {
                    return false;
                }
                ASR::Allocatable_t* allo = ASR::down_cast<ASR::Allocatable_t>(t);
                return is_static_pod_type(allo->m_type, is_component);
            }

            case ASR::ttypeType::StructType: {
                ASR::StructType_t* st = ASR::down_cast<ASR::StructType_t>(t);
                for (size_t i = 0; i < st->n_data_member_types; i++) {
                    if (!is_static_pod_type(st->m_data_member_types[i], true)) {
                        return false;
                    }
                }
                return true;
            }

            default:
                return false;
        }
    }
    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
             diag::Diagnostics& diagnostics) {

        ASRUtils::require_impl(x.n_args >= 2 && x.n_args <= 4,
            "Unexpected number of args, co_broadcast takes 2 to 4 arguments, found "
             + std::to_string(x.n_args),
            x.base.base.loc, diagnostics);

        ASRUtils::require_impl(ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[0])) ||
            is_static_pod_type(ASRUtils::expr_type(x.m_args[0])),
            "First argument must be of integer, real, complex, character, logical or static derived type",
            x.base.base.loc, diagnostics);
    }

    static inline ASR::asr_t* create_CoBroadcast(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        ASR::ttype_t* arg_type = ASRUtils::expr_type(args[0]);
        if (!ASRUtils::is_character(*arg_type) && !is_static_pod_type(arg_type)) {
            diag.add(diag::Diagnostic(
                "`a` argument of `co_broadcast` must currently be of integer, real, complex, character, logical or static derived type, but got " +
                    ASRUtils::type_to_str_fortran_expr(arg_type, args[0]) +
                    " which is not yet supported",
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("must currently be integer, real, complex, character, logical or static derived type; other types are not yet supported", { args[0]->base.loc })}));
            return nullptr;
        }
        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 1);
        m_args.push_back(al, args[0]);
        for (size_t i = 1; i < args.size(); i++) {
            if (args[i]) {
                m_args.push_back(al, args[i]);
            }
        }
        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::CoBroadcast),
            m_args.p, m_args.n, 0);
    }

    static inline ASR::stmt_t* instantiate_CoBroadcast(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t /*overload_id*/) {
        const std::string new_name = "_lcompilers_co_broadcast_"
            + std::to_string(arg_types.n);
        declare_basic_variables(new_name);
        ASR::symbol_t *type_decl = nullptr;
        ASR::expr_t *target_expr = new_args[0].m_value;
        if (ASR::is_a<ASR::ArrayItem_t>(*target_expr)) {
            target_expr = ASR::down_cast<ASR::ArrayItem_t>(target_expr)->m_v;
        }
        if (ASR::is_a<ASR::Var_t>(*target_expr)) {
            ASR::Variable_t *orig_var = ASR::down_cast<ASR::Variable_t>(
                ASR::down_cast<ASR::Var_t>(target_expr)->m_v);
            type_decl = orig_var->m_type_declaration;
        }
        auto arg_a = b.Variable(fn_symtab, "a", arg_types[0], ASR::intentType::InOut, type_decl);
        args.push_back(al, arg_a);
        LCOMPILERS_ASSERT(arg_types.n >= 2);
        fill_func_arg_sub("source_image", arg_types[1], In);
        if (arg_types.n >= 3) {
            fill_func_arg_sub("stat", arg_types[2], In);
        }
        if (arg_types.n >= 4) {
            fill_func_arg_sub("errmsg", arg_types[3], In);
        }

        ASR::symbol_t *fn_sym = make_ASR_Function_t(
            s2c(al, fn_name),
            fn_symtab,
            dep,
            args,
            body,
            nullptr,
            ASR::abiType::Source,
            ASR::deftypeType::Implementation,
            nullptr
        );
        scope->add_symbol(fn_name, fn_sym);
        return b.SubroutineCall(fn_sym, new_args);
    }

}

namespace Tokenize {

    static inline bool is_deferred_rank1_char_alloc(ASR::expr_t* arg, int expected_kind) {
        if (!arg || !is_allocatable(arg) || !GetCwd::definable_output(arg)) {
            return false;
        }
        ASR::ttype_t* type = expr_type(arg);
        if (!is_character(*type) || extract_n_dims_from_ttype(type) != 1) {
            return false;
        }
        if (extract_kind_from_ttype_t(type) != expected_kind) {
            return false;
        }
        ASR::String_t* str_t = ASR::down_cast<ASR::String_t>(extract_type(type));
        return str_t->m_len_kind == ASR::string_length_kindType::DeferredLength;
    }

    static inline bool is_rank1_int_alloc(ASR::expr_t* arg) {
        if (!arg || !is_allocatable(arg) || !GetCwd::definable_output(arg)) {
            return false;
        }
        ASR::ttype_t* type = expr_type(arg);
        return is_integer(*type) && extract_n_dims_from_ttype(type) == 1;
    }

    static inline void verify_args(const ASR::IntrinsicImpureSubroutine_t& x,
            diag::Diagnostics& diagnostics) {
        const Location& loc = x.base.base.loc;
        require_impl(x.m_overload_id == 0 || x.m_overload_id == 1 || x.m_overload_id == 2,
            "tokenize has invalid overload_id", loc, diagnostics);
        size_t expected_args = (x.m_overload_id == 0) ? 3 : 4;
        require_impl(x.n_args == expected_args,
            "tokenize argument count does not match overload", loc, diagnostics);
        if (x.n_args < expected_args) return;
        ASR::ttype_t* str_type = expr_type(x.m_args[0]);
        ASR::ttype_t* set_type = expr_type(x.m_args[1]);
        require_impl(is_character(*str_type) && !is_array(str_type),
            "tokenize string argument must be a scalar character", loc, diagnostics);
        require_impl(is_character(*set_type) && !is_array(set_type),
            "tokenize set argument must be a scalar character", loc, diagnostics);
        int str_kind = extract_kind_from_ttype_t(str_type);
        require_impl(extract_kind_from_ttype_t(set_type) == str_kind,
            "tokenize set argument must have the same character kind as string",
            loc, diagnostics);
        if (x.m_overload_id == 0 || x.m_overload_id == 1) {
            require_impl(is_deferred_rank1_char_alloc(x.m_args[2], str_kind),
                "tokenize tokens argument must be a rank-1 deferred-length allocatable character array",
                loc, diagnostics);
            if (x.m_overload_id == 1) {
                require_impl(is_deferred_rank1_char_alloc(x.m_args[3], str_kind),
                    "tokenize separator argument must be a rank-1 deferred-length allocatable character array",
                    loc, diagnostics);
            }
        } else {
            require_impl(is_rank1_int_alloc(x.m_args[2]),
                "tokenize first argument must be a rank-1 allocatable integer array",
                loc, diagnostics);
            require_impl(is_rank1_int_alloc(x.m_args[3]),
                "tokenize last argument must be a rank-1 allocatable integer array",
                loc, diagnostics);
        }
    }

    static inline std::string format_arg_type(ASR::expr_t* arg) {
        ASR::ttype_t* type = extract_type(expr_type(arg));
        if (ASR::is_a<ASR::String_t>(*type)) {
            return "character(kind=" +
                std::to_string(extract_kind_from_ttype_t(type)) + ")";
        }
        std::string str = type_to_str_with_kind(type, arg);
        if (ASR::is_a<ASR::StructType_t>(*type) &&
                !is_unlimited_polymorphic_type(type)) {
            return (is_class_type(type) ? "class(" : "type(") + str + ")";
        }
        return str;
    }

    static inline bool check_scalar_char_arg(ASR::expr_t* arg, const std::string& name,
            diag::Diagnostics& diag) {
        ASR::ttype_t* type = expr_type(arg);
        if (!is_character(*type)) {
            diag.add(diag::Diagnostic(
                "`" + name + "` argument of `tokenize` must be of character type, got " +
                format_arg_type(arg),
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("expected character", { arg->base.loc })}));
            return false;
        }
        if (is_array(type)) {
            diag.add(diag::Diagnostic(
                "`" + name + "` argument of `tokenize` must be a scalar",
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("expected scalar character", { arg->base.loc })}));
            return false;
        }
        return true;
    }

    static inline bool check_char_output_arg(ASR::expr_t* arg, const std::string& name,
            int expected_kind, diag::Diagnostics& diag) {
        ASR::ttype_t* type = expr_type(arg);
        if (!is_character(*type)) {
            diag.add(diag::Diagnostic(
                "`" + name + "` argument of `tokenize` must be of character type, got " +
                format_arg_type(arg),
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("expected character", { arg->base.loc })}));
            return false;
        }
        if (!is_allocatable(arg)) {
            diag.add(diag::Diagnostic(
                "`" + name + "` argument of `tokenize` must be allocatable",
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("must be allocatable", { arg->base.loc })}));
            return false;
        }
        if (!GetCwd::definable_output(arg)) {
            diag.add(diag::Diagnostic(
                "`" + name + "` argument of `tokenize` must be definable",
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("not definable", { arg->base.loc })}));
            return false;
        }
        size_t rank = extract_n_dims_from_ttype(type);
        if (rank != 1) {
            diag.add(diag::Diagnostic(
                "`" + name + "` argument of `tokenize` must have rank 1, got rank " +
                std::to_string(rank),
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("expected rank 1", { arg->base.loc })}));
            return false;
        }
        int kind = extract_kind_from_ttype_t(type);
        if (kind != expected_kind) {
            diag.add(diag::Diagnostic(
                "`" + name + "` argument of `tokenize` must have the same character kind as "
                "`string` (expected character(kind=" + std::to_string(expected_kind) +
                "), got character(kind=" + std::to_string(kind) + "))",
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("character kind mismatch", { arg->base.loc })}));
            return false;
        }
        ASR::String_t* str_t = ASR::down_cast<ASR::String_t>(extract_type(type));
        if (str_t->m_len_kind != ASR::string_length_kindType::DeferredLength) {
            diag.add(diag::Diagnostic(
                "`" + name + "` argument of `tokenize` must have deferred character length",
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("must have deferred length character(:)", { arg->base.loc })}));
            return false;
        }
        return true;
    }

    static inline bool check_int_output_arg(ASR::expr_t* arg, const std::string& name,
            diag::Diagnostics& diag) {
        ASR::ttype_t* type = expr_type(arg);
        if (!is_integer(*type)) {
            diag.add(diag::Diagnostic(
                "`" + name + "` argument of `tokenize` must be of integer type, got " +
                format_arg_type(arg),
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("expected integer", { arg->base.loc })}));
            return false;
        }
        if (!is_allocatable(arg)) {
            diag.add(diag::Diagnostic(
                "`" + name + "` argument of `tokenize` must be allocatable",
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("must be allocatable", { arg->base.loc })}));
            return false;
        }
        if (!GetCwd::definable_output(arg)) {
            diag.add(diag::Diagnostic(
                "`" + name + "` argument of `tokenize` must be definable",
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("not definable", { arg->base.loc })}));
            return false;
        }
        size_t rank = extract_n_dims_from_ttype(type);
        if (rank != 1) {
            diag.add(diag::Diagnostic(
                "`" + name + "` argument of `tokenize` must have rank 1, got rank " +
                std::to_string(rank),
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("expected rank 1", { arg->base.loc })}));
            return false;
        }
        return true;
    }

    // args has 6 canonical slots: [string, set, tokens, separator, first, last]
    static inline ASR::asr_t* create_Tokenize(Allocator& al, const Location& loc,
            Vec<ASR::expr_t*>& args, diag::Diagnostics& diag) {
        LCOMPILERS_ASSERT(args.size() == 6);
        if (!check_scalar_char_arg(args[0], "string", diag)) return nullptr;
        if (!check_scalar_char_arg(args[1], "set", diag)) return nullptr;
        int str_kind = extract_kind_from_ttype_t(expr_type(args[0]));
        int set_kind = extract_kind_from_ttype_t(expr_type(args[1]));
        if (set_kind != str_kind) {
            diag.add(diag::Diagnostic(
                "`set` argument of `tokenize` must have the same character kind as `string` "
                "(expected character(kind=" + std::to_string(str_kind) +
                "), got character(kind=" + std::to_string(set_kind) + "))",
                diag::Level::Error, diag::Stage::Semantic,
                {diag::Label("character kind mismatch", { args[1]->base.loc })}));
            return nullptr;
        }

        Vec<ASR::expr_t*> m_args; m_args.reserve(al, 4);
        m_args.push_back(al, args[0]);
        m_args.push_back(al, args[1]);
        int64_t overload_id = 0;

        if (args[4] != nullptr || args[5] != nullptr) {
            if (!check_int_output_arg(args[4], "first", diag)) return nullptr;
            if (!check_int_output_arg(args[5], "last", diag)) return nullptr;
            m_args.push_back(al, args[4]);
            m_args.push_back(al, args[5]);
            overload_id = 2;
        } else {
            if (!check_char_output_arg(args[2], "tokens", str_kind, diag)) return nullptr;
            m_args.push_back(al, args[2]);
            if (args[3] != nullptr) {
                if (!check_char_output_arg(args[3], "separator", str_kind, diag)) return nullptr;
                m_args.push_back(al, args[3]);
                overload_id = 1;
            }
        }

        return ASR::make_IntrinsicImpureSubroutine_t(al, loc,
            static_cast<int64_t>(IntrinsicImpureSubroutines::Tokenize),
            m_args.p, m_args.n, overload_id);
    }

    static inline ASR::stmt_t* instantiate_Tokenize(Allocator &al, const Location &loc,
            SymbolTable *scope, Vec<ASR::ttype_t*>& arg_types,
            Vec<ASR::call_arg_t>& new_args, int64_t overload_id) {
        int char_kind = extract_kind_from_ttype_t(arg_types[0]);
        bool is_form2 = (overload_id == 2);
        bool has_sep = (overload_id == 1);
        int first_kind = is_form2 ? extract_kind_from_ttype_t(arg_types[2]) : 0;
        int last_kind = is_form2 ? extract_kind_from_ttype_t(arg_types[3]) : 0;

        std::string new_name;
        if (!is_form2) {
            new_name = has_sep
                ? "_lcompilers_tokenize_tokens_sep_k" + std::to_string(char_kind)
                : "_lcompilers_tokenize_tokens_k" + std::to_string(char_kind);
        } else {
            new_name = "_lcompilers_tokenize_first_last_k" + std::to_string(char_kind) +
                "_i" + std::to_string(first_kind) + "_i" + std::to_string(last_kind);
        }

        if (ASR::symbol_t* existing = scope->get_symbol(new_name)) {
            ASRBuilder b_call(al, loc);
            return b_call.SubroutineCall(existing, new_args);
        }

        declare_basic_variables(new_name);

        ASR::ttype_t* in_str_type = b.String(nullptr, ASR::AssumedLength,
            ASR::DescriptorString, char_kind);
        fill_func_arg_sub("str", in_str_type, In);
        fill_func_arg_sub("set", in_str_type, In);

        auto make_1d_alloc_type = [&](ASR::ttype_t* elem_type) -> ASR::ttype_t* {
            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            ASR::dimension_t dim;
            dim.loc = loc;
            dim.m_start = nullptr;
            dim.m_length = nullptr;
            dims.push_back(al, dim);
            ASR::ttype_t* arr_type = ASRUtils::TYPE(ASR::make_Array_t(
                al, loc, elem_type, dims.p, dims.n,
                ASR::array_physical_typeType::DescriptorArray,
                ASR::memory_spaceType::Global));
            return ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc, arr_type));
        };

        ASR::ttype_t* first_elem = nullptr;
        ASR::ttype_t* last_elem = nullptr;
        if (!is_form2) {
            ASR::ttype_t* def_char_arr = make_1d_alloc_type(
                b.String(nullptr, ASR::DeferredLength, ASR::DescriptorString, char_kind));
            fill_func_arg_sub("tokens", def_char_arr, InOut);
            if (has_sep) {
                fill_func_arg_sub("separator", def_char_arr, InOut);
            }
        } else {
            first_elem = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, first_kind));
            last_elem = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, last_kind));
            fill_func_arg_sub("first", make_1d_alloc_type(first_elem), InOut);
            fill_func_arg_sub("last", make_1d_alloc_type(last_elem), InOut);
        }

        ASR::expr_t* str_len = declare("str_len", int32, Local);
        ASR::expr_t* set_len = declare("set_len", int32, Local);
        ASR::expr_t* n_tokens = declare("n_tokens", int32, Local);
        ASR::expr_t* n_seps = declare("n_seps", int32, Local);
        ASR::expr_t* i = declare("i", int32, Local);
        ASR::expr_t* j = declare("j", int32, Local);
        ASR::expr_t* tok_idx = declare("tok_idx", int32, Local);
        ASR::expr_t* tok_start = declare("tok_start", int32, Local);
        ASR::expr_t* tok_end = declare("tok_end", int32, Local);
        ASR::expr_t* is_sep = declare("is_sep", logical, Local);
        ASR::expr_t* tok_len = !is_form2 ? declare("tok_len", int32, Local) : nullptr;
        ASR::expr_t* max_len = !is_form2 ? declare("max_len", int32, Local) : nullptr;
        ASR::expr_t* sep_idx = has_sep ? declare("sep_idx", int32, Local) : nullptr;

        auto emit_is_sep_check = [&](std::vector<ASR::stmt_t*>& stmts) {
            stmts.push_back(b.Assignment(is_sep, b.bool_t(false, logical)));
            stmts.push_back(b.Assignment(j, b.i32(1)));
            stmts.push_back(b.While(
                b.And(b.LtE(j, set_len), b.Not(is_sep)), {
                    b.If(b.Eq(b.StringItem(args[0], i), b.StringItem(args[1], j)), {
                        b.Assignment(is_sep, b.bool_t(true, logical))
                    }, {}),
                    b.Assignment(j, b.Add(j, b.i32(1)))
                }));
        };

        // Pass 1: count separators/tokens (and max token length for Form 1)
        body.push_back(al, b.Assignment(str_len, b.StringLen(args[0])));
        body.push_back(al, b.Assignment(set_len, b.StringLen(args[1])));
        body.push_back(al, b.Assignment(n_seps, b.i32(0)));
        if (!is_form2) {
            body.push_back(al, b.Assignment(max_len, b.i32(0)));
        }

        std::vector<ASR::stmt_t*> pass1_nonempty;
        pass1_nonempty.push_back(b.Assignment(tok_start, b.i32(1)));
        pass1_nonempty.push_back(b.Assignment(i, b.i32(1)));
        std::vector<ASR::stmt_t*> pass1_loop_body;
        emit_is_sep_check(pass1_loop_body);
        std::vector<ASR::stmt_t*> pass1_sep_hit;
        pass1_sep_hit.push_back(b.Assignment(n_seps, b.Add(n_seps, b.i32(1))));
        if (!is_form2) {
            pass1_sep_hit.push_back(b.Assignment(tok_len, b.Sub(i, tok_start)));
            pass1_sep_hit.push_back(b.If(b.Gt(tok_len, max_len), {
                b.Assignment(max_len, tok_len)
            }, {}));
        }
        pass1_sep_hit.push_back(b.Assignment(tok_start, b.Add(i, b.i32(1))));
        pass1_loop_body.push_back(b.If(is_sep, pass1_sep_hit, {}));
        pass1_loop_body.push_back(b.Assignment(i, b.Add(i, b.i32(1))));
        pass1_nonempty.push_back(b.While(b.LtE(i, str_len), pass1_loop_body));
        if (!is_form2) {
            pass1_nonempty.push_back(b.Assignment(tok_len,
                b.Add(b.Sub(str_len, tok_start), b.i32(1))));
            pass1_nonempty.push_back(b.If(b.Gt(tok_len, max_len), {
                b.Assignment(max_len, tok_len)
            }, {}));
        }
        pass1_nonempty.push_back(b.Assignment(n_tokens, b.Add(n_seps, b.i32(1))));

        body.push_back(al, b.If(b.Eq(str_len, b.i32(0)), {
            b.Assignment(n_tokens, b.i32(0))
        }, pass1_nonempty));

        // Deallocate any previously allocated INTENT(OUT) outputs and allocate fresh
        auto dealloc_if_alloc = [&](ASR::expr_t* var) {
            Vec<ASR::expr_t*> a_args; a_args.reserve(al, 1);
            a_args.push_back(al, var);
            ASR::expr_t* is_alloc = ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(
                al, loc, static_cast<int64_t>(IntrinsicImpureFunctions::Allocated),
                a_args.p, a_args.n, 0, logical, nullptr));
            Vec<ASR::expr_t*> d_args; d_args.reserve(al, 1);
            d_args.push_back(al, var);
            ASR::stmt_t* dealloc = ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
                al, loc, d_args.p, d_args.n, nullptr, nullptr));
            body.push_back(al, b.If(is_alloc, {dealloc}, {}));
        };

        auto alloc_1d = [&](ASR::expr_t* var, ASR::expr_t* extent, ASR::expr_t* char_len) {
            Vec<ASR::dimension_t> alloc_dims; alloc_dims.reserve(al, 1);
            ASR::dimension_t dim;
            dim.loc = loc;
            dim.m_start = b.i32(1);
            dim.m_length = extent;
            alloc_dims.push_back(al, dim);
            Vec<ASR::alloc_arg_t> alloc_args; alloc_args.reserve(al, 1);
            ASR::alloc_arg_t alloc_arg;
            alloc_arg.loc = loc;
            alloc_arg.m_a = var;
            alloc_arg.m_dims = alloc_dims.p;
            alloc_arg.n_dims = alloc_dims.n;
            alloc_arg.m_type = char_len
                ? b.String(char_len, ASR::ExpressionLength, ASR::DescriptorString, char_kind)
                : nullptr;
            alloc_arg.m_len_expr = char_len;
            alloc_arg.m_sym_subclass = nullptr;
            alloc_arg.m_codims = nullptr;
            alloc_arg.n_codims = 0;
            alloc_args.push_back(al, alloc_arg);
            body.push_back(al, ASRUtils::STMT(ASR::make_Allocate_t(
                al, loc, alloc_args.p, 1, nullptr, nullptr, nullptr)));
        };

        if (!is_form2) {
            dealloc_if_alloc(args[2]);
            alloc_1d(args[2], n_tokens, max_len);
            if (has_sep) {
                dealloc_if_alloc(args[3]);
                alloc_1d(args[3], n_seps, b.i32(1));
            }
        } else {
            dealloc_if_alloc(args[2]);
            alloc_1d(args[2], n_tokens, nullptr);
            dealloc_if_alloc(args[3]);
            alloc_1d(args[3], n_tokens, nullptr);
        }

        // Pass 2: populate allocated outputs when str_len > 0
        auto emit_store_token = [&](std::vector<ASR::stmt_t*>& stmts) {
            if (!is_form2) {
                ASR::expr_t* empty_str = b.StringConstant("",
                    b.String(b.i32(0), ASR::ExpressionLength, ASR::DescriptorString, char_kind));
                stmts.push_back(b.If(b.Gt(max_len, b.i32(0)), {
                    b.If(b.LtE(tok_start, tok_end), {
                        b.Assignment(b.ArrayItem_01(args[2], {tok_idx}),
                            b.StringSection(args[0], tok_start, tok_end))
                    }, {
                        b.Assignment(b.ArrayItem_01(args[2], {tok_idx}), empty_str)
                    })
                }, {}));
            } else {
                ASR::expr_t* first_val = CastingUtil::perform_casting(tok_start, first_elem, al, loc);
                ASR::expr_t* last_val = CastingUtil::perform_casting(tok_end, last_elem, al, loc);
                stmts.push_back(b.Assignment(b.ArrayItem_01(args[2], {tok_idx}), first_val));
                stmts.push_back(b.Assignment(b.ArrayItem_01(args[3], {tok_idx}), last_val));
            }
        };

        std::vector<ASR::stmt_t*> pass2_body;
        pass2_body.push_back(b.Assignment(tok_idx, b.i32(1)));
        if (has_sep) {
            pass2_body.push_back(b.Assignment(sep_idx, b.i32(1)));
        }
        pass2_body.push_back(b.Assignment(tok_start, b.i32(1)));
        pass2_body.push_back(b.Assignment(i, b.i32(1)));

        std::vector<ASR::stmt_t*> pass2_loop_body;
        emit_is_sep_check(pass2_loop_body);
        std::vector<ASR::stmt_t*> pass2_sep_hit;
        pass2_sep_hit.push_back(b.Assignment(tok_end, b.Sub(i, b.i32(1))));
        emit_store_token(pass2_sep_hit);
        if (has_sep) {
            pass2_sep_hit.push_back(b.Assignment(
                b.ArrayItem_01(args[3], {sep_idx}), b.StringItem(args[0], i)));
            pass2_sep_hit.push_back(b.Assignment(sep_idx, b.Add(sep_idx, b.i32(1))));
        }
        pass2_sep_hit.push_back(b.Assignment(tok_idx, b.Add(tok_idx, b.i32(1))));
        pass2_sep_hit.push_back(b.Assignment(tok_start, b.Add(i, b.i32(1))));
        pass2_loop_body.push_back(b.If(is_sep, pass2_sep_hit, {}));
        pass2_loop_body.push_back(b.Assignment(i, b.Add(i, b.i32(1))));
        pass2_body.push_back(b.While(b.LtE(i, str_len), pass2_loop_body));

        pass2_body.push_back(b.Assignment(tok_end, str_len));
        emit_store_token(pass2_body);

        body.push_back(al, b.If(b.Gt(str_len, b.i32(0)), pass2_body, {}));

        ASR::symbol_t* fn_sym = make_ASR_Function_t(fn_name, fn_symtab, dep, args,
            body, nullptr, ASR::abiType::Source, ASR::deftypeType::Implementation, nullptr);
        scope->add_symbol(fn_name, fn_sym);
        return b.SubroutineCall(fn_sym, new_args);
    }

} // namespace Tokenize

} // namespace LCompilers::ASRUtils

#endif // LIBASR_PASS_INTRINSIC_SUBROUTINES_H
