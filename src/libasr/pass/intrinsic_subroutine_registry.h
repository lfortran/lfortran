#ifndef LFORTRAN_PASS_INTRINSIC_SUBROUTINE_REGISTRY_H
#define LFORTRAN_PASS_INTRINSIC_SUBROUTINE_REGISTRY_H

// #include <libasr/pass/intrinsic_function_registry_util.h>
#include <libasr/pass/intrinsic_subroutines.h>

#include <cmath>
#include <string>
#include <tuple>

namespace LCompilers {

namespace ASRUtils {

#define INTRINSIC_SUBROUTINE_NAME_CASE(X)                                                  \
    case (static_cast<int64_t>(ASRUtils::IntrinsicImpureSubroutines::X)) : {   \
        return #X;                                                              \
    }

inline std::string get_intrinsic_subroutine_name(int64_t x) {
    switch (x) {
        INTRINSIC_SUBROUTINE_NAME_CASE(RandomNumber)
        INTRINSIC_SUBROUTINE_NAME_CASE(RandomInit)
        INTRINSIC_SUBROUTINE_NAME_CASE(RandomSeed)
        INTRINSIC_SUBROUTINE_NAME_CASE(GetCommand)
        INTRINSIC_SUBROUTINE_NAME_CASE(GetCommandArgument)
        INTRINSIC_SUBROUTINE_NAME_CASE(GetCwd)
        INTRINSIC_SUBROUTINE_NAME_CASE(GetEnvironmentVariable)
        INTRINSIC_SUBROUTINE_NAME_CASE(ExecuteCommandLine)
        INTRINSIC_SUBROUTINE_NAME_CASE(CpuTime)
        INTRINSIC_SUBROUTINE_NAME_CASE(Srand)
        INTRINSIC_SUBROUTINE_NAME_CASE(SystemClock)
        INTRINSIC_SUBROUTINE_NAME_CASE(DateAndTime)
        INTRINSIC_SUBROUTINE_NAME_CASE(MoveAlloc)
        INTRINSIC_SUBROUTINE_NAME_CASE(Mvbits)
        INTRINSIC_SUBROUTINE_NAME_CASE(Abort)
        INTRINSIC_SUBROUTINE_NAME_CASE(System)
        INTRINSIC_SUBROUTINE_NAME_CASE(Sleep)
        INTRINSIC_SUBROUTINE_NAME_CASE(CoSum)
        INTRINSIC_SUBROUTINE_NAME_CASE(CoMax)
        INTRINSIC_SUBROUTINE_NAME_CASE(CoMin)
        INTRINSIC_SUBROUTINE_NAME_CASE(CoBroadcast)
        INTRINSIC_SUBROUTINE_NAME_CASE(Exit)
        INTRINSIC_SUBROUTINE_NAME_CASE(Pause)
        INTRINSIC_SUBROUTINE_NAME_CASE(Chdir)
        INTRINSIC_SUBROUTINE_NAME_CASE(Rename)
        INTRINSIC_SUBROUTINE_NAME_CASE(Etime)
        INTRINSIC_SUBROUTINE_NAME_CASE(GetLog)
        INTRINSIC_SUBROUTINE_NAME_CASE(Itime)
        INTRINSIC_SUBROUTINE_NAME_CASE(FDate)
        INTRINSIC_SUBROUTINE_NAME_CASE(HostNm)
        INTRINSIC_SUBROUTINE_NAME_CASE(Tokenize)
        INTRINSIC_SUBROUTINE_NAME_CASE(AtomicDefine)
        INTRINSIC_SUBROUTINE_NAME_CASE(AtomicRef)
        INTRINSIC_SUBROUTINE_NAME_CASE(AtomicAdd)
        INTRINSIC_SUBROUTINE_NAME_CASE(AtomicAnd)
        INTRINSIC_SUBROUTINE_NAME_CASE(AtomicOr)
        INTRINSIC_SUBROUTINE_NAME_CASE(AtomicXor)
        INTRINSIC_SUBROUTINE_NAME_CASE(AtomicFetchAdd)
        INTRINSIC_SUBROUTINE_NAME_CASE(AtomicFetchAnd)
        INTRINSIC_SUBROUTINE_NAME_CASE(AtomicFetchOr)
        INTRINSIC_SUBROUTINE_NAME_CASE(AtomicFetchXor)
        default : {
            throw LCompilersException("pickle: intrinsic_id not implemented");
        }
    }
}

/************************* Intrinsic Impure Subroutine **************************/

namespace IntrinsicImpureSubroutineRegistry {

    inline const std::map<int64_t,
        std::tuple<impl_subroutine,
                   verify_subroutine>>& get_intrinsic_subroutine_by_id_db() {
        static const std::map<int64_t,
            std::tuple<impl_subroutine,
                       verify_subroutine>> intrinsic_subroutine_by_id_db = {
        {static_cast<int64_t>(IntrinsicImpureSubroutines::RandomNumber),
            {&RandomNumber::instantiate_RandomNumber, &RandomNumber::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::RandomInit),
            {&RandomInit::instantiate_RandomInit, &RandomInit::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::RandomSeed),
            {&RandomSeed::instantiate_RandomSeed, &RandomSeed::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::Srand),
            {&Srand::instantiate_Srand, &Srand::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::GetCommand),
            {&GetCommand::instantiate_GetCommand, &GetCommand::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::GetCwd),
            {&GetCwd::instantiate_GetCwdSubroutine, &GetCwd::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::GetCommandArgument),
            {&GetCommandArgument::instantiate_GetCommandArgument, &GetCommandArgument::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::SystemClock),
            {&SystemClock::instantiate_SystemClock, &SystemClock::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::DateAndTime),
            {&DateAndTime::instantiate_DateAndTime, &DateAndTime::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::GetEnvironmentVariable),
            {&GetEnvironmentVariable::instantiate_GetEnvironmentVariable, &GetEnvironmentVariable::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::ExecuteCommandLine),
            {&ExecuteCommandLine::instantiate_ExecuteCommandLine, &ExecuteCommandLine::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::CpuTime),
            {&CpuTime::instantiate_CpuTime, &CpuTime::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::MoveAlloc),
            {&MoveAlloc::instantiate_MoveAlloc, &MoveAlloc::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::Abort),
            {&Abort::instantiate_Abort, &Abort::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::Mvbits),
            {&Mvbits::instantiate_Mvbits, &Mvbits::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::System),
            {&System::instantiate_System, &System::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::Sleep),
            {&Sleep::instantiate_Sleep, &Sleep::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::CoSum),
            {&CoSum::instantiate_CoSum, &CoSum::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::CoMax),
            {&CoMax::instantiate_CoMax, &CoMax::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::CoMin),
            {&CoMin::instantiate_CoMin, &CoMin::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::CoBroadcast),
            {&CoBroadcast::instantiate_CoBroadcast, &CoBroadcast::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::Exit),
            {&Exit::instantiate_Exit, &Exit::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::Pause),
            {&Pause::instantiate_Pause, &Pause::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::Chdir),
            {&Chdir::instantiate_Chdir, &Chdir::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::Rename),
            {&Rename::instantiate_Rename, &Rename::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::Etime),
            {&Etime::instantiate_EtimeSubroutine, &Etime::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::GetLog),
            {&GetLog::instantiate_GetLog, &GetLog::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::Itime),
            {&Itime::instantiate_Itime, &Itime::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::FDate),
            {&FDate::instantiate_FDateSubroutine, &FDate::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::HostNm),
            {&HostNm::instantiate_HostNmSubroutine, &HostNm::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::Tokenize),
            {&Tokenize::instantiate_Tokenize, &Tokenize::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::AtomicDefine),
            {&AtomicDefine::instantiate_AtomicDefine, &AtomicDefine::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::AtomicRef),
            {&AtomicRef::instantiate_AtomicRef, &AtomicRef::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::AtomicAdd),
            {&AtomicAdd::instantiate_AtomicAdd, &AtomicAdd::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::AtomicAnd),
            {&AtomicAnd::instantiate_AtomicAnd, &AtomicAnd::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::AtomicOr),
            {&AtomicOr::instantiate_AtomicOr, &AtomicOr::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::AtomicXor),
            {&AtomicXor::instantiate_AtomicXor, &AtomicXor::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::AtomicFetchAdd),
            {&AtomicFetchAdd::instantiate_AtomicFetchAdd, &AtomicFetchAdd::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::AtomicFetchAnd),
            {&AtomicFetchAnd::instantiate_AtomicFetchAnd, &AtomicFetchAnd::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::AtomicFetchOr),
            {&AtomicFetchOr::instantiate_AtomicFetchOr, &AtomicFetchOr::verify_args}},
        {static_cast<int64_t>(IntrinsicImpureSubroutines::AtomicFetchXor),
            {&AtomicFetchXor::instantiate_AtomicFetchXor, &AtomicFetchXor::verify_args}},
        };
        return intrinsic_subroutine_by_id_db;
    }

    inline const std::map<std::string,
        create_intrinsic_subroutine>& get_intrinsic_subroutine_by_name_db() {
        static const std::map<std::string,
            create_intrinsic_subroutine> intrinsic_subroutine_by_name_db = {
                {"random_number", &RandomNumber::create_RandomNumber},
                {"random_init", &RandomInit::create_RandomInit},
                {"random_seed", &RandomSeed::create_RandomSeed},
                {"srand", &Srand::create_Srand},
                {"get_command", &GetCommand::create_GetCommand},
                {"get_command_argument", &GetCommandArgument::create_GetCommandArgument},
                // Legacy F77 alias for get_command_argument.
                {"getarg", &GetCommandArgument::create_GetCommandArgument},
                {"getcwd", &GetCwd::create_GetCwdSubroutine},
                {"chdir", &Chdir::create_Chdir},
                {"rename", &Rename::create_Rename},
                {"etime", &Etime::create_EtimeSubroutine},
                {"getlog", &GetLog::create_GetLog},
                {"itime", &Itime::create_Itime},
                {"fdate", &FDate::create_FDateSubroutine},
                {"hostnm", &HostNm::create_HostNmSubroutine},
                {"system_clock", &SystemClock::create_SystemClock},
                {"get_environment_variable", &GetEnvironmentVariable::create_GetEnvironmentVariable},
                // GNU/g77 extension alias for get_environment_variable(name, value).
                {"getenv", &GetEnvironmentVariable::create_GetEnv},
                {"execute_command_line", &ExecuteCommandLine::create_ExecuteCommandLine},
                {"cpu_time", &CpuTime::create_CpuTime},
                {"date_and_time", &DateAndTime::create_DateAndTime},
                {"move_alloc", &MoveAlloc::create_MoveAlloc},
                {"mvbits", &Mvbits::create_Mvbits},
                {"abort", &Abort::create_Abort},
                {"system", &System::create_System},
                {"sleep", &Sleep::create_Sleep},
                {"co_sum", &CoSum::create_CoSum},
                {"co_max", &CoMax::create_CoMax},
                {"co_min", &CoMin::create_CoMin},
                {"co_broadcast", &CoBroadcast::create_CoBroadcast},
                {"exit", &Exit::create_Exit},
                {"tokenize", &Tokenize::create_Tokenize},
                {"atomic_define", &AtomicDefine::create_AtomicDefine},
                {"atomic_ref", &AtomicRef::create_AtomicRef},
                {"atomic_add", &AtomicAdd::create_AtomicAdd},
                {"atomic_and", &AtomicAnd::create_AtomicAnd},
                {"atomic_or", &AtomicOr::create_AtomicOr},
                {"atomic_xor", &AtomicXor::create_AtomicXor},
                {"atomic_fetch_add", &AtomicFetchAdd::create_AtomicFetchAdd},
                {"atomic_fetch_and", &AtomicFetchAnd::create_AtomicFetchAnd},
                {"atomic_fetch_or", &AtomicFetchOr::create_AtomicFetchOr},
                {"atomic_fetch_xor", &AtomicFetchXor::create_AtomicFetchXor},
        };
        return intrinsic_subroutine_by_name_db;
    }

    static inline bool is_intrinsic_subroutine(const std::string& name) {
        return get_intrinsic_subroutine_by_name_db().find(name) != get_intrinsic_subroutine_by_name_db().end();
    }

    static inline bool is_intrinsic_subroutine(int64_t id) {
        return get_intrinsic_subroutine_by_id_db().find(id) != get_intrinsic_subroutine_by_id_db().end();
    }

    static inline create_intrinsic_subroutine get_create_subroutine(const std::string& name) {
        return  get_intrinsic_subroutine_by_name_db().at(name);
    }

    static inline verify_subroutine get_verify_subroutine(int64_t id) {
        return std::get<1>(get_intrinsic_subroutine_by_id_db().at(id));
    }

    static inline impl_subroutine get_instantiate_subroutine(int64_t id) {
        if( get_intrinsic_subroutine_by_id_db().find(id) == get_intrinsic_subroutine_by_id_db().end() ) {
            return nullptr;
        }
        return std::get<0>(get_intrinsic_subroutine_by_id_db().at(id));
    }

    inline std::string get_intrinsic_subroutine_name_from_registry(int64_t id) {
        // Use switch statement instead of lazy map for zero runtime overhead
        return ASRUtils::get_intrinsic_subroutine_name(static_cast<int>(id));
    }

    // Whether `x` never defines its argument `x.m_args[i]`, because the
    // argument is `intent(in)`. The positions are those of `x.m_args`, which
    // some `create_*` functions compact by leaving absent optional arguments
    // out. Where a position does not say which argument it holds, the
    // argument is assumed to be defined.
    static inline bool is_intent_in_argument(
            const ASR::IntrinsicImpureSubroutine_t& x, size_t i) {
        switch (static_cast<IntrinsicImpureSubroutines>(x.m_sub_intrinsic_id)) {
            case IntrinsicImpureSubroutines::RandomInit:
            case IntrinsicImpureSubroutines::Srand:
            case IntrinsicImpureSubroutines::Abort:
            case IntrinsicImpureSubroutines::System:
            case IntrinsicImpureSubroutines::Sleep:
            case IntrinsicImpureSubroutines::Exit:
            case IntrinsicImpureSubroutines::Pause:
                return true;
            case IntrinsicImpureSubroutines::Chdir:
                // name, [status]
                return i == 0;
            case IntrinsicImpureSubroutines::Rename:
                // path1, path2, [status]
                return i <= 1;
            case IntrinsicImpureSubroutines::RandomSeed:
                // size, put, get
                return i == 1;
            case IntrinsicImpureSubroutines::GetCommandArgument:
                // number, [value], [length], [status]
                return i == 0;
            case IntrinsicImpureSubroutines::GetEnvironmentVariable:
                // name, [value], [length], [status], [trim_name]
                return i == 0 ||
                    ((x.m_overload_id & (1 << 3)) != 0 && i + 1 == x.n_args);
            case IntrinsicImpureSubroutines::ExecuteCommandLine:
                // command, wait, [exitstat], [cmdstat], [cmdmsg]
                return i <= 1;
            case IntrinsicImpureSubroutines::Mvbits:
                // from, frompos, len, to, topos
                return i != 3;
            case IntrinsicImpureSubroutines::CoBroadcast:
                // a, source_image, [stat], [errmsg]
                return i == 1;
            case IntrinsicImpureSubroutines::Tokenize:
                // string, set, tokens [, separator]  or  string, set, first, last
                return i <= 1;
            default:
                return false;
        }
    }

} // namespace IntrinsicImpureSubroutineRegistry

} // namespace ASRUtils

} // namespace LCompilers

#endif // LFORTRAN_PASS_INTRINSIC_SUBROUTINE_REGISTRY_H
