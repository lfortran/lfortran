#ifndef LIBASR_PASS_PARALLEL_REDUCTION_H
#define LIBASR_PASS_PARALLEL_REDUCTION_H

#include <cstdint>

#include <libasr/asr.h>
#include <libasr/asr_utils.h>

namespace LCompilers {

// The reductions of a parallel loop, for every consumer of it.
//
// A reduction is lowered as one accumulator per thread plus a fold of the
// accumulators into the variable. Both halves are written from the two
// functions below, so the value a thread starts from, the way it accumulates
// and the way the accumulators are folded cannot describe different
// operators, and the host threads and a device cannot disagree about them.
// Both are functions of the operator and the type alone, so nothing about a
// reduction is recorded in the ASR.

// Whether two accumulators are folded by comparing them rather than by
// combining them with an operator. MIN and MAX are the two that are.
inline bool parallel_reduction_folds_by_compare(ASR::reduction_opType op) {
    return op == ASR::reduction_opType::ReduceMIN
        || op == ASR::reduction_opType::ReduceMAX;
}

// The operator two accumulators are folded with.
inline ASR::binopType parallel_reduction_fold_binop(
        ASR::reduction_opType op) {
    switch (op) {
        case ASR::reduction_opType::ReduceAdd:
        case ASR::reduction_opType::ReduceSub:
            // Each thread accumulated its own run of subtractions, so the
            // runs are added: (a-x)+(b-y) is what (a+b)-(x+y) means here.
            return ASR::binopType::Add;
        case ASR::reduction_opType::ReduceMul:
            return ASR::binopType::Mul;
        case ASR::reduction_opType::ReduceIAND:
            return ASR::binopType::BitAnd;
        case ASR::reduction_opType::ReduceIOR:
            return ASR::binopType::BitOr;
        case ASR::reduction_opType::ReduceIEOR:
            return ASR::binopType::BitXor;
        default:
            break;
    }
    LCOMPILERS_ASSERT(false);
    return ASR::binopType::Add;
}

// The statement that combines the accumulator `other` into `target`, both
// scalars of the reduction's type `type`: a thread combines its accumulator
// into the variable (or into a slot that is folded into the variable later)
// with it. MIN and MAX keep whichever of the two they are named for; the
// logical operators and the others combine the two. Each operator is
// associative, so the runs the threads accumulated combine in any grouping.
inline ASR::stmt_t* parallel_reduction_combine(Allocator &al,
        const Location &loc, ASR::reduction_opType op, ASR::expr_t *target,
        ASR::expr_t *other, ASR::ttype_t *type) {
    type = ASRUtils::type_get_past_array(
        ASRUtils::type_get_past_allocatable_pointer(type));
    if (parallel_reduction_folds_by_compare(op)) {
        Vec<ASR::stmt_t*> keep;
        keep.reserve(al, 1);
        keep.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(al, loc,
            target, other, nullptr, false, false, false, false)));
        return ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
            ASRUtils::EXPR(ASRUtils::make_Cmpop_util(al, loc,
                op == ASR::reduction_opType::ReduceMIN
                    ? ASR::cmpopType::Lt : ASR::cmpopType::Gt,
                other, target, ASRUtils::duplicate_type(al, type))),
            keep.p, keep.n, nullptr, 0));
    }
    auto combine_logically = [&](ASR::logicalbinopType lop) {
        return ASRUtils::EXPR(ASR::make_LogicalBinOp_t(al, loc, target, lop,
            other, ASRUtils::duplicate_type(al, type), nullptr));
    };
    ASR::expr_t *value;
    switch (op) {
        case ASR::reduction_opType::ReduceAND:
            value = combine_logically(ASR::logicalbinopType::And);
            break;
        case ASR::reduction_opType::ReduceOR:
            value = combine_logically(ASR::logicalbinopType::Or);
            break;
        case ASR::reduction_opType::ReduceEQV:
            value = combine_logically(ASR::logicalbinopType::Eqv);
            break;
        case ASR::reduction_opType::ReduceNEQV:
            value = combine_logically(ASR::logicalbinopType::NEqv);
            break;
        default:
            value = ASRUtils::EXPR(ASRUtils::make_Binop_util(al, loc,
                parallel_reduction_fold_binop(op), target, other,
                ASRUtils::duplicate_type(al, type)));
            break;
    }
    return ASRUtils::STMT(ASR::make_Assignment_t(al, loc, target, value,
        nullptr, false, false, false, false));
}

// The value a thread's accumulator starts from: the one that leaves the
// result unchanged when folded in, so a thread whose body never reached
// the accumulator contributes nothing. `type` is the type of the reduction
// variable; the identity has its element type.
inline ASR::expr_t* parallel_reduction_identity(Allocator &al,
        const Location &loc, ASR::reduction_opType op, ASR::ttype_t *type) {
    ASR::ttype_t *t = ASRUtils::type_get_past_array(
        ASRUtils::type_get_past_allocatable_pointer(type));
    const bool is_real = ASR::is_a<ASR::Real_t>(*t);
    const bool is_complex = ASR::is_a<ASR::Complex_t>(*t);
    const int kind = ASRUtils::extract_kind_from_ttype_t(t);
    auto whole = [&](int64_t v) {
        return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, v,
            ASRUtils::duplicate_type(al, t),
            ASR::integerbozType::Decimal));
    };
    auto fraction = [&](double v) {
        return ASRUtils::EXPR(ASR::make_RealConstant_t(al, loc, v,
            ASRUtils::duplicate_type(al, t)));
    };
    auto truth = [&](bool v) {
        return ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc, v,
            ASRUtils::duplicate_type(al, t)));
    };
    // The identity of an arithmetic operator: `v` in the type of the
    // accumulator.
    auto number = [&](double v) {
        if (is_complex) {
            return ASRUtils::EXPR(ASR::make_ComplexConstant_t(al, loc, v,
                0.0, ASRUtils::duplicate_type(al, t)));
        }
        return is_real ? fraction(v) : whole(static_cast<int64_t>(v));
    };
    // The largest integer of the accumulator's kind; the smallest is one
    // below its negation.
    auto int_max = [&]() -> int64_t {
        LCOMPILERS_ASSERT(kind == 1 || kind == 2 || kind == 4 || kind == 8);
        return kind == 1 ? INT8_MAX : kind == 2 ? INT16_MAX
            : kind == 4 ? INT32_MAX : INT64_MAX;
    };
    switch (op) {
        case ASR::reduction_opType::ReduceAdd:
        case ASR::reduction_opType::ReduceSub:
            return number(0.0);
        case ASR::reduction_opType::ReduceIOR:
        case ASR::reduction_opType::ReduceIEOR:
            return whole(0);
        case ASR::reduction_opType::ReduceMul:
            return number(1.0);
        case ASR::reduction_opType::ReduceIAND:
            // Every bit set, so folding with AND keeps what it is folded
            // into.
            return whole(-1);
        case ASR::reduction_opType::ReduceMIN:
            if (is_real) {
                return fraction(kind == 8 ? 1.7976931348623157e308
                                          : 3.40282347e38);
            }
            return whole(int_max());
        case ASR::reduction_opType::ReduceMAX:
            if (is_real) {
                return fraction(kind == 8 ? -1.7976931348623157e308
                                          : -3.40282347e38);
            }
            return whole(-int_max() - 1);
        case ASR::reduction_opType::ReduceAND:
        case ASR::reduction_opType::ReduceEQV:
            // `x .eqv. .true.` is `x`, as `x .and. .true.` is.
            return truth(true);
        case ASR::reduction_opType::ReduceOR:
        case ASR::reduction_opType::ReduceNEQV:
            return truth(false);
    }
    LCOMPILERS_ASSERT(false);
    return nullptr;
}

} // namespace LCompilers

#endif // LIBASR_PASS_PARALLEL_REDUCTION_H
