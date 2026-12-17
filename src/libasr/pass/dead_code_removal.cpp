#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/dead_code_removal.h>
#include <libasr/pass/pass_utils.h>


namespace LCompilers {

using ASR::down_cast;
using ASR::is_a;

namespace {

class SideEffectChecker : public ASR::BaseWalkVisitor<SideEffectChecker> {
public:
    bool has_side_effect = false;
    // Whether every FunctionCall counts as a side effect, pure or not: a
    // pure function may still execute error stop. An intrinsic function
    // that is a node of its own is not a FunctionCall.
    bool calls_have_effects = false;

    void visit_ttype(const ASR::ttype_t& /*x*/) {}

    void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t& /*x*/) {
        has_side_effect = true;
    }

    void visit_NamedExpr(const ASR::NamedExpr_t& /*x*/) {
        has_side_effect = true;
    }

    void visit_DictPop(const ASR::DictPop_t& /*x*/) {
        has_side_effect = true;
    }

    void visit_SetPop(const ASR::SetPop_t& /*x*/) {
        has_side_effect = true;
    }

    void visit_CoarrayRef(const ASR::CoarrayRef_t& /*x*/) {
        has_side_effect = true;
    }

    void visit_GpuAtomicFetchAdd(const ASR::GpuAtomicFetchAdd_t& /*x*/) {
        has_side_effect = true;
    }

    void visit_GpuLaneBroadcast(const ASR::GpuLaneBroadcast_t& /*x*/) {
        has_side_effect = true;
    }

    void visit_GpuLaneReduce(const ASR::GpuLaneReduce_t& /*x*/) {
        has_side_effect = true;
    }

    void visit_StringFormat(const ASR::StringFormat_t& x) {
        if (x.n_dtio_bindings > 0) {
            has_side_effect = true;
            return;
        }
        ASR::BaseWalkVisitor<SideEffectChecker>::visit_StringFormat(x);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        if (calls_have_effects) {
            has_side_effect = true;
            return;
        }
        const ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(x.m_name);
        if (!ASR::is_a<ASR::Function_t>(*sym)) {
            has_side_effect = true;
            return;
        }
        const ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(sym);
        const ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(fn);
        if (!ft->m_pure) {
            has_side_effect = true;
            return;
        }
        if (x.m_dt != nullptr) {
            if (ASRUtils::is_class_type(ASRUtils::expr_type(x.m_dt))) {
                has_side_effect = true;
                return;
            }
            visit_expr(*x.m_dt);
            if (has_side_effect) return;
        }
        for (size_t i = 0; i < x.n_args; i++) {
            if (x.m_args[i].m_value != nullptr) {
                visit_expr(*x.m_args[i].m_value);
                if (has_side_effect) return;
            }
        }
    }

    void visit_OverloadedCompare(const ASR::OverloadedCompare_t& x) {
        if (x.m_overloaded == nullptr) {
            has_side_effect = true;
            return;
        }
        visit_expr(*x.m_overloaded);
    }

    void visit_OverloadedBinOp(const ASR::OverloadedBinOp_t& x) {
        if (x.m_overloaded == nullptr) {
            has_side_effect = true;
            return;
        }
        visit_expr(*x.m_overloaded);
    }

    void visit_OverloadedBoolOp(const ASR::OverloadedBoolOp_t& x) {
        if (x.m_overloaded == nullptr) {
            has_side_effect = true;
            return;
        }
        visit_expr(*x.m_overloaded);
    }

    void visit_OverloadedUnaryMinus(const ASR::OverloadedUnaryMinus_t& x) {
        if (x.m_overloaded == nullptr) {
            has_side_effect = true;
            return;
        }
        visit_expr(*x.m_overloaded);
    }

    void visit_OverloadedStringConcat(const ASR::OverloadedStringConcat_t& x) {
        if (x.m_overloaded == nullptr) {
            has_side_effect = true;
            return;
        }
        visit_expr(*x.m_overloaded);
    }
};

bool is_side_effect_free(ASR::expr_t* expr, bool calls_have_effects=false) {
    if (expr == nullptr) return true;
    SideEffectChecker checker;
    checker.calls_have_effects = calls_have_effects;
    checker.visit_expr(*expr);
    return !checker.has_side_effect;
}

bool try_eval_const_bool(ASR::expr_t* expr, bool& out,
        bool calls_have_effects=false) {
    if (expr == nullptr) return false;
    // An expression with a compile-time value, such as size(f(k)) == 3,
    // may still call a function when it is evaluated.
    if (calls_have_effects && !is_side_effect_free(expr, true)) return false;
    ASR::expr_t* val = ASRUtils::expr_value(expr);
    if (ASRUtils::is_value_constant(val, out)) {
        return true;
    }
    if (ASR::is_a<ASR::LogicalNot_t>(*expr)) {
        bool inner = false;
        if (try_eval_const_bool(ASR::down_cast<ASR::LogicalNot_t>(expr)->m_arg, inner,
                calls_have_effects)) {
            out = !inner;
            return true;
        }
        return false;
    }
    if (ASR::is_a<ASR::LogicalBinOp_t>(*expr)) {
        ASR::LogicalBinOp_t* binop = ASR::down_cast<ASR::LogicalBinOp_t>(expr);
        bool lv = false, rv = false;
        bool lc = try_eval_const_bool(binop->m_left, lv, calls_have_effects);
        bool rc = try_eval_const_bool(binop->m_right, rv, calls_have_effects);
        if (binop->m_op == ASR::logicalbinopType::And) {
            if (lc && rc) {
                out = lv && rv;
                return true;
            }
            if (lc && !lv && is_side_effect_free(binop->m_right, calls_have_effects)) {
                out = false;
                return true;
            }
            if (rc && !rv && is_side_effect_free(binop->m_left, calls_have_effects)) {
                out = false;
                return true;
            }
        } else if (binop->m_op == ASR::logicalbinopType::Or) {
            if (lc && rc) {
                out = lv || rv;
                return true;
            }
            if (lc && lv && is_side_effect_free(binop->m_right, calls_have_effects)) {
                out = true;
                return true;
            }
            if (rc && rv && is_side_effect_free(binop->m_left, calls_have_effects)) {
                out = true;
                return true;
            }
        }
    }
    return false;
}

bool is_struct_or_class_type(ASR::ttype_t* type) {
    if (type == nullptr) return false;
    ASR::ttype_t* base = ASRUtils::extract_type(type);
    return ASR::is_a<ASR::StructType_t>(*base) || ASRUtils::is_class_type(base);
}

bool is_noop_subroutine_call(const ASR::SubroutineCall_t& x) {
    const ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(x.m_name);
    if (!ASR::is_a<ASR::Function_t>(*sym)) {
        return false;
    }
    const ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(sym);
    const ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(fn);
    if (ft->m_abi != ASR::abiType::Source ||
        ft->m_deftype != ASR::deftypeType::Implementation ||
        ft->m_is_restriction ||
        ft->m_bindc_name != nullptr ||
        fn->m_return_var != nullptr) {
        return false;
    }
    for (size_t i = 0; i < fn->n_body; i++) {
        if (!ASR::is_a<ASR::Return_t>(*fn->m_body[i])) {
            return false;
        }
    }
    if (x.m_dt != nullptr) {
        if (ASRUtils::is_class_type(ASRUtils::expr_type(x.m_dt)) ||
            !is_side_effect_free(x.m_dt)) {
            return false;
        }
    }
    for (auto& item : fn->m_symtab->get_scope()) {
        if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
        const ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(item.second);
        // An intent(out) dummy deallocates allocatable actuals or
        // finalizes/default-initializes derived-type actuals on entry.
        if (v->m_intent == ASR::intentType::Out) {
            return false;
        }
        if (v->m_value_attr && is_struct_or_class_type(v->m_type)) {
            return false;
        }
        if (v->m_intent == ASR::intentType::Local &&
            v->m_storage != ASR::storage_typeType::Parameter) {
            if (is_struct_or_class_type(v->m_type)) {
                return false;
            }
            if (v->m_symbolic_value != nullptr &&
                !is_side_effect_free(v->m_symbolic_value)) {
                return false;
            }
        }
    }
    for (size_t i = 0; i < x.n_args; i++) {
        if (x.m_args[i].m_value != nullptr &&
            !is_side_effect_free(x.m_args[i].m_value)) {
            return false;
        }
    }
    return true;
}

} // namespace


class DeadCodeRemovalVisitor : public PassUtils::PassVisitor<DeadCodeRemovalVisitor>
{
private:

    std::string rl_path;
    // Whether only the statements under a condition that is constant are
    // removed, and nothing whose removal rests on judging an expression
    // free of side effects: no call of an empty subroutine, no IF with
    // empty bodies, and no IF or SELECT CASE whose condition or selector
    // holds a FunctionCall.
    bool branches_only;

public:

    bool dead_code_removed;

    DeadCodeRemovalVisitor(Allocator &al_, const std::string& rl_path_,
        bool branches_only_=false) : PassVisitor(al_, nullptr),
    rl_path(rl_path_), branches_only(branches_only_), dead_code_removed(false)
    {
        pass_result.reserve(al, 1);
    }

    void visit_If(const ASR::If_t& x) {
        ASR::If_t& xx = const_cast<ASR::If_t&>(x);
        bool m_test_bool = false;
        if( try_eval_const_bool(x.m_test, m_test_bool, branches_only) ) {
            if( m_test_bool ) {
                transform_stmts(xx.m_body, xx.n_body);
                if( xx.n_body == 0 ) {
                    remove_original_stmt = true;
                    dead_code_removed = true;
                } else if( x.m_name == nullptr ) {
                    for( size_t i = 0; i < xx.n_body; i++ ) {
                        pass_result.push_back(al, xx.m_body[i]);
                    }
                    dead_code_removed = true;
                }
            } else {
                transform_stmts(xx.m_orelse, xx.n_orelse);
                if( xx.n_orelse == 0 ) {
                    remove_original_stmt = true;
                    dead_code_removed = true;
                } else if( x.m_name == nullptr ) {
                    for( size_t i = 0; i < xx.n_orelse; i++ ) {
                        pass_result.push_back(al, xx.m_orelse[i]);
                    }
                    dead_code_removed = true;
                }
            }
            return;
        }
        transform_stmts(xx.m_body, xx.n_body);
        transform_stmts(xx.m_orelse, xx.n_orelse);
        if( !branches_only && xx.n_body == 0 && xx.n_orelse == 0 &&
                is_side_effect_free(x.m_test) ) {
            remove_original_stmt = true;
            dead_code_removed = true;
        }
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
        if( !branches_only && is_noop_subroutine_call(x) ) {
            remove_original_stmt = true;
            dead_code_removed = true;
        }
    }

    void visit_Select(const ASR::Select_t& x) {
        ASR::Select_t& xx = const_cast<ASR::Select_t&>(x);
        for( size_t i = 0; i < xx.n_body; i++ ) {
            ASR::case_stmt_t* case_body = xx.m_body[i];
            switch (case_body->type) {
                case ASR::case_stmtType::CaseStmt: {
                    ASR::CaseStmt_t* casestmt = ASR::down_cast<ASR::CaseStmt_t>(case_body);
                    transform_stmts(casestmt->m_body, casestmt->n_body);
                    break;
                }
                case ASR::case_stmtType::CaseStmt_Range: {
                    ASR::CaseStmt_Range_t* casestmt_range = ASR::down_cast<ASR::CaseStmt_Range_t>(case_body);
                    transform_stmts(casestmt_range->m_body, casestmt_range->n_body);
                    break;
                }
            }
        }
        transform_stmts(xx.m_default, xx.n_default);

        if( branches_only && !is_side_effect_free(x.m_test, true) ) {
            return ;
        }
        ASR::expr_t* m_test_value = ASRUtils::expr_value(x.m_test);
        if( !ASRUtils::is_value_constant(m_test_value) ) {
            return ;
        }

        for( size_t i = 0; i < x.n_body; i++ ) {
            ASR::case_stmt_t* case_body = x.m_body[i];
            switch (case_body->type) {
                case ASR::case_stmtType::CaseStmt: {
                    ASR::CaseStmt_t* casestmt = ASR::down_cast<ASR::CaseStmt_t>(case_body);
                    for( size_t j = 0; j < casestmt->n_test; j++ ) {
                        if( ASRUtils::is_value_equal(casestmt->m_test[j], x.m_test) ) {
                            if( casestmt->n_body == 0 ) {
                                remove_original_stmt = true;
                                dead_code_removed = true;
                            } else if( x.m_name == nullptr ) {
                                for( size_t k = 0; k < casestmt->n_body; k++ ) {
                                    pass_result.push_back(al, casestmt->m_body[k]);
                                }
                                dead_code_removed = true;
                            }
                            return ;
                        }
                    }
                    break;
                }
                case ASR::case_stmtType::CaseStmt_Range: {
                    ASR::CaseStmt_Range_t* casestmt_range = ASR::down_cast<ASR::CaseStmt_Range_t>(case_body);
                    if( ASRUtils::is_value_in_range(casestmt_range->m_start, casestmt_range->m_end, x.m_test) ) {
                        if( casestmt_range->n_body == 0 ) {
                            remove_original_stmt = true;
                            dead_code_removed = true;
                        } else if( x.m_name == nullptr ) {
                            for( size_t k = 0; k < casestmt_range->n_body; k++ ) {
                                pass_result.push_back(al, casestmt_range->m_body[k]);
                            }
                            dead_code_removed = true;
                        }
                        return ;
                    }
                    break;
                }
            }
        }
    }

};

void pass_dead_code_removal(Allocator &al, ASR::TranslationUnit_t &unit,
                            const LCompilers::PassOptions& pass_options) {
    std::string rl_path = pass_options.runtime_library_dir;
    DeadCodeRemovalVisitor v(al, rl_path);
    do {
        v.dead_code_removed = false;
        v.visit_TranslationUnit(unit);
    } while (v.dead_code_removed);
    PassUtils::UpdateDependenciesVisitor update_dependencies(al);
    update_dependencies.visit_TranslationUnit(unit);
}

void pass_dead_branch_removal(Allocator &al, ASR::TranslationUnit_t &unit,
                              const LCompilers::PassOptions& pass_options) {
    std::string rl_path = pass_options.runtime_library_dir;
    DeadCodeRemovalVisitor v(al, rl_path, true);
    do {
        v.dead_code_removed = false;
        v.visit_TranslationUnit(unit);
    } while (v.dead_code_removed);
    PassUtils::UpdateDependenciesVisitor update_dependencies(al);
    update_dependencies.visit_TranslationUnit(unit);
}


} // namespace LCompilers
