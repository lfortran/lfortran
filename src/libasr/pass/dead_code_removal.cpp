#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/dead_code_removal.h>
#include <libasr/pass/pass_utils.h>

#include <algorithm>
#include <map>
#include <vector>

namespace LCompilers {

using ASR::down_cast;
using ASR::is_a;

namespace {

// The procedure a reference runs, when its body is known here: not when it
// is an interface (of a procedure another language implements, a dummy
// procedure, a deferred binding), a procedure pointer, or a binding of an
// object whose dynamic type may override it.
ASR::Function_t* referenced_function(ASR::symbol_t* name, ASR::expr_t* dt) {
    if (dt != nullptr && ASRUtils::is_class_type(ASRUtils::expr_type(dt))) {
        return nullptr;
    }
    ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(name);
    if (ASR::is_a<ASR::StructMethodDeclaration_t>(*sym)) {
        sym = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::StructMethodDeclaration_t>(sym)->m_proc);
    }
    if (sym == nullptr || !ASR::is_a<ASR::Function_t>(*sym)) return nullptr;
    ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(sym);
    ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(fn);
    if (ft->m_deftype != ASR::deftypeType::Implementation ||
        (ft->m_abi != ASR::abiType::Source &&
         ft->m_abi != ASR::abiType::Intrinsic)) {
        return nullptr;
    }
    return fn;
}

// Whether referencing a procedure can stop the program. A pure procedure
// changes nothing its caller can observe, but it may execute `error stop`
// (Fortran 2018, C1599 allows it there), and an error in an input/output
// statement of it without `iostat=` initiates error termination as well.
// A reference that can stop the program is not removable. A procedure can
// stop it when its body or its declarations can, or a procedure they
// reference can; one whose body is not known here (referenced_function)
// is taken to. Each procedure is analysed once: the procedures that
// reference each other (a strongly connected component of the references,
// found as Tarjan's algorithm does) share one answer.
class StopAnalysis {
public:
    bool reference_can_stop(ASR::symbol_t* name, ASR::expr_t* dt) {
        ASR::Function_t* fn = referenced_function(name, dt);
        if (fn == nullptr) return true;
        if (known.find(fn) == known.end()) search(fn);
        return known[fn];
    }

private:
    friend class StopFinder;

    struct Search {
        size_t index;
        size_t low;
        bool stops;
    };
    std::map<ASR::Function_t*, bool> known;
    // The procedures whose component is still being searched.
    std::map<ASR::Function_t*, Search> open;
    std::vector<ASR::Function_t*> stack;
    size_t next_index = 0;

    void search(ASR::Function_t* fn);

    // A reference, by the procedure `caller` being searched.
    void reference(Search& caller, ASR::symbol_t* name, ASR::expr_t* dt) {
        ASR::Function_t* fn = referenced_function(name, dt);
        if (fn == nullptr) {
            caller.stops = true;
            return;
        }
        if (known.find(fn) == known.end() && open.find(fn) == open.end()) {
            search(fn);
        }
        auto k = known.find(fn);
        if (k != known.end()) {
            caller.stops = caller.stops || k->second;
            return;
        }
        Search& callee = open[fn];
        caller.low = std::min(caller.low, callee.low);
        caller.stops = caller.stops || callee.stops;
    }
};

// What can stop the program in the body and declarations of one procedure
// (StopAnalysis). A contained procedure runs only where it is referenced.
class StopFinder : public ASR::BaseWalkVisitor<StopFinder> {
public:
    StopAnalysis& analysis;
    ASR::Function_t* fn;

    StopFinder(StopAnalysis& analysis_, ASR::Function_t* fn_) :
        analysis(analysis_), fn(fn_) {}

    StopAnalysis::Search& search() { return analysis.open[fn]; }

    void run() {
        for (auto& item : fn->m_symtab->get_scope()) {
            if (!ASR::is_a<ASR::Function_t>(*item.second)) {
                visit_symbol(*item.second);
            }
        }
        for (size_t i = 0; i < fn->n_body; i++) {
            visit_stmt(*fn->m_body[i]);
        }
    }

    void visit_Function(const ASR::Function_t& /*x*/) {}

    void visit_ErrorStop(const ASR::ErrorStop_t& /*x*/) {
        search().stops = true;
    }

    void visit_Stop(const ASR::Stop_t& /*x*/) {
        search().stops = true;
    }

    void visit_FileRead(const ASR::FileRead_t& x) {
        if (x.m_iostat == nullptr) search().stops = true;
        ASR::BaseWalkVisitor<StopFinder>::visit_FileRead(x);
    }

    void visit_FileWrite(const ASR::FileWrite_t& x) {
        if (x.m_iostat == nullptr) search().stops = true;
        ASR::BaseWalkVisitor<StopFinder>::visit_FileWrite(x);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        analysis.reference(search(), x.m_name, x.m_dt);
        ASR::BaseWalkVisitor<StopFinder>::visit_FunctionCall(x);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
        analysis.reference(search(), x.m_name, x.m_dt);
        ASR::BaseWalkVisitor<StopFinder>::visit_SubroutineCall(x);
    }
};

void StopAnalysis::search(ASR::Function_t* fn) {
    size_t index = next_index++;
    open[fn] = {index, index, false};
    stack.push_back(fn);
    StopFinder(*this, fn).run();
    Search& s = open[fn];
    if (s.low != index) return;
    // `fn` is the first procedure of its component that was searched: the
    // ones searched after it that are still open reference it, directly or
    // not, and it references them, so they stop the program when one of
    // them does.
    size_t first = stack.size();
    bool stops = false;
    do {
        first--;
        stops = stops || open[stack[first]].stops;
    } while (stack[first] != fn);
    for (size_t i = first; i < stack.size(); i++) {
        known[stack[i]] = stops;
        open.erase(stack[i]);
    }
    stack.resize(first);
}

class SideEffectChecker : public ASR::BaseWalkVisitor<SideEffectChecker> {
public:
    StopAnalysis& stops;
    bool has_side_effect = false;

    explicit SideEffectChecker(StopAnalysis& stops_) : stops(stops_) {}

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
        const ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(x.m_name);
        if (!ASR::is_a<ASR::Function_t>(*sym)) {
            has_side_effect = true;
            return;
        }
        const ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(sym);
        const ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(fn);
        if (!ft->m_pure || stops.reference_can_stop(x.m_name, x.m_dt)) {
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

bool is_side_effect_free(ASR::expr_t* expr, StopAnalysis& stops) {
    if (expr == nullptr) return true;
    SideEffectChecker checker(stops);
    checker.visit_expr(*expr);
    return !checker.has_side_effect;
}

bool try_eval_const_bool(ASR::expr_t* expr, bool& out, StopAnalysis& stops) {
    if (expr == nullptr) return false;
    ASR::expr_t* val = ASRUtils::expr_value(expr);
    if (ASRUtils::is_value_constant(val, out)) {
        return true;
    }
    if (ASR::is_a<ASR::LogicalNot_t>(*expr)) {
        bool inner = false;
        if (try_eval_const_bool(ASR::down_cast<ASR::LogicalNot_t>(expr)->m_arg, inner, stops)) {
            out = !inner;
            return true;
        }
        return false;
    }
    if (ASR::is_a<ASR::LogicalBinOp_t>(*expr)) {
        ASR::LogicalBinOp_t* binop = ASR::down_cast<ASR::LogicalBinOp_t>(expr);
        bool lv = false, rv = false;
        bool lc = try_eval_const_bool(binop->m_left, lv, stops);
        bool rc = try_eval_const_bool(binop->m_right, rv, stops);
        if (binop->m_op == ASR::logicalbinopType::And) {
            if (lc && rc) {
                out = lv && rv;
                return true;
            }
            if (lc && !lv && is_side_effect_free(binop->m_right, stops)) {
                out = false;
                return true;
            }
            if (rc && !rv && is_side_effect_free(binop->m_left, stops)) {
                out = false;
                return true;
            }
        } else if (binop->m_op == ASR::logicalbinopType::Or) {
            if (lc && rc) {
                out = lv || rv;
                return true;
            }
            if (lc && lv && is_side_effect_free(binop->m_right, stops)) {
                out = true;
                return true;
            }
            if (rc && rv && is_side_effect_free(binop->m_left, stops)) {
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

bool is_noop_subroutine_call(const ASR::SubroutineCall_t& x, StopAnalysis& stops) {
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
            !is_side_effect_free(x.m_dt, stops)) {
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
                !is_side_effect_free(v->m_symbolic_value, stops)) {
                return false;
            }
        }
    }
    for (size_t i = 0; i < x.n_args; i++) {
        if (x.m_args[i].m_value != nullptr &&
            !is_side_effect_free(x.m_args[i].m_value, stops)) {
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
    // Removing code only removes stops, so an answer stays sound for the
    // code the pass leaves.
    StopAnalysis stops;

public:

    bool dead_code_removed;

    DeadCodeRemovalVisitor(Allocator &al_, const std::string& rl_path_) : PassVisitor(al_, nullptr),
    rl_path(rl_path_), dead_code_removed(false)
    {
        pass_result.reserve(al, 1);
    }

    void visit_If(const ASR::If_t& x) {
        ASR::If_t& xx = const_cast<ASR::If_t&>(x);
        bool m_test_bool = false;
        if( try_eval_const_bool(x.m_test, m_test_bool, stops) ) {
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
        if( xx.n_body == 0 && xx.n_orelse == 0 && is_side_effect_free(x.m_test, stops) ) {
            remove_original_stmt = true;
            dead_code_removed = true;
        }
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
        if( is_noop_subroutine_call(x, stops) ) {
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


} // namespace LCompilers
