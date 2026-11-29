#include <libasr/asr.h>
#include <libasr/asr_utils.h>
#include <libasr/containers.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/runtime_check.h>
#include <libasr/string_utils.h>

#include <string>
#include <vector>

namespace LCompilers {

using ASR::down_cast;
using ASR::is_a;

// Moves the bounds, unallocated and shape checks that the LLVM backend used
// to invent into RuntimeCheck statements. The checks stay in front of the
// statement that evaluates the index, and an allocatable descriptor is tested
// for allocation before any bound of it is read. A check is not moved in
// front of an index that another operand of the same statement can define,
// nor in front of an allocatable or pointer that such a call can reallocate.
// Items this pass does not take over keep `m_in_bounds` false, so the
// backend still checks them.
class RuntimeCheckVisitor : public PassUtils::PassVisitor<RuntimeCheckVisitor>
{
public:
    bool in_host = true;
    bool collecting = false;
    bool logical_short_circuit = false;
    // True when this statement evaluates a call that can define a variable.
    bool defines_in_statement = false;
    bool emit_here = true;
    bool rewrite_lists = true;
    Vec<ASR::stmt_t*> pending;

    explicit RuntimeCheckVisitor(Allocator &al_) : PassVisitor(al_, nullptr) {
        pass_result.reserve(al, 1);
        pending.reserve(al, 1);
    }

    void visit_Function(const ASR::Function_t &x) {
        bool saved = in_host;
        in_host = ASRUtils::get_exec_space(x) == ASR::exec_spaceType::Host;
        PassUtils::PassVisitor<RuntimeCheckVisitor>::visit_Function(x);
        in_host = saved;
    }

    // A statement list is rewritten only while a host statement is being
    // instrumented. A direct nested statement (an overloaded assignment, a
    // file statement's defined procedure) is walked and left to the backend.
    void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
        if (!rewrite_lists || !in_host) {
            for (size_t i = 0; i < n_body; i++) {
                bool saved_emit = emit_here;
                bool saved_collecting = collecting;
                emit_here = false;
                collecting = false;
                this->visit_stmt(*m_body[i]);
                emit_here = saved_emit;
                collecting = saved_collecting;
            }
            return;
        }
        bool enclosing_retain = retain_original_stmt;
        bool enclosing_remove = remove_original_stmt;
        Vec<ASR::stmt_t*> body;
        body.reserve(al, n_body + 1);
        if (pass_result.size() > 0) {
            asr_changed = true;
            for (size_t j = 0; j < pass_result.size(); j++) {
                body.push_back(al, pass_result[j]);
            }
            pass_result.n = 0;
        }
        for (size_t i = 0; i < n_body; i++) {
            pass_result.n = 0;
            retain_original_stmt = false;
            remove_original_stmt = false;
            bool saved_emit = emit_here;
            emit_here = true;
            this->visit_stmt(*m_body[i]);
            emit_here = saved_emit;
            if (pass_result.size() > 0) {
                asr_changed = true;
                for (size_t j = 0; j < pass_result.size(); j++) {
                    body.push_back(al, pass_result[j]);
                }
                if (retain_original_stmt) {
                    body.push_back(al, m_body[i]);
                    retain_original_stmt = false;
                }
                pass_result.n = 0;
            } else if (!remove_original_stmt) {
                body.push_back(al, m_body[i]);
            }
        }
        m_body = body.p;
        n_body = body.size();
        retain_original_stmt = enclosing_retain;
        remove_original_stmt = enclosing_remove;
    }

    void visit_stmt(const ASR::stmt_t &x) {
        if (!emit_here || !in_host) {
            bool saved_defines = defines_in_statement;
            bool saved_collecting = collecting;
            bool saved_rewrite = rewrite_lists;
            collecting = false;
            rewrite_lists = false;
            ASR::BaseVisitor<RuntimeCheckVisitor>::visit_stmt(x);
            collecting = saved_collecting;
            rewrite_lists = saved_rewrite;
            defines_in_statement = saved_defines;
            return;
        }
        Vec<ASR::stmt_t*> saved_pending = pending;
        pending.reserve(al, 4);
        bool saved_collecting = collecting;
        bool saved_emit = emit_here;
        bool saved_rewrite = rewrite_lists;
        bool saved_defines = defines_in_statement;
        // A call can be evaluated before the array element, in an order the
        // statement does not fix. Learn about those calls before deciding
        // which elements to lift.
        defines_in_statement = false;
        collecting = false;
        emit_here = false;
        rewrite_lists = false;
        if (!ASR::is_a<ASR::DebugCheckArrayBounds_t>(x)) {
            ASR::BaseVisitor<RuntimeCheckVisitor>::visit_stmt(x);
        }
        collecting = true;
        // A statement visited directly, rather than as an element of a list,
        // must not be instrumented: its checks would be dropped when the
        // enclosing visit_stmt replaces pass_result.
        emit_here = false;
        rewrite_lists = true;
        bool rewritten = false;
        if (ASR::is_a<ASR::DebugCheckArrayBounds_t>(x)) {
            rewrite_debug_check(*ASR::down_cast<ASR::DebugCheckArrayBounds_t>(&x));
            rewritten = true;
        } else {
            ASR::BaseVisitor<RuntimeCheckVisitor>::visit_stmt(x);
        }
        collecting = saved_collecting;
        emit_here = saved_emit;
        rewrite_lists = saved_rewrite;
        if (!rewritten) {
            for (size_t i = 0; i < pending.size(); i++) {
                pass_result.push_back(al, pending[i]);
            }
            if (pending.size() > 0) {
                retain_original_stmt = true;
            }
        }
        pending = saved_pending;
        defines_in_statement = saved_defines;
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        if (call_can_define(x.m_name)) {
            defines_in_statement = true;
        }
        ASR::ASRPassBaseWalkVisitor<RuntimeCheckVisitor>::visit_FunctionCall(x);
    }

    void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t &x) {
        defines_in_statement = true;
        ASR::ASRPassBaseWalkVisitor<RuntimeCheckVisitor>::visit_IntrinsicImpureFunction(x);
    }

    // The test is evaluated on every iteration. A check in front of the loop
    // would run once and, once `m_in_bounds` is set, the backend would stop
    // checking the iterations after it.
    void visit_WhileLoop(const ASR::WhileLoop_t &x) {
        ASR::WhileLoop_t &xx = const_cast<ASR::WhileLoop_t&>(x);
        bool saved = collecting;
        collecting = false;
        this->visit_expr(*x.m_test);
        collecting = saved;
        this->transform_stmts(xx.m_body, xx.n_body);
        this->transform_stmts(xx.m_orelse, xx.n_orelse);
    }

    void visit_Where(const ASR::Where_t &x) {
        ASR::Where_t &xx = const_cast<ASR::Where_t&>(x);
        bool saved = collecting;
        collecting = false;
        this->visit_expr(*x.m_test);
        collecting = saved;
        this->transform_stmts(xx.m_body, xx.n_body);
        this->transform_stmts(xx.m_orelse, xx.n_orelse);
    }

    // The defined assignment is lowered as its own statement. Visiting it
    // here would set `m_in_bounds` and then discard the checks.
    void visit_Assignment(const ASR::Assignment_t &x) {
        this->visit_expr(*x.m_target);
        this->visit_expr(*x.m_value);
    }

    // A check has to run only when the element is evaluated. These nodes
    // carry expressions that the backends do not evaluate at the point the
    // walker reaches them, so the backend keeps the check.
    void visit_BitCast(const ASR::BitCast_t &x) {
        this->visit_expr(*x.m_source);
        if (x.m_size) {
            this->visit_expr(*x.m_size);
        }
    }

    void visit_IfExp(const ASR::IfExp_t &x) {
        this->visit_expr(*x.m_test);
        bool saved = collecting;
        collecting = false;
        this->visit_expr(*x.m_body);
        this->visit_expr(*x.m_orelse);
        collecting = saved;
    }

    void visit_LogicalBinOp(const ASR::LogicalBinOp_t &x) {
        this->visit_expr(*x.m_left);
        bool saved = collecting;
        // Without --logical-short-circuit both operands are evaluated, so the
        // check can stand in front of the statement. With it, the right
        // operand is skipped when the left one decides the result.
        if (logical_short_circuit && (x.m_op == ASR::logicalbinopType::And
                || x.m_op == ASR::logicalbinopType::Or)) {
            collecting = false;
        }
        this->visit_expr(*x.m_right);
        collecting = saved;
    }

    void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t &x) {
        bool saved = collecting;
        collecting = false;
        for (size_t i = 0; i < x.n_values; i++) {
            this->visit_expr(*x.m_values[i]);
        }
        collecting = saved;
        this->visit_expr(*x.m_var);
        this->visit_expr(*x.m_start);
        this->visit_expr(*x.m_end);
        if (x.m_increment) {
            this->visit_expr(*x.m_increment);
        }
    }

    // A later allocate-object may index an object allocated earlier in the
    // same statement. The backend checks each object as it allocates it.
    void visit_Allocate(const ASR::Allocate_t &x) {
        bool saved = collecting;
        collecting = false;
        for (size_t i = 0; i < x.n_args; i++) {
            this->visit_alloc_arg(x.m_args[i]);
        }
        collecting = saved;
        if (x.m_stat) {
            this->visit_expr(*x.m_stat);
        }
        if (x.m_errmsg) {
            this->visit_expr(*x.m_errmsg);
        }
        if (x.m_source) {
            this->visit_expr(*x.m_source);
        }
    }

    // A READ defines its items left to right, so a later subscript can use
    // a variable defined by an earlier item. The backend checks each item
    // as the item is read.
    void visit_FileRead(const ASR::FileRead_t &x) {
        if (x.m_unit) {
            this->visit_expr(*x.m_unit);
        }
        if (x.m_fmt) {
            this->visit_expr(*x.m_fmt);
        }
        if (x.m_iomsg) {
            this->visit_expr(*x.m_iomsg);
        }
        if (x.m_iostat) {
            this->visit_expr(*x.m_iostat);
        }
        if (x.m_advance) {
            this->visit_expr(*x.m_advance);
        }
        if (x.m_size) {
            this->visit_expr(*x.m_size);
        }
        if (x.m_id) {
            this->visit_expr(*x.m_id);
        }
        if (x.m_pos) {
            this->visit_expr(*x.m_pos);
        }
        bool saved = collecting;
        collecting = false;
        for (size_t i = 0; i < x.n_values; i++) {
            this->visit_expr(*x.m_values[i]);
        }
        collecting = saved;
        if (x.m_overloaded) {
            this->visit_stmt(*x.m_overloaded);
        }
        if (x.m_rec) {
            this->visit_expr(*x.m_rec);
        }
        if (x.m_pad) {
            this->visit_expr(*x.m_pad);
        }
        if (x.m_decimal) {
            this->visit_expr(*x.m_decimal);
        }
    }

    void visit_ArrayItem(const ASR::ArrayItem_t &x) {
        if (x.m_value) {
            return;
        }
        this->visit_expr(*x.m_v);
        for (size_t i = 0; i < x.n_args; i++) {
            this->visit_array_index(x.m_args[i]);
        }
        // A defining call can also allocate or reallocate the array. The
        // check reads that descriptor, so a constant subscript is not enough
        // to make the lift safe. A fixed-size array's bounds are constants.
        bool reads_movable_descriptor = ASRUtils::is_allocatable_or_pointer(
            ASRUtils::expr_type(x.m_v));
        if (collecting && !x.m_in_bounds
                && !(defines_in_statement && (index_depends_on_definable(x)
                    || reads_movable_descriptor))) {
            add_element_checks(const_cast<ASR::ArrayItem_t&>(x));
        }
    }

private:
    ASR::ttype_t* integer_type(const Location &loc, int kind) {
        return ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind));
    }

    ASR::ttype_t* logical_type(const Location &loc) {
        return ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
    }

    ASR::expr_t* i_const(const Location &loc, int64_t value, int kind) {
        return ASRUtils::EXPR(ASR::make_IntegerConstant_t(
            al, loc, value, integer_type(loc, kind)));
    }

    ASR::expr_t* cast_int(ASR::expr_t* expr, int kind) {
        if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(expr)) == kind) {
            return expr;
        }
        return ASRUtils::EXPR(ASR::make_Cast_t(al, expr->base.loc, expr,
            ASR::cast_kindType::IntegerToInteger, integer_type(expr->base.loc, kind),
            nullptr, nullptr));
    }

    ASR::expr_t* i_binop(const Location &loc, ASR::expr_t* left,
            ASR::binopType op, ASR::expr_t* right) {
        return ASRUtils::EXPR(ASR::make_IntegerBinOp_t(
            al, loc, left, op, right, integer_type(loc, 8), nullptr));
    }

    ASR::expr_t* str_expr(const Location &loc, const std::string &text) {
        ASR::expr_t* len = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
            al, loc, static_cast<int64_t>(text.size()), integer_type(loc, 8)));
        ASR::ttype_t* str_type = ASRUtils::TYPE(ASR::make_String_t(
            al, loc, 1, len, ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));
        return ASRUtils::EXPR(ASR::make_StringConstant_t(
            al, loc, s2c(al, text), str_type));
    }

    // A call through this symbol can store into a variable the caller sees.
    // A pure procedure, and a procedure that only reads its arguments and
    // writes its own locals, cannot.
    bool call_can_define(ASR::symbol_t *name) {
        if (name == nullptr) {
            return true;
        }
        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(name);
        if (sym == nullptr || !ASR::is_a<ASR::Function_t>(*sym)) {
            return true;
        }
        return !ASRUtils::is_side_effect_free_function(
            *ASR::down_cast<ASR::Function_t>(sym));
    }

    // True when `expr` reads a variable a call in the same statement could
    // define. A parameter cannot be defined.
    bool expr_depends_on_definable(ASR::expr_t *expr) {
        if (expr == nullptr || ASR::is_a<ASR::IntegerConstant_t>(*expr)) {
            return false;
        }
        if (ASR::is_a<ASR::Var_t>(*expr)) {
            ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(expr)->m_v);
            if (sym != nullptr && ASR::is_a<ASR::Variable_t>(*sym)) {
                return ASR::down_cast<ASR::Variable_t>(sym)->m_storage
                    != ASR::storage_typeType::Parameter;
            }
            return true;
        }
        if (ASR::is_a<ASR::IntegerBinOp_t>(*expr)) {
            ASR::IntegerBinOp_t *op = ASR::down_cast<ASR::IntegerBinOp_t>(expr);
            return expr_depends_on_definable(op->m_left)
                || expr_depends_on_definable(op->m_right);
        }
        if (ASR::is_a<ASR::IntegerUnaryMinus_t>(*expr)) {
            return expr_depends_on_definable(
                ASR::down_cast<ASR::IntegerUnaryMinus_t>(expr)->m_arg);
        }
        if (ASR::is_a<ASR::Cast_t>(*expr)) {
            ASR::Cast_t *cast = ASR::down_cast<ASR::Cast_t>(expr);
            return cast->m_kind != ASR::cast_kindType::IntegerToInteger
                || expr_depends_on_definable(cast->m_arg);
        }
        return true;
    }

    bool index_depends_on_definable(const ASR::ArrayItem_t &x) {
        for (size_t i = 0; i < x.n_args; i++) {
            if (expr_depends_on_definable(x.m_args[i].m_left)
                    || expr_depends_on_definable(x.m_args[i].m_right)
                    || expr_depends_on_definable(x.m_args[i].m_step)) {
                return true;
            }
        }
        return false;
    }

    // True when evaluating `expr` twice (once in the check, once at the use)
    // cannot call a procedure or change a value.
    bool is_safe_expr(ASR::expr_t* expr) {
        if (expr == nullptr) {
            return false;
        }
        if (ASR::is_a<ASR::Var_t>(*expr) || ASR::is_a<ASR::IntegerConstant_t>(*expr)
                || ASR::is_a<ASR::FunctionParam_t>(*expr)) {
            return true;
        }
        if (ASR::is_a<ASR::IntegerBinOp_t>(*expr)) {
            ASR::IntegerBinOp_t* op = ASR::down_cast<ASR::IntegerBinOp_t>(expr);
            return is_safe_expr(op->m_left) && is_safe_expr(op->m_right);
        }
        if (ASR::is_a<ASR::IntegerUnaryMinus_t>(*expr)) {
            return is_safe_expr(ASR::down_cast<ASR::IntegerUnaryMinus_t>(expr)->m_arg);
        }
        if (ASR::is_a<ASR::Cast_t>(*expr)) {
            ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(expr);
            return cast->m_kind == ASR::cast_kindType::IntegerToInteger
                && is_safe_expr(cast->m_arg);
        }
        if (ASR::is_a<ASR::ArraySize_t>(*expr)) {
            ASR::ArraySize_t* size = ASR::down_cast<ASR::ArraySize_t>(expr);
            return is_safe_expr(size->m_v) && (size->m_dim == nullptr || is_safe_expr(size->m_dim));
        }
        if (ASR::is_a<ASR::ArrayBound_t>(*expr)) {
            ASR::ArrayBound_t* bound = ASR::down_cast<ASR::ArrayBound_t>(expr);
            return is_safe_expr(bound->m_v) && is_safe_expr(bound->m_dim);
        }
        if (ASR::is_a<ASR::IntrinsicElementalFunction_t>(*expr)) {
            ASR::IntrinsicElementalFunction_t* intrinsic =
                ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expr);
            for (size_t i = 0; i < intrinsic->n_args; i++) {
                if (!is_safe_expr(intrinsic->m_args[i])) {
                    return false;
                }
            }
            return true;
        }
        if (ASR::is_a<ASR::StructInstanceMember_t>(*expr)) {
            return is_safe_expr(ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_v);
        }
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*expr)) {
            return is_safe_expr(ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_arg);
        }
        if (ASR::is_a<ASR::ArrayItem_t>(*expr)) {
            ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(expr);
            if (!is_safe_expr(item->m_v)) {
                return false;
            }
            for (size_t i = 0; i < item->n_args; i++) {
                if (item->m_args[i].m_left || item->m_args[i].m_step
                        || !is_safe_expr(item->m_args[i].m_right)) {
                    return false;
                }
            }
            return item->n_args > 0;
        }
        return false;
    }

    // The name LLVM prints for an element or an indexed allocatable. A whole
    // variable keeps its name, including a compiler-generated one; anything
    // else is spelled the way the source spells it, or left blank.
    std::string element_array_name(ASR::expr_t* expr) {
        if (ASR::is_a<ASR::Var_t>(*expr)) {
            return ASRUtils::EXPR2VAR(expr)->m_name;
        }
        return runtime_expr_name(expr);
    }

    std::string runtime_expr_name(ASR::expr_t* expr) {
        if (!expr) {
            return "";
        }
        if (ASR::is_a<ASR::Var_t>(*expr)) {
            std::string name = ASRUtils::symbol_name(
                ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(expr)->m_v));
            if (ASRUtils::is_compiler_generated_name(name)) {
                return "";
            }
            return name;
        }
        if (ASR::is_a<ASR::IntegerConstant_t>(*expr)) {
            return std::to_string(ASR::down_cast<ASR::IntegerConstant_t>(expr)->m_n);
        }
        if (ASR::is_a<ASR::ArrayItem_t>(*expr)) {
            ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(expr);
            std::string base_name = runtime_expr_name(item->m_v);
            if (base_name.empty()) {
                return "";
            }
            std::string result = base_name + "(";
            for (size_t i = 0; i < item->n_args; i++) {
                std::string index_name = runtime_expr_name(item->m_args[i].m_right);
                if (index_name.empty()) {
                    return "";
                }
                if (i > 0) {
                    result += ", ";
                }
                result += index_name;
            }
            result += ")";
            return result;
        }
        if (ASR::is_a<ASR::StructInstanceMember_t>(*expr)) {
            ASR::StructInstanceMember_t* member =
                ASR::down_cast<ASR::StructInstanceMember_t>(expr);
            std::string base_name = runtime_expr_name(member->m_v);
            if (base_name.empty()) {
                return "";
            }
            std::string member_name = ASRUtils::symbol_name(
                ASRUtils::symbol_get_past_external(member->m_m));
            return base_name + "%" + member_name;
        }
        return "";
    }

    struct LabelSpec {
        std::string message;
        std::vector<ASR::expr_t*> spans;
        std::vector<ASR::expr_t*> args;
    };

    ASR::stmt_t* make_check(const Location &loc, ASR::expr_t* cond,
            ASR::runtime_check_kindType kind, const std::string &var_name,
            const std::string &message, const std::vector<ASR::expr_t*> &args,
            const std::vector<LabelSpec> &label_specs) {
        Vec<ASR::expr_t*> arg_vec;
        arg_vec.reserve(al, args.size() + 1);
        for (ASR::expr_t* arg : args) {
            arg_vec.push_back(al, arg);
        }
        Vec<ASR::runtime_check_label_t> labels;
        labels.reserve(al, label_specs.size() + 1);
        for (const LabelSpec &spec : label_specs) {
            ASR::runtime_check_label_t label;
            label.loc = loc;
            label.m_primary = true;
            label.m_message = s2c(al, spec.message);
            Vec<ASR::expr_t*> spans;
            spans.reserve(al, spec.spans.size() + 1);
            for (ASR::expr_t* span : spec.spans) {
                spans.push_back(al, span);
            }
            label.m_spans = spans.p;
            label.n_spans = spans.size();
            Vec<ASR::expr_t*> label_args;
            label_args.reserve(al, spec.args.size() + 1);
            for (ASR::expr_t* arg : spec.args) {
                label_args.push_back(al, arg);
            }
            label.m_args = label_args.p;
            label.n_args = label_args.size();
            labels.push_back(al, label);
        }
        char* name = var_name.empty() ? nullptr : s2c(al, var_name);
        return ASRUtils::STMT(ASR::make_RuntimeCheck_t(
            al, loc, cond, kind, name, s2c(al, message),
            arg_vec.p, arg_vec.size(), labels.p, labels.size()));
    }

    ASR::expr_t* allocated_expr(const Location &loc, ASR::expr_t* expr) {
        Vec<ASR::expr_t*> args;
        args.reserve(al, 1);
        args.push_back(al, expr);
        return ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(
            al, loc, static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
            args.p, args.n, 0, logical_type(loc), nullptr));
    }

    ASR::expr_t* not_allocated(const Location &loc, ASR::expr_t* expr) {
        return ASRUtils::EXPR(ASR::make_LogicalNot_t(
            al, loc, allocated_expr(loc, expr), logical_type(loc), nullptr));
    }

    // Constant-folds the same way `get_bound` does, without diagnosing a
    // dimension that is out of range: the caller has already checked it.
    ASR::expr_t* make_bound(ASR::expr_t* array, int dim, bool upper) {
        const Location &loc = array->base.loc;
        ASR::expr_t* value = nullptr;
        ASR::dimension_t* dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(
            ASRUtils::expr_type(array), dims);
        if (dim >= 1 && static_cast<size_t>(dim) <= n_dims
                && dims[dim - 1].m_start && dims[dim - 1].m_length) {
            ASR::expr_t* start = ASRUtils::expr_value(dims[dim - 1].m_start);
            ASR::expr_t* length = ASRUtils::expr_value(dims[dim - 1].m_length);
            int64_t start_value = 0;
            int64_t length_value = 0;
            if (!upper && ASRUtils::is_value_constant(start)
                    && ASRUtils::extract_value(start, start_value)) {
                value = i_const(loc, start_value, 8);
            } else if (upper && ASRUtils::is_value_constant(start)
                    && ASRUtils::is_value_constant(length)
                    && ASRUtils::extract_value(start, start_value)
                    && ASRUtils::extract_value(length, length_value)) {
                value = i_const(loc, start_value + length_value - 1, 8);
            }
        }
        return ASRUtils::EXPR(ASR::make_ArrayBound_t(
            al, loc, array, i_const(loc, dim, 4), integer_type(loc, 8),
            upper ? ASR::arrayboundType::UBound : ASR::arrayboundType::LBound,
            value));
    }

    bool is_data_only(ASR::array_physical_typeType physical) {
        return physical == ASR::array_physical_typeType::PointerArray
            || physical == ASR::array_physical_typeType::FixedSizeArray
            || physical == ASR::array_physical_typeType::SIMDArray
            || physical == ASR::array_physical_typeType::StringArraySinglePointer;
    }

    void add_element_checks(ASR::ArrayItem_t &x) {
        if (x.n_args == 0 || ASRUtils::is_array(x.m_type)
                || ASRUtils::is_array_indexed_with_array_indices(&x)) {
            return;
        }
        for (size_t i = 0; i < x.n_args; i++) {
            ASR::expr_t* index = x.m_args[i].m_right;
            if (x.m_args[i].m_left || x.m_args[i].m_step || index == nullptr
                    || !is_safe_expr(index)) {
                return;
            }
            ASR::ttype_t* index_type = ASRUtils::expr_type(index);
            if (!ASRUtils::is_integer(*index_type) || ASRUtils::is_array(index_type)) {
                return;
            }
        }
        ASR::expr_t* base = x.m_v;
        if (!(ASR::is_a<ASR::Var_t>(*base) || ASR::is_a<ASR::StructInstanceMember_t>(*base))
                || !is_safe_expr(base)) {
            return;
        }
        ASR::ttype_t* base_type = ASRUtils::expr_type(base);
        if (!ASRUtils::is_array(base_type)) {
            return;
        }
        ASR::array_physical_typeType physical = ASRUtils::extract_physical_type(base_type);
        bool data_only = is_data_only(physical);
        bool descriptor = physical == ASR::array_physical_typeType::DescriptorArray;
        if (!data_only && !descriptor) {
            return;
        }
        ASR::dimension_t* dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(base_type, dims);
        if (x.n_args != n_dims) {
            return;
        }
        if (data_only) {
            for (size_t i = 0; i < n_dims; i++) {
                if (dims[i].m_length == nullptr || !is_safe_expr(dims[i].m_length)) {
                    return;
                }
                if (dims[i].m_start && !is_safe_expr(dims[i].m_start)) {
                    return;
                }
            }
        }
        const Location &loc = base->base.loc;
        std::string name = element_array_name(base);
        // allocated() on a polymorphic descriptor does not read the flag the
        // backend's own element check reads, so that check stays in the backend.
        bool polymorphic = ASRUtils::is_class_type(ASRUtils::extract_type(base_type))
            || ASRUtils::is_unlimited_polymorphic_type(base);
        bool allocatable_descriptor = descriptor && ASRUtils::is_allocatable(base_type)
            && !polymorphic;
        Vec<ASR::stmt_t*> built;
        built.reserve(al, n_dims + 1);
        if (allocatable_descriptor) {
            std::string message = name.empty()
                ? "Array is indexed but not allocated."
                : "Array '%s' is indexed but not allocated.";
            std::vector<ASR::expr_t*> args;
            if (!name.empty()) {
                args.push_back(str_expr(loc, name));
            }
            built.push_back(al, make_check(loc, not_allocated(loc, base),
                ASR::runtime_check_kindType::Unallocated, name, message, args,
                {LabelSpec{"", {base}, {}}}));
        }
        std::string message = std::string(data_only ? "Runtime error: " : "")
            + "Array '%s' index out of bounds. Tried to access index %d of "
              "dimension %d, but valid range is %d to %d.";
        for (size_t i = 0; i < n_dims; i++) {
            ASR::expr_t* index8 = cast_int(x.m_args[i].m_right, 8);
            ASR::expr_t* lower;
            ASR::expr_t* upper;
            if (descriptor) {
                lower = make_bound(base, static_cast<int>(i + 1), false);
                upper = make_bound(base, static_cast<int>(i + 1), true);
            } else {
                lower = dims[i].m_start ? cast_int(dims[i].m_start, 8) : i_const(loc, 1, 8);
                upper = i_binop(loc,
                    i_binop(loc, lower, ASR::binopType::Add, cast_int(dims[i].m_length, 8)),
                    ASR::binopType::Sub, i_const(loc, 1, 8));
            }
            ASR::expr_t* below = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
                al, loc, index8, ASR::cmpopType::Lt, lower, logical_type(loc), nullptr));
            ASR::expr_t* above = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
                al, loc, index8, ASR::cmpopType::Gt, upper, logical_type(loc), nullptr));
            ASR::expr_t* cond = ASRUtils::EXPR(ASR::make_LogicalBinOp_t(
                al, loc, below, ASR::logicalbinopType::Or, above, logical_type(loc), nullptr));
            ASR::expr_t* dim = i_const(loc, static_cast<int64_t>(i + 1), 4);
            built.push_back(al, make_check(loc, cond,
                ASR::runtime_check_kindType::ArrayIndex, name, message,
                {str_expr(loc, name), cast_int(x.m_args[i].m_right, 4), dim,
                    cast_int(lower, 4), cast_int(upper, 4)},
                {LabelSpec{"", {base}, {}}}));
        }
        for (size_t i = 0; i < built.size(); i++) {
            pending.push_back(al, built[i]);
        }
        x.m_in_bounds = true;
    }

    Vec<ASR::stmt_t*> take_pending() {
        Vec<ASR::stmt_t*> out;
        out.reserve(al, pending.size() + 1);
        for (size_t i = 0; i < pending.size(); i++) {
            out.push_back(al, pending[i]);
        }
        pending.n = 0;
        return out;
    }

    void append_stmts(Vec<ASR::stmt_t*> &dst, const Vec<ASR::stmt_t*> &src) {
        for (size_t i = 0; i < src.size(); i++) {
            dst.push_back(al, src[i]);
        }
    }

    bool allocatable_descriptor(ASR::expr_t* expr) {
        ASR::ttype_t* type = ASRUtils::expr_type(expr);
        return ASRUtils::is_array(type) && ASRUtils::is_allocatable(type)
            && ASRUtils::extract_physical_type(type)
                == ASR::array_physical_typeType::DescriptorArray;
    }

    ASR::stmt_t* unallocated_assignment_check(const ASR::DebugCheckArrayBounds_t &x) {
        const Location &loc = x.m_target->base.loc;
        std::string name = runtime_expr_name(x.m_target);
        bool hint = !x.m_scalar_rhs;
        std::string message;
        if (!name.empty()) {
            message = hint
                ? "Array '%s' is not allocated. Allocate it manually or use the "
                  "'--realloc-lhs-arrays' option to allocate it automatically."
                : "Array '%s' is not allocated. Allocate it manually.";
        } else {
            message = hint
                ? "Array is not allocated. Allocate it manually or use the "
                  "'--realloc-lhs-arrays' option to allocate it automatically."
                : "Array is not allocated. Allocate it manually.";
        }
        std::vector<ASR::expr_t*> args;
        if (!name.empty()) {
            args.push_back(str_expr(loc, name));
        }
        return make_check(loc, not_allocated(loc, x.m_target),
            ASR::runtime_check_kindType::Unallocated, name, message, args,
            {LabelSpec{"not allocated here", {x.m_target}, {}}});
    }

    ASR::stmt_t* shape_check(const ASR::DebugCheckArrayBounds_t &x,
            const ASR::array_extent_check_t &check, bool hint,
            const std::string &target_name) {
        const Location &loc = x.base.base.loc;
        ASR::expr_t* left = check.m_left == 0 ? x.m_target
            : x.m_components[check.m_left - 1];
        ASR::expr_t* right = x.m_components[check.m_right - 1];
        ASR::expr_t* cond = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
            al, loc, check.m_left_extent, ASR::cmpopType::NotEq, check.m_right_extent,
            logical_type(loc), nullptr));
        ASR::expr_t* dim = i_const(loc, check.m_dim, 4);
        std::vector<LabelSpec> labels = {
            LabelSpec{"LHS size is %d", {left}, {check.m_left_extent}},
            LabelSpec{"RHS size is %d", {right}, {check.m_right_extent}}
        };
        if (check.m_left != 0) {
            ASR::Variable_t* left_var = ASRUtils::expr_to_variable_or_null(left);
            ASR::Variable_t* right_var = ASRUtils::expr_to_variable_or_null(right);
            if (left_var && right_var) {
                ASR::expr_t* left_name = str_expr(loc, left_var->m_name);
                ASR::expr_t* right_name = str_expr(loc, right_var->m_name);
                return make_check(loc, cond, ASR::runtime_check_kindType::ShapeMismatch,
                    "", "Array shape mismatch in binary operation with operands '%s' "
                        "and '%s'. Tried to match size %d of dimension %d of '%s' "
                        "with size %d of dimension %d of '%s'.",
                    {left_name, right_name, check.m_left_extent, dim, left_name,
                        check.m_right_extent, dim, right_name}, labels);
            }
            return make_check(loc, cond, ASR::runtime_check_kindType::ShapeMismatch,
                "", "Array shape mismatch in binary operation. Tried to match size "
                    "%d of dimension %d of one argument with size %d of dimension "
                    "%d of the other.",
                {check.m_left_extent, dim, check.m_right_extent, dim}, labels);
        }
        std::string message = "Array shape mismatch in assignment";
        std::vector<ASR::expr_t*> args;
        if (!target_name.empty()) {
            message += " to '%s'";
            args.push_back(str_expr(loc, target_name));
        }
        message += ". Tried to match size %d of dimension %d of LHS with size "
            "%d of dimension %d of RHS.";
        if (hint) {
            message += " Use '--realloc-lhs-arrays' option to reallocate LHS automatically.";
        }
        args.push_back(check.m_left_extent);
        args.push_back(dim);
        args.push_back(check.m_right_extent);
        args.push_back(dim);
        return make_check(loc, cond, ASR::runtime_check_kindType::ShapeMismatch,
            target_name, message, args, labels);
    }

    void rewrite_debug_check(const ASR::DebugCheckArrayBounds_t &x) {
        this->visit_expr(*x.m_target);
        for (size_t i = 0; i < x.n_components; i++) {
            this->visit_expr(*x.m_components[i]);
        }
        Vec<ASR::stmt_t*> pre = take_pending();
        for (size_t i = 0; i < x.n_checks; i++) {
            if (x.m_checks[i].m_left_extent) {
                this->visit_expr(*x.m_checks[i].m_left_extent);
            }
            if (x.m_checks[i].m_right_extent) {
                this->visit_expr(*x.m_checks[i].m_right_extent);
            }
        }
        Vec<ASR::stmt_t*> extent_checks = take_pending();
        bool alloc_desc = allocatable_descriptor(x.m_target);
        std::string target_name = runtime_expr_name(x.m_target);
        Vec<ASR::stmt_t*> shape;
        shape.reserve(al, x.n_checks + 1);
        for (size_t i = 0; i < x.n_checks; i++) {
            shape.push_back(al, shape_check(x, x.m_checks[i], alloc_desc, target_name));
        }
        Vec<ASR::stmt_t*> result;
        result.reserve(al, pre.size() + extent_checks.size() + shape.size() + 2);
        append_stmts(result, pre);
        if (alloc_desc && !x.m_move_allocation) {
            result.push_back(al, unallocated_assignment_check(x));
        }
        Vec<ASR::stmt_t*> tail;
        tail.reserve(al, extent_checks.size() + shape.size() + 1);
        append_stmts(tail, extent_checks);
        append_stmts(tail, shape);
        if (tail.size() > 0) {
            if (alloc_desc && x.m_move_allocation) {
                const Location &loc = x.base.base.loc;
                result.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                    al, loc, nullptr, allocated_expr(loc, x.m_target),
                    tail.p, tail.size(), nullptr, 0)));
            } else {
                append_stmts(result, tail);
            }
        }
        for (size_t i = 0; i < result.size(); i++) {
            pass_result.push_back(al, result[i]);
        }
        remove_original_stmt = true;
    }
};

void pass_runtime_check(Allocator &al, ASR::TranslationUnit_t &unit,
        const PassOptions &pass_options) {
    if (!pass_options.bounds_checking) {
        return;
    }
    RuntimeCheckVisitor visitor(al);
    visitor.logical_short_circuit = pass_options.logical_short_circuit;
    visitor.visit_TranslationUnit(unit);
}

} // namespace LCompilers
