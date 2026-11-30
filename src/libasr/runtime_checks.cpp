#include <libasr/runtime_checks.h>

#include <libasr/asr_utils.h>
#include <libasr/asr_walk_visitor.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/string_utils.h>

#include <string>
#include <vector>

namespace LCompilers {

namespace {

bool g_runtime_bounds_checking = false;

} // namespace

bool runtime_bounds_checking() {
    return g_runtime_bounds_checking;
}

void set_runtime_bounds_checking(bool enabled) {
    g_runtime_bounds_checking = enabled;
}

namespace ASRUtils {

using ASR::array_extent_check_t;
using ASR::array_index_t;
using ASR::arraystorageType;
using ASR::asr_t;
using ASR::dimension_t;
using ASR::expr_t;
using ASR::stmt_t;
using ASR::ttype_t;

namespace {

using ASR::down_cast;
using ASR::is_a;

// True when evaluating `expr` twice (once in the check, once at the use)
// cannot call a procedure or change a value.
bool is_safe_expr(expr_t *expr) {
    if (expr == nullptr) {
        return false;
    }
    if (is_a<ASR::Var_t>(*expr) || is_a<ASR::IntegerConstant_t>(*expr)
            || is_a<ASR::FunctionParam_t>(*expr)) {
        return true;
    }
    if (is_a<ASR::IntegerBinOp_t>(*expr)) {
        ASR::IntegerBinOp_t *op = down_cast<ASR::IntegerBinOp_t>(expr);
        return is_safe_expr(op->m_left) && is_safe_expr(op->m_right);
    }
    if (is_a<ASR::IntegerUnaryMinus_t>(*expr)) {
        return is_safe_expr(down_cast<ASR::IntegerUnaryMinus_t>(expr)->m_arg);
    }
    if (is_a<ASR::Cast_t>(*expr)) {
        ASR::Cast_t *cast = down_cast<ASR::Cast_t>(expr);
        return cast->m_kind == ASR::cast_kindType::IntegerToInteger
            && is_safe_expr(cast->m_arg);
    }
    if (is_a<ASR::ArraySize_t>(*expr)) {
        ASR::ArraySize_t *size = down_cast<ASR::ArraySize_t>(expr);
        return is_safe_expr(size->m_v)
            && (size->m_dim == nullptr || is_safe_expr(size->m_dim));
    }
    if (is_a<ASR::ArrayBound_t>(*expr)) {
        ASR::ArrayBound_t *bound = down_cast<ASR::ArrayBound_t>(expr);
        return is_safe_expr(bound->m_v) && is_safe_expr(bound->m_dim);
    }
    if (is_a<ASR::IntrinsicElementalFunction_t>(*expr)) {
        ASR::IntrinsicElementalFunction_t *intrinsic =
            down_cast<ASR::IntrinsicElementalFunction_t>(expr);
        for (size_t i = 0; i < intrinsic->n_args; i++) {
            if (!is_safe_expr(intrinsic->m_args[i])) {
                return false;
            }
        }
        return true;
    }
    if (is_a<ASR::StructInstanceMember_t>(*expr)) {
        return is_safe_expr(down_cast<ASR::StructInstanceMember_t>(expr)->m_v);
    }
    if (is_a<ASR::ArrayPhysicalCast_t>(*expr)) {
        return is_safe_expr(down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_arg);
    }
    if (is_a<ASR::ArrayItem_t>(*expr)) {
        ASR::ArrayItem_t *item = down_cast<ASR::ArrayItem_t>(expr);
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

bool is_data_only(ASR::array_physical_typeType physical) {
    return physical == ASR::array_physical_typeType::PointerArray
        || physical == ASR::array_physical_typeType::FixedSizeArray
        || physical == ASR::array_physical_typeType::SIMDArray
        || physical == ASR::array_physical_typeType::StringArraySinglePointer;
}

std::string runtime_expr_name(expr_t *expr) {
    if (!expr) {
        return "";
    }
    if (is_a<ASR::Var_t>(*expr)) {
        std::string name = symbol_name(symbol_get_past_external(
            down_cast<ASR::Var_t>(expr)->m_v));
        if (is_compiler_generated_name(name)) {
            return "";
        }
        return name;
    }
    if (is_a<ASR::IntegerConstant_t>(*expr)) {
        return std::to_string(down_cast<ASR::IntegerConstant_t>(expr)->m_n);
    }
    if (is_a<ASR::ArrayItem_t>(*expr)) {
        ASR::ArrayItem_t *item = down_cast<ASR::ArrayItem_t>(expr);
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
    if (is_a<ASR::StructInstanceMember_t>(*expr)) {
        ASR::StructInstanceMember_t *member =
            down_cast<ASR::StructInstanceMember_t>(expr);
        std::string base_name = runtime_expr_name(member->m_v);
        if (base_name.empty()) {
            return "";
        }
        std::string member_name = symbol_name(symbol_get_past_external(member->m_m));
        return base_name + "%" + member_name;
    }
    return "";
}

// A variable keeps the raw name. A component is spelled, and a
// compiler-generated name is left blank. Used for element messages.
std::string element_name(expr_t *expr) {
    if (is_a<ASR::Var_t>(*expr)) {
        return EXPR2VAR(expr)->m_name;
    }
    return runtime_expr_name(expr);
}

struct LabelSpec {
    std::string message;
    std::vector<expr_t*> spans;
    std::vector<expr_t*> args;
};

class Builder {
public:
    Allocator &al;

    explicit Builder(Allocator &al_) : al(al_) {}

    ttype_t *integer_type(const Location &loc, int kind) {
        return TYPE(ASR::make_Integer_t(al, loc, kind));
    }

    ttype_t *logical_type(const Location &loc) {
        return TYPE(ASR::make_Logical_t(al, loc, 4));
    }

    expr_t *i_const(const Location &loc, int64_t value, int kind) {
        return EXPR(ASR::make_IntegerConstant_t(
            al, loc, value, integer_type(loc, kind)));
    }

    expr_t *cast_int(expr_t *expr, int kind) {
        if (extract_kind_from_ttype_t(expr_type(expr)) == kind) {
            return expr;
        }
        return EXPR(ASR::make_Cast_t(al, expr->base.loc, expr,
            ASR::cast_kindType::IntegerToInteger,
            integer_type(expr->base.loc, kind), nullptr, nullptr));
    }

    expr_t *str_expr(const Location &loc, const std::string &text) {
        expr_t *len = EXPR(ASR::make_IntegerConstant_t(
            al, loc, static_cast<int64_t>(text.size()), integer_type(loc, 8)));
        ttype_t *str_type = TYPE(ASR::make_String_t(
            al, loc, 1, len, ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));
        return EXPR(ASR::make_StringConstant_t(al, loc, s2c(al, text), str_type));
    }

    expr_t *allocated_expr(const Location &loc, expr_t *expr) {
        Vec<expr_t*> args;
        args.reserve(al, 1);
        args.push_back(al, expr);
        return EXPR(ASR::make_IntrinsicImpureFunction_t(
            al, loc, static_cast<int64_t>(IntrinsicImpureFunctions::Allocated),
            args.p, args.n, 0, logical_type(loc), nullptr));
    }

    expr_t *not_allocated(const Location &loc, expr_t *expr) {
        return EXPR(ASR::make_LogicalNot_t(
            al, loc, allocated_expr(loc, expr), logical_type(loc), nullptr));
    }

    // Constant-folds the same way `get_bound` does, without diagnosing a
    // dimension that is out of range: the caller has already checked it.
    expr_t *make_bound(expr_t *array, int dim, bool upper) {
        const Location &loc = array->base.loc;
        expr_t *value = nullptr;
        dimension_t *dims = nullptr;
        size_t n_dims = extract_dimensions_from_ttype(expr_type(array), dims);
        if (dim >= 1 && static_cast<size_t>(dim) <= n_dims
                && dims[dim - 1].m_start && dims[dim - 1].m_length) {
            expr_t *start = expr_value(dims[dim - 1].m_start);
            expr_t *length = expr_value(dims[dim - 1].m_length);
            int64_t start_value = 0;
            int64_t length_value = 0;
            if (!upper && is_value_constant(start)
                    && extract_value(start, start_value)) {
                value = i_const(loc, start_value, 8);
            } else if (upper && is_value_constant(start)
                    && is_value_constant(length)
                    && extract_value(start, start_value)
                    && extract_value(length, length_value)) {
                value = i_const(loc, start_value + length_value - 1, 8);
            }
        }
        return EXPR(ASR::make_ArrayBound_t(
            al, loc, array, i_const(loc, dim, 4), integer_type(loc, 8),
            upper ? ASR::arrayboundType::UBound : ASR::arrayboundType::LBound,
            value));
    }

    stmt_t *make_check(const Location &loc, expr_t *cond,
            ASR::runtime_check_kindType kind, const std::string &var_name,
            const std::string &message, const std::vector<expr_t*> &args,
            const std::vector<LabelSpec> &label_specs) {
        Vec<expr_t*> arg_vec;
        arg_vec.reserve(al, args.size() + 1);
        for (expr_t *arg : args) {
            arg_vec.push_back(al, arg);
        }
        Vec<ASR::runtime_check_label_t> labels;
        labels.reserve(al, label_specs.size() + 1);
        for (const LabelSpec &spec : label_specs) {
            ASR::runtime_check_label_t label;
            label.loc = loc;
            label.m_primary = true;
            label.m_message = s2c(al, spec.message);
            Vec<expr_t*> spans;
            spans.reserve(al, spec.spans.size() + 1);
            for (expr_t *span : spec.spans) {
                spans.push_back(al, span);
            }
            label.m_spans = spans.p;
            label.n_spans = spans.size();
            Vec<expr_t*> label_args;
            label_args.reserve(al, spec.args.size() + 1);
            for (expr_t *arg : spec.args) {
                label_args.push_back(al, arg);
            }
            label.m_args = label_args.p;
            label.n_args = label_args.size();
            labels.push_back(al, label);
        }
        char *name = var_name.empty() ? nullptr : s2c(al, var_name);
        return STMT(ASR::make_RuntimeCheck_t(
            al, loc, cond, kind, name, s2c(al, message),
            arg_vec.p, arg_vec.size(), labels.p, labels.size()));
    }

    bool allocatable_descriptor(expr_t *expr) {
        ttype_t *type = expr_type(expr);
        return is_array(type) && is_allocatable(type)
            && extract_physical_type(type)
                == ASR::array_physical_typeType::DescriptorArray;
    }

    void build_element(expr_t *base, const ASR::array_index_t *args,
            size_t n_args, Vec<stmt_t*> &built) {
        // element_applicable already requires one scalar index per dimension.
        (void) n_args;
        const Location &loc = base->base.loc;
        ttype_t *base_type = expr_type(base);
        ASR::array_physical_typeType physical = extract_physical_type(base_type);
        bool data_only = is_data_only(physical);
        bool descriptor = physical == ASR::array_physical_typeType::DescriptorArray;
        dimension_t *dims = nullptr;
        size_t n_dims = extract_dimensions_from_ttype(base_type, dims);
        std::string name = element_name(base);
        // allocated() on a polymorphic descriptor does not read the flag the
        // LLVM element check reads, so that one case stays in the backend.
        bool polymorphic = is_class_type(extract_type(base_type))
            || is_unlimited_polymorphic_type(base);
        bool allocatable = descriptor && is_allocatable(base_type) && !polymorphic;
        if (allocatable) {
            std::string message = name.empty()
                ? "Array is indexed but not allocated."
                : "Array '%s' is indexed but not allocated.";
            std::vector<expr_t*> check_args;
            if (!name.empty()) {
                check_args.push_back(str_expr(loc, name));
            }
            built.push_back(al, make_check(loc, not_allocated(loc, base),
                ASR::runtime_check_kindType::Unallocated, name, message,
                check_args, {LabelSpec{"", {base}, {}}}));
        }
        std::string message = std::string(data_only ? "Runtime error: " : "")
            + "Array '%s' index out of bounds. Tried to access index %d of "
              "dimension %d, but valid range is %d to %d.";
        for (size_t i = 0; i < n_dims; i++) {
            expr_t *index8 = cast_int(args[i].m_right, 8);
            // The bound of this array, not the expression in its type. A
            // data-only array's type names the local that captured the
            // extent, and a copy of that expression keeps the local's
            // symbol when the element moves into another scope.
            expr_t *lower = make_bound(base, static_cast<int>(i + 1), false);
            expr_t *upper = make_bound(base, static_cast<int>(i + 1), true);
            expr_t *below = EXPR(ASR::make_IntegerCompare_t(
                al, loc, index8, ASR::cmpopType::Lt, lower,
                logical_type(loc), nullptr));
            expr_t *above = EXPR(ASR::make_IntegerCompare_t(
                al, loc, index8, ASR::cmpopType::Gt, upper,
                logical_type(loc), nullptr));
            expr_t *cond = EXPR(ASR::make_LogicalBinOp_t(
                al, loc, below, ASR::logicalbinopType::Or, above,
                logical_type(loc), nullptr));
            expr_t *dim = i_const(loc, static_cast<int64_t>(i + 1), 4);
            built.push_back(al, make_check(loc, cond,
                ASR::runtime_check_kindType::ArrayIndex, name, message,
                {str_expr(loc, name), cast_int(args[i].m_right, 4), dim,
                    cast_int(lower, 4), cast_int(upper, 4)},
                {LabelSpec{"", {base}, {}}}));
        }
    }

    stmt_t *unallocated_assignment_check(const Location &loc, expr_t *target,
            bool scalar_rhs) {
        std::string name = runtime_expr_name(target);
        bool hint = !scalar_rhs;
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
        std::vector<expr_t*> args;
        if (!name.empty()) {
            args.push_back(str_expr(loc, name));
        }
        return make_check(loc, not_allocated(loc, target),
            ASR::runtime_check_kindType::Unallocated, name, message, args,
            {LabelSpec{"not allocated here", {target}, {}}});
    }

    stmt_t *shape_check(const Location &loc, expr_t *target,
            expr_t **components, const ASR::array_extent_check_t &check,
            bool hint, const std::string &target_name) {
        expr_t *left = check.m_left == 0 ? target
            : components[check.m_left - 1];
        expr_t *right = components[check.m_right - 1];
        expr_t *cond = EXPR(ASR::make_IntegerCompare_t(
            al, loc, check.m_left_extent, ASR::cmpopType::NotEq,
            check.m_right_extent, logical_type(loc), nullptr));
        expr_t *dim = i_const(loc, check.m_dim, 4);
        std::vector<LabelSpec> labels = {
            LabelSpec{"LHS size is %d", {left}, {check.m_left_extent}},
            LabelSpec{"RHS size is %d", {right}, {check.m_right_extent}}
        };
        if (check.m_left != 0) {
            ASR::Variable_t *left_var = expr_to_variable_or_null(left);
            ASR::Variable_t *right_var = expr_to_variable_or_null(right);
            if (left_var && right_var) {
                expr_t *left_name = str_expr(loc, left_var->m_name);
                expr_t *right_name = str_expr(loc, right_var->m_name);
                return make_check(loc, cond,
                    ASR::runtime_check_kindType::ShapeMismatch, "",
                    "Array shape mismatch in binary operation with operands '%s' "
                    "and '%s'. Tried to match size %d of dimension %d of '%s' "
                    "with size %d of dimension %d of '%s'.",
                    {left_name, right_name, check.m_left_extent, dim, left_name,
                        check.m_right_extent, dim, right_name}, labels);
            }
            return make_check(loc, cond,
                ASR::runtime_check_kindType::ShapeMismatch, "",
                "Array shape mismatch in binary operation. Tried to match size "
                "%d of dimension %d of one argument with size %d of dimension "
                "%d of the other.",
                {check.m_left_extent, dim, check.m_right_extent, dim}, labels);
        }
        std::string message = "Array shape mismatch in assignment";
        std::vector<expr_t*> args;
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
};

bool element_applicable(expr_t *base, const ASR::array_index_t *args,
        size_t n_args, ttype_t *item_type) {
    if (n_args == 0 || item_type == nullptr || is_array(item_type)
            || is_array_indexed_with_array_indices(
                const_cast<ASR::array_index_t*>(args), n_args)) {
        return false;
    }
    for (size_t i = 0; i < n_args; i++) {
        expr_t *index = args[i].m_right;
        if (args[i].m_left || args[i].m_step || index == nullptr
                || !is_safe_expr(index)) {
            return false;
        }
        ttype_t *index_type = expr_type(index);
        if (!is_integer(*index_type) || is_array(index_type)) {
            return false;
        }
    }
    if (!(is_a<ASR::Var_t>(*base) || is_a<ASR::StructInstanceMember_t>(*base))
            || !is_safe_expr(base)) {
        return false;
    }
    ttype_t *base_type = expr_type(base);
    if (!is_array(base_type)) {
        return false;
    }
    ASR::array_physical_typeType physical = extract_physical_type(base_type);
    bool data_only = is_data_only(physical);
    bool descriptor = physical == ASR::array_physical_typeType::DescriptorArray;
    if (!data_only && !descriptor) {
        return false;
    }
    dimension_t *dims = nullptr;
    size_t n_dims = extract_dimensions_from_ttype(base_type, dims);
    if (n_args != n_dims) {
        return false;
    }
    if (data_only) {
        for (size_t i = 0; i < n_dims; i++) {
            if (dims[i].m_length == nullptr || !is_safe_expr(dims[i].m_length)) {
                return false;
            }
            if (dims[i].m_start && !is_safe_expr(dims[i].m_start)) {
                return false;
            }
        }
    }
    return true;
}

} // namespace

bool element_runtime_check_expected(expr_t *base, const array_index_t *args,
        size_t n_args, ttype_t *item_type, expr_t *value, bool in_bounds) {
    if (in_bounds || value != nullptr || base == nullptr) {
        return false;
    }
    return element_applicable(base, args, n_args, item_type);
}

void build_element_runtime_checks(Allocator &al, expr_t *base,
        const array_index_t *args, size_t n_args, ttype_t *item_type,
        expr_t *value, bool in_bounds, Vec<stmt_t*> &checks) {
    if (!runtime_bounds_checking()) {
        return;
    }
    if (!element_runtime_check_expected(base, args, n_args, item_type, value,
            in_bounds)) {
        return;
    }
    Builder builder(al);
    builder.build_element(base, args, n_args, checks);
}

asr_t *make_ArrayItem_t_checked(Allocator &al, const Location &loc,
        expr_t *v, array_index_t *args, size_t n_args, ttype_t *type,
        arraystorageType storage_format, expr_t *value, bool in_bounds) {
    Vec<stmt_t*> checks;
    checks.reserve(al, 2);
    build_element_runtime_checks(al, v, args, n_args, type, value, in_bounds,
        checks);
    return ASR::make_ArrayItem_t(al, loc, v, args, n_args, type, storage_format,
        value, in_bounds, checks.p, checks.n);
}

void rebuild_element_runtime_checks(Allocator &al, ASR::ArrayItem_t *item) {
    if (item == nullptr) {
        return;
    }
    Vec<stmt_t*> checks;
    checks.reserve(al, 2);
    build_element_runtime_checks(al, item->m_v, item->m_args, item->n_args,
        item->m_type, item->m_value, item->m_in_bounds, checks);
    item->m_runtime_checks = checks.p;
    item->n_runtime_checks = checks.n;
}

namespace {

// The array a check names, past a physical cast. A null expression is
// not a call.
bool names_function_call(ASR::expr_t *expr) {
    if (expr == nullptr) {
        return false;
    }
    expr = get_past_array_physical_cast(expr);
    return ASR::is_a<ASR::FunctionCall_t>(*expr);
}

// A check names a call when that call is the array whose bound or
// allocation it tests. A call in the index is the subscript, and it is
// left where the check already has it.
struct ArrayCallInCheck : public ASR::BaseWalkVisitor<ArrayCallInCheck> {
    bool found = false;

    void visit_ArrayBound(const ASR::ArrayBound_t &x) {
        if (names_function_call(x.m_v)) {
            found = true;
        }
    }

    void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t &x) {
        for (size_t i = 0; i < x.n_args; i++) {
            if (names_function_call(x.m_args[i])) {
                found = true;
            }
        }
    }
};

bool statement_names_array_call(const ASR::stmt_t *stmt) {
    if (stmt == nullptr || stmt->type != ASR::stmtType::RuntimeCheck) {
        return false;
    }
    const ASR::RuntimeCheck_t &check =
        *ASR::down_cast<ASR::RuntimeCheck_t>(stmt);
    for (size_t i = 0; i < check.n_labels; i++) {
        const ASR::runtime_check_label_t &label = check.m_labels[i];
        for (size_t s = 0; s < label.n_spans; s++) {
            if (names_function_call(label.m_spans[s])) {
                return true;
            }
        }
    }
    ArrayCallInCheck walk;
    if (check.m_cond != nullptr) {
        walk.visit_expr(*check.m_cond);
    }
    for (size_t i = 0; i < check.n_args && !walk.found; i++) {
        if (check.m_args[i] != nullptr) {
            walk.visit_expr(*check.m_args[i]);
        }
    }
    return walk.found;
}

} // namespace

bool element_checks_name_array_call(const ASR::ArrayItem_t *item) {
    if (item == nullptr) {
        return false;
    }
    for (size_t i = 0; i < item->n_runtime_checks; i++) {
        if (statement_names_array_call(item->m_runtime_checks[i])) {
            return true;
        }
    }
    return false;
}

void append_shape_runtime_checks(Allocator &al, const Location &loc,
        expr_t *target, expr_t **components, size_t n_components,
        array_extent_check_t *extent_checks, size_t n_extent_checks,
        bool move_allocation, bool scalar_rhs, Vec<stmt_t*> &out) {
    if (!runtime_bounds_checking() || target == nullptr) {
        return;
    }
    Builder builder(al);
    bool alloc_desc = builder.allocatable_descriptor(target);
    std::string target_name = runtime_expr_name(target);
    if (alloc_desc && !move_allocation) {
        out.push_back(al, builder.unallocated_assignment_check(
            target->base.loc, target, scalar_rhs));
    }
    Vec<stmt_t*> tail;
    tail.reserve(al, n_extent_checks + 1);
    for (size_t i = 0; i < n_extent_checks; i++) {
        tail.push_back(al, builder.shape_check(loc, target, components,
            extent_checks[i], alloc_desc, target_name));
    }
    if (tail.size() == 0) {
        return;
    }
    if (alloc_desc && move_allocation) {
        out.push_back(al, STMT(ASR::make_If_t(
            al, loc, nullptr, builder.allocated_expr(loc, target),
            tail.p, tail.size(), nullptr, 0)));
    } else {
        for (size_t i = 0; i < tail.size(); i++) {
            out.push_back(al, tail[i]);
        }
    }
    (void) n_components;
}

// True when this unallocated check still calls allocated() on an array that
// is no longer an allocatable descriptor. A pass that promotes the array
// leaves the check behind, and allocated() on the plain array is not that
// test. A check whose condition was already rewritten is left as it is.
bool stale_unallocated_check(const ASR::RuntimeCheck_t &check) {
    if (check.m_kind != ASR::runtime_check_kindType::Unallocated) {
        return false;
    }
    ASR::expr_t *cond = check.m_cond;
    if (cond != nullptr && ASR::is_a<ASR::LogicalNot_t>(*cond)) {
        cond = ASR::down_cast<ASR::LogicalNot_t>(cond)->m_arg;
    }
    if (cond == nullptr
            || !ASR::is_a<ASR::IntrinsicImpureFunction_t>(*cond)) {
        return false;
    }
    const ASR::IntrinsicImpureFunction_t &fn =
        *ASR::down_cast<ASR::IntrinsicImpureFunction_t>(cond);
    if (fn.m_impure_intrinsic_id != static_cast<int64_t>(
                ASRUtils::IntrinsicImpureFunctions::Allocated)
            || fn.n_args != 1 || fn.m_args[0] == nullptr) {
        return false;
    }
    ASR::expr_t *arg = ASRUtils::get_past_array_physical_cast(fn.m_args[0]);
    ASR::ttype_t *type = ASRUtils::expr_type(arg);
    return !(ASRUtils::is_allocatable(type) && ASRUtils::is_array(type)
        && ASRUtils::extract_physical_type(type)
            == ASR::array_physical_typeType::DescriptorArray);
}

void fill_missing_element_runtime_checks(Allocator &al,
        ASR::TranslationUnit_t &unit) {
    if (!runtime_bounds_checking()) {
        return;
    }
    struct Filler : public ASR::BaseWalkVisitor<Filler> {
        Allocator &al;
        explicit Filler(Allocator &al_) : al(al_) {}

        void visit_RuntimeCheck(const ASR::RuntimeCheck_t &x) {
            if (stale_unallocated_check(x)) {
                const Location &loc = x.base.base.loc;
                const_cast<ASR::RuntimeCheck_t&>(x).m_cond = EXPR(
                    ASR::make_LogicalConstant_t(al, loc, false,
                        TYPE(ASR::make_Logical_t(al, loc, 4))));
                return;
            }
            ASR::BaseWalkVisitor<Filler>::visit_RuntimeCheck(x);
        }

        void visit_ArrayItem(const ASR::ArrayItem_t &x) {
            ASR::ArrayItem_t *item = const_cast<ASR::ArrayItem_t*>(&x);
            if (item->n_runtime_checks > 0) {
                Vec<ASR::stmt_t*> kept;
                kept.reserve(al, item->n_runtime_checks);
                for (size_t i = 0; i < item->n_runtime_checks; i++) {
                    ASR::stmt_t *check = item->m_runtime_checks[i];
                    if (ASR::is_a<ASR::RuntimeCheck_t>(*check)
                            && stale_unallocated_check(
                                *ASR::down_cast<ASR::RuntimeCheck_t>(check))) {
                        continue;
                    }
                    kept.push_back(al, check);
                }
                if (kept.n != item->n_runtime_checks) {
                    item->m_runtime_checks = kept.p;
                    item->n_runtime_checks = kept.n;
                }
            }
            if (item->n_runtime_checks == 0
                    && element_runtime_check_expected(item->m_v, item->m_args,
                        item->n_args, item->m_type, item->m_value,
                        item->m_in_bounds)) {
                Vec<ASR::stmt_t*> checks;
                checks.reserve(al, 2);
                build_element_runtime_checks(al, item->m_v, item->m_args,
                    item->n_args, item->m_type, item->m_value,
                    item->m_in_bounds, checks);
                item->m_runtime_checks = checks.p;
                item->n_runtime_checks = checks.n;
            }
            ASR::BaseWalkVisitor<Filler>::visit_ArrayItem(x);
        }
    };
    Filler filler(al);
    filler.visit_TranslationUnit(unit);
}

} // namespace ASRUtils

} // namespace LCompilers
