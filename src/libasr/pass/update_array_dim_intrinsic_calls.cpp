#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/asr_builder.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/intrinsic_array_function_registry.h>
#include <libasr/pass/update_array_dim_intrinsic_calls.h>


namespace LCompilers {

/*

The following class implements replacer methods for replacing
calls to intrinsic functions (which provide dimensional information
of arrays like size) with the actual result. This pass does it for arrays
which are input arguments to a procedure, and the dimensional information
in their type is not empty (replace_declared_array_inquiries does it for
given arrays in a declaration). See the example below,

subrotuine copy(x, y, n)
    integer, intent(in) :: n
    integer, intent(in) :: x(n)
    integer, intent(in) :: y(n)
    do i = 1, size(x)
        do j  = 1, size(y)
            print *, x(i) + y(j)
        end do
    end do
end subroutine

converted to,

subrotuine copy(x, y, n)
    integer, intent(in) :: n
    integer, intent(in) :: x(n)
    integer, intent(in) :: y(n)
    do i = 1, n
        do j  = 1, n
            print *, x(i) + y(j)
        end do
    end do
end subroutine

*/
class ReplaceArrayDimIntrinsicCalls: public ASR::BaseExprReplacer<ReplaceArrayDimIntrinsicCalls> {

    private:

    Allocator& al;
    bool fast;

    public:

    // Device code keeps the declared extents (see entry_initialized_locals).
    bool zero_extent_bounds = true;

    // If set, the inquiries about these arrays, whose bounds are declared,
    // are replaced instead of those about dummy arguments, and a size of
    // zero extent is 0, also when its declared extent is negative.
    const std::set<ASR::symbol_t*>* arrays = nullptr;
    bool replace_function_param_arrays = false;
    bool replaced = false;

    ReplaceArrayDimIntrinsicCalls(Allocator& al_, bool fast_) : al(al_), fast(fast_)
    {}

    static bool is_explicit_shape_array(ASR::ttype_t* type) {
        if( !type || !ASR::is_a<ASR::Array_t>(*type) ) return false;
        ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(type);
        if( array_t->m_physical_type == ASR::array_physical_typeType::AssumedRankArray ) return false;
        if( array_t->n_dims == 0 ) return false;
        for( size_t i = 0; i < array_t->n_dims; i++ ) {
            if( array_t->m_dims[i].m_start == nullptr ||
                    array_t->m_dims[i].m_length == nullptr ) return false;
        }
        return true;
    }

    // Whether the inquiries about `var` are replaced. Without `arrays`,
    // they are if `argument` (whether `var` is a dummy argument that this
    // pass handles) is true.
    bool is_replaced(ASR::expr_t* var, bool argument) {
        if( arrays != nullptr ) {
            return arrays->count(ASR::down_cast<ASR::Var_t>(var)->m_v) > 0;
        }
        return argument;
    }

    // The extent `length` of a dimension, of kind `type`
    ASR::expr_t* extent(ASR::expr_t* length, ASR::ttype_t* type,
            const Location& loc) {
        if( ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(length)) !=
                ASRUtils::extract_kind_from_ttype_t(type) ) {
            length = ASRUtils::EXPR(ASRUtils::make_Cast_t_value(al,
                loc, length, ASR::cast_kindType::IntegerToInteger, type));
        }
        if( arrays != nullptr || replace_function_param_arrays ) {
            ASRUtils::ASRBuilder b(al, loc);
            length = b.Max(length, b.i_t(0, type));
        }
        return length;
    }

    // The size of an array section follows from its subscripts, so it is
    // computed here and the backend only reads the sizes of the arrays it
    // stores. A `dim` known only at run time selects among the extents
    // with `merge(extent 1, merge(extent 2, ..., dim == 2), dim == 1)`.
    ASR::expr_t* section_size(ASR::expr_t* section, ASR::expr_t* dim,
            ASR::ttype_t* type, const Location& loc) {
        int64_t dim_value = -1;
        if( dim == nullptr || ASRUtils::extract_value(
                ASRUtils::expr_value(dim), dim_value) ) {
            return ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(al, loc,
                section, dim, type, nullptr, false));
        }
        ASRUtils::ASRBuilder b(al, loc);
        ASR::ttype_t* dim_type = ASRUtils::expr_type(dim);
        size_t rank = ASRUtils::extract_n_dims_from_ttype(
            ASRUtils::expr_type(section));
        auto extent = [&](size_t i) {
            return ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(al, loc,
                section, b.i_t(i, dim_type), type, nullptr, false));
        };
        ASR::expr_t* size = extent(rank);
        for( size_t i = rank - 1; i >= 1; i-- ) {
            Vec<ASR::expr_t*> merge_args; merge_args.reserve(al, 3);
            merge_args.push_back(al, extent(i));
            merge_args.push_back(al, size);
            merge_args.push_back(al, b.Eq(dim, b.i_t(i, dim_type)));
            diag::Diagnostics diag;
            ASR::asr_t* merged = ASRUtils::Merge::create_Merge(al, loc,
                merge_args, diag);
            // Two integer extents of `type` and a logical test cannot be
            // rejected by Merge.
            LCOMPILERS_ASSERT(merged != nullptr && !diag.has_error());
            size = ASRUtils::EXPR(merged);
        }
        return size;
    }

    // A bound or length is copied out of the type of the array for each use,
    // so that a later pass rewriting the expression in the body (e.g.
    // inlining a call in max(0, f(n))) leaves the type unchanged.
    ASR::expr_t* copy_of(ASR::expr_t* expr) {
        ASRUtils::ExprStmtDuplicator duplicator(al);
        return duplicator.duplicate_expr(expr);
    }

    void replace_ArraySize(ASR::ArraySize_t* x) {
        ASR::expr_t* size_v = ASRUtils::get_expr_size_expr(x->m_v);
        if( fast && !x->m_value && !x->m_dim && size_v &&
                ASRUtils::extract_n_dims_from_ttype(
                    ASRUtils::expr_type(size_v)) == 1 &&
                ASRUtils::extract_physical_type(ASRUtils::expr_type(size_v)) !=
                    ASR::array_physical_typeType::AssumedRankArray ) {
            ASRUtils::ASRBuilder b(al, x->base.base.loc);
            x->m_dim = b.i32(1);
        }
        if( x->m_value == nullptr && size_v != nullptr &&
                ASR::is_a<ASR::ArraySection_t>(*size_v) ) {
            *current_expr = section_size(size_v, x->m_dim, x->m_type,
                x->base.base.loc);
            return ;
        }
        // size(a(v)) is the size of the vector subscript, including a nested
        // one such as k(t(:,1)). get_expr_size_expr does not return an
        // ArrayItem, so the section case above never sees it, and codegen
        // cannot lower ArraySize of that ArrayItem.
        ASR::expr_t* inquired = x->m_v;
        while( inquired && ASR::is_a<ASR::ArrayPhysicalCast_t>(*inquired) ) {
            inquired = ASR::down_cast<ASR::ArrayPhysicalCast_t>(inquired)->m_arg;
        }
        if( x->m_value == nullptr && inquired &&
                ASR::is_a<ASR::ArrayItem_t>(*inquired) &&
                ASRUtils::is_array_indexed_with_array_indices(
                    ASR::down_cast<ASR::ArrayItem_t>(inquired)) ) {
            *current_expr = section_size(inquired, x->m_dim, x->m_type,
                x->base.base.loc);
            return ;
        }
        ASR::expr_t* x_m_v = x->m_v;
        while( x_m_v && ASR::is_a<ASR::ArrayPhysicalCast_t>(*x_m_v) ) {
            x_m_v = ASR::down_cast<ASR::ArrayPhysicalCast_t>(x_m_v)->m_arg;
        }
        if ( x_m_v && ASR::is_a<ASR::Cast_t>(*x_m_v) ) {
            ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(x_m_v);
            if( ASR::is_a<ASR::Var_t>(*cast->m_arg) ||
                    (replace_function_param_arrays && ASR::is_a<ASR::FunctionParam_t>(*cast->m_arg)) ) {
                x_m_v = cast->m_arg;
            }
        }
        bool is_var = x_m_v && ASR::is_a<ASR::Var_t>(*x_m_v);
        bool is_param = replace_function_param_arrays && x_m_v &&
            ASR::is_a<ASR::FunctionParam_t>(*x_m_v);
        if( (!is_var && !is_param) ||
            (x->m_dim != nullptr && !ASRUtils::is_value_constant(x->m_dim)) ) {
            return ;
        }

        ASR::ttype_t* array_type = ASRUtils::expr_type(x_m_v);
        ASR::dimension_t* dims = nullptr;
        int n = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(array_type, dims));
        bool should_replace = false;
        if( is_var ) {
            ASR::Variable_t* v = ASRUtils::EXPR2VAR(x_m_v);
            bool is_argument = v->m_intent == ASRUtils::intent_in || v->m_intent == ASRUtils::intent_out || v->m_intent == ASRUtils::intent_inout;
            should_replace = is_replaced(x_m_v, is_argument);
        } else {
            should_replace = is_explicit_shape_array(array_type);
        }
        if( !(n > 0 && should_replace &&
              !ASRUtils::is_dimension_empty(dims, n)) ) {
            return ;
        }
        if( x->m_dim != nullptr ) {
            int64_t dim = -1;
            ASRUtils::extract_value(x->m_dim, dim);
            // The extent is declared with a kind of its own, as for `a(n)`
            // with an integer(8) `n`, and SIZE returns its own kind
            *current_expr = extent(copy_of(dims[dim - 1].m_length), x->m_type,
                x->base.base.loc);
            replaced = true;
            return ;
        }

        ASR::expr_t* array_size = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                    al, x->base.base.loc, 1, x->m_type));
        for( int i = 0; i < n; i++ ) {
            ASR::expr_t* dim_length = (arrays != nullptr || replace_function_param_arrays)
                ? extent(copy_of(dims[i].m_length), x->m_type, x->base.base.loc)
                : ASRUtils::EXPR(ASR::make_Cast_t(
                al, x->base.base.loc, copy_of(dims[i].m_length), ASR::cast_kindType::IntegerToInteger, x->m_type, nullptr, nullptr));

            array_size = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, x->base.base.loc,
                            array_size, ASR::binopType::Mul, dim_length, x->m_type,
                            nullptr));
        }
        *current_expr = array_size;
        replaced = true;
    }

    void replace_ArrayBound(ASR::ArrayBound_t* x) {
        ASR::expr_t* x_m_v = x->m_v;
        while( x_m_v && ASR::is_a<ASR::ArrayPhysicalCast_t>(*x_m_v) ) {
            x_m_v = ASR::down_cast<ASR::ArrayPhysicalCast_t>(x_m_v)->m_arg;
        }
        bool is_var = x_m_v && ASR::is_a<ASR::Var_t>(*x_m_v);
        bool is_param = replace_function_param_arrays && x_m_v &&
            ASR::is_a<ASR::FunctionParam_t>(*x_m_v);
        if( (!is_var && !is_param) ||
            !ASRUtils::is_value_constant(x->m_dim) ) {
            return ;
        }

        ASR::ttype_t* array_type = ASRUtils::expr_type(x_m_v);
        ASR::dimension_t* dims = nullptr;
        int n = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(array_type, dims));
        bool should_replace = false;
        if( is_var ) {
            ASR::Variable_t* v = ASRUtils::EXPR2VAR(x_m_v);
            should_replace = is_replaced(x_m_v, ASRUtils::is_arg_dummy(v->m_intent));
        } else {
            should_replace = is_explicit_shape_array(array_type);
        }
        if( !(n > 0 && should_replace &&
              !ASRUtils::is_dimension_empty(dims, n)) ) {
            return ;
        }
        int64_t dim = -1;
        ASRUtils::extract_value(x->m_dim, dim);
        ASRUtils::ASRBuilder b(al, x->base.base.loc);
        ASR::expr_t* length = copy_of(dims[dim - 1].m_length);
        ASR::expr_t* start = copy_of(dims[dim - 1].m_start);
        length = b.t2t(length, ASRUtils::expr_type(length), x->m_type);
        start = b.t2t(start, ASRUtils::expr_type(start), x->m_type);
        ASR::expr_t* bound = nullptr;
        if( x->m_bound == ASR::arrayboundType::LBound ) {
            bound = start;
        } else {
            ASR::expr_t* ub = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al,
                                x->base.base.loc, length,
                                ASR::binopType::Add, start,
                                x->m_type, nullptr));
            ASR::expr_t* const_1 = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
                                        x->base.base.loc, 1, x->m_type));
            bound = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, x->base.base.loc,
                                ub, ASR::binopType::Sub, const_1, x->m_type, nullptr));
        }
        // A dimension of zero extent has the bounds 1 and 0 (Fortran 2018,
        // 16.9.109 and 16.9.196). The extent of a dimension that starts at 1
        // is never negative, so only other starts need the test.
        int64_t length_value = 0, start_value = 0;
        bool constant_length = ASRUtils::extract_value(
            ASRUtils::expr_value(dims[dim - 1].m_length), length_value);
        bool unit_start = ASRUtils::extract_value(
            ASRUtils::expr_value(dims[dim - 1].m_start), start_value)
            && start_value == 1;
        if( zero_extent_bounds && !unit_start
                && !(constant_length && length_value > 0) ) {
            ASR::expr_t* empty_bound = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                al, x->base.base.loc,
                x->m_bound == ASR::arrayboundType::LBound ? 1 : 0, x->m_type));
            if( constant_length ) {
                bound = empty_bound;
            } else {
                bound = ASRUtils::EXPR(ASR::make_IfExp_t(al, x->base.base.loc,
                    b.Gt(copy_of(length), ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, x->base.base.loc, 0, x->m_type))),
                    bound, empty_bound, x->m_type, nullptr));
            }
        }
        *current_expr = bound;
        replaced = true;
    }

    // SHAPE of one of `arrays` is the array of its extents
    void replace_IntrinsicArrayFunction(ASR::IntrinsicArrayFunction_t* x) {
        ASR::expr_t* array = x->n_args > 0 ? x->m_args[0] : nullptr;
        while( array && ASR::is_a<ASR::ArrayPhysicalCast_t>(*array) ) {
            array = ASR::down_cast<ASR::ArrayPhysicalCast_t>(array)->m_arg;
        }
        bool is_var_replaced = arrays != nullptr && array != nullptr &&
            ASR::is_a<ASR::Var_t>(*array) && is_replaced(array, false);
        bool is_param_replaced = replace_function_param_arrays && array != nullptr &&
            ASR::is_a<ASR::FunctionParam_t>(*array) &&
            is_explicit_shape_array(ASRUtils::expr_type(array));
        if( x->m_arr_intrinsic_id !=
                static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Shape) ||
                (!is_var_replaced && !is_param_replaced) ) {
            ASR::BaseExprReplacer<ReplaceArrayDimIntrinsicCalls>::replace_IntrinsicArrayFunction(x);
            return ;
        }
        ASR::dimension_t* dims = nullptr;
        size_t n = ASRUtils::extract_dimensions_from_ttype(
            ASRUtils::expr_type(array), dims);
        ASR::ttype_t* extent_type = ASRUtils::extract_type(x->m_type);
        Vec<ASR::expr_t*> extents; extents.reserve(al, n);
        for( size_t i = 0; i < n; i++ ) {
            extents.push_back(al, extent(copy_of(dims[i].m_length),
                extent_type, x->base.base.loc));
        }
        *current_expr = ASRUtils::EXPR(ASRUtils::make_ArrayConstructor_t_util(
            al, x->base.base.loc, extents.p, extents.n,
            ASRUtils::duplicate_type(al, x->m_type), ASR::arraystorageType::ColMajor));
        replaced = true;
    }

};

/*
This class implements call_replacer method which calls the
ReplaceArrayDimIntrinsicCalls.replace_expr method on all the expressions
present in the ASR.
*/
class ArrayDimIntrinsicCallsVisitor : public ASR::CallReplacerOnExpressionsVisitor<ArrayDimIntrinsicCallsVisitor>
{
    private:

        ReplaceArrayDimIntrinsicCalls replacer;

    public:

        ArrayDimIntrinsicCallsVisitor(Allocator& al_, bool fast_) : replacer(al_, fast_) {}

        void call_replacer() {
            replacer.current_expr = current_expr;
            replacer.replace_expr(*current_expr);
        }

        void visit_Variable(const ASR::Variable_t& x) {
            bool entry_initialized = ASRUtils::is_entry_initialized_local(x);
            ASR::CallReplacerOnExpressionsVisitor<ArrayDimIntrinsicCallsVisitor>::visit_Variable(x);
            if (entry_initialized && ASRUtils::is_value_constant(x.m_symbolic_value)) {
                ASR::Variable_t& xx = const_cast<ASR::Variable_t&>(x);
                xx.m_value = ASRUtils::expr_value(xx.m_symbolic_value);
                xx.m_storage = ASR::storage_typeType::Parameter;
            }
        }

        void visit_Function(const ASR::Function_t& x) {
            bool zero_extent_bounds = replacer.zero_extent_bounds;
            replacer.zero_extent_bounds = !ASRUtils::is_device_only_function(x);
            ASR::CallReplacerOnExpressionsVisitor<ArrayDimIntrinsicCallsVisitor>::visit_Function(x);
            replacer.zero_extent_bounds = zero_extent_bounds;
        }

};

// Replaces the inquiries about `arrays` in the declarations of a symbol
class DeclaredArrayInquiriesVisitor : public ASR::CallReplacerOnExpressionsVisitor<DeclaredArrayInquiriesVisitor>
{
    private:

        ReplaceArrayDimIntrinsicCalls replacer;

    public:

        DeclaredArrayInquiriesVisitor(Allocator& al_,
                const std::set<ASR::symbol_t*>& arrays) : replacer(al_, false) {
            replacer.arrays = &arrays;
        }

        void call_replacer() {
            replacer.current_expr = current_expr;
            replacer.replace_expr(*current_expr);
        }

};

void replace_declared_array_inquiries(Allocator &al, ASR::symbol_t *sym,
        const std::set<ASR::symbol_t*> &arrays) {
    DeclaredArrayInquiriesVisitor v(al, arrays);
    v.visit_symbol(*sym);
}

void replace_declared_array_inquiries(Allocator &al, ASR::ttype_t *type,
        const std::set<ASR::symbol_t*> &arrays) {
    DeclaredArrayInquiriesVisitor v(al, arrays);
    v.visit_ttype(*type);
}

bool replace_declared_array_inquiries(Allocator &al, ASR::expr_t *&expr,
        const std::set<ASR::symbol_t*> &arrays, bool replace_function_params) {
    ReplaceArrayDimIntrinsicCalls replacer(al, false);
    replacer.arrays = &arrays;
    replacer.replace_function_param_arrays = replace_function_params;
    replacer.current_expr = &expr;
    replacer.replace_expr(expr);
    return replacer.replaced;
}

void pass_update_array_dim_intrinsic_calls(Allocator &al, ASR::TranslationUnit_t &unit,
                                           const LCompilers::PassOptions& pass_options) {
    ArrayDimIntrinsicCallsVisitor v(al, pass_options.fast);
    v.visit_TranslationUnit(unit);
    PassUtils::UpdateDependenciesVisitor u(al);
    u.visit_TranslationUnit(unit);
}

} // namespace LCompilers
