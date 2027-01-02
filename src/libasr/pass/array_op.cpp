#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/replace_array_op.h>
#include <libasr/pass/array_struct_temporary.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/intrinsic_array_function_registry.h>
#include <libasr/pass/intrinsic_subroutines.h>

#include <libasr/asr_builder.h>

#include <vector>

namespace LCompilers {

bool is_parameter_designator(ASR::expr_t* expr) {
    while (expr != nullptr) {
        if (ASR::is_a<ASR::Var_t>(*expr)) {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(expr)->m_v);
            return ASR::is_a<ASR::Variable_t>(*sym) &&
                ASR::down_cast<ASR::Variable_t>(sym)->m_storage ==
                    ASR::storage_typeType::Parameter;
        }
        if (ASR::is_a<ASR::StructInstanceMember_t>(*expr)) {
            expr = ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_v;
        } else if (ASR::is_a<ASR::ArrayItem_t>(*expr)) {
            expr = ASR::down_cast<ASR::ArrayItem_t>(expr)->m_v;
        } else if (ASR::is_a<ASR::ArraySection_t>(*expr)) {
            expr = ASR::down_cast<ASR::ArraySection_t>(expr)->m_v;
        } else {
            return false;
        }
    }
    return false;
}

static bool is_vector_subscript(const ASR::array_index_t& index) {
    return index.m_left == nullptr && index.m_step == nullptr &&
        index.m_right != nullptr &&
        ASRUtils::is_array(ASRUtils::expr_type(index.m_right));
}

static bool is_scalar_subscript(const ASR::array_index_t& index) {
    return index.m_left == nullptr && index.m_step == nullptr &&
        !is_vector_subscript(index);
}

// True if `x` is an inquiry with a scalar result whatever the rank of its
// arguments is, so that they are not operands of an elementwise expression.
static bool is_scalar_inquiry(const ASR::IntrinsicElementalFunction_t& x) {
    switch (static_cast<ASRUtils::IntrinsicElementalFunctions>(x.m_intrinsic_id)) {
        case ASRUtils::IntrinsicElementalFunctions::StorageSize:
        case ASRUtils::IntrinsicElementalFunctions::SameTypeAs:
        case ASRUtils::IntrinsicElementalFunctions::ExtendsTypeOf:
            return true;
        default:
            return false;
    }
}

static bool is_scalar_inquiry(const ASR::IntrinsicImpureFunction_t& x) {
    return x.m_impure_intrinsic_id ==
        static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated);
}

template <typename T>
static ASR::expr_t* get_presence_flag(const T& x, size_t i);

class ArrayVarAddressReplacer: public ASR::BaseExprReplacer<ArrayVarAddressReplacer> {

    public:

    Allocator& al;
    Vec<ASR::expr_t**>& vars;
    // Whether a section is an array operand of its own, which the loop
    // indexes through its base array, rather than a reference to one
    bool collect_sections;

    ArrayVarAddressReplacer(Allocator& al_, Vec<ASR::expr_t**>& vars_,
            bool collect_sections_=false):
        al(al_), vars(vars_), collect_sections(collect_sections_) {
        call_replacer_on_value = false;
    }

    void replace_ArraySection(ASR::ArraySection_t* x) {
        if( collect_sections || ASRUtils::is_array_indexed_with_array_indices(x) ) {
            vars.push_back(al, current_expr);
            return ;
        }
        ASR::BaseExprReplacer<ArrayVarAddressReplacer>::replace_ArraySection(x);
    }

    void replace_ArraySize(ASR::ArraySize_t* /*x*/) {

    }

    void replace_ArrayBound(ASR::ArrayBound_t* /*x*/) {

    }

    void replace_ArrayRank(ASR::ArrayRank_t* /*x*/) {

    }

    void replace_ArrayIsContiguous(ASR::ArrayIsContiguous_t* /*x*/) {

    }

    void replace_TypeInquiry(ASR::TypeInquiry_t* /*x*/) {
        // An inquiry about the type of an array, such as tiny(a), is a scalar.
    }

    void replace_StringLen(ASR::StringLen_t* /*x*/) {
        // LEN of a character array is a scalar inquiry, like SIZE; its
        // array argument is not an elemental operand of the expression.
    }

    void replace_Var(ASR::Var_t* x) {
        if( ASRUtils::is_array(ASRUtils::expr_type(&x->base)) ) {
            vars.push_back(al, current_expr);
        }
    }

    void replace_PointerAssociated(ASR::PointerAssociated_t* /*x*/) {

    }

    void replace_IntrinsicElementalFunction(ASR::IntrinsicElementalFunction_t* x) {
        if( !is_scalar_inquiry(*x) ) {
            ASR::BaseExprReplacer<ArrayVarAddressReplacer>::replace_IntrinsicElementalFunction(x);
        }
    }

    void replace_StructInstanceMember(ASR::StructInstanceMember_t* x) {
        if( !ASRUtils::is_array(x->m_type) ) {
            return ;
        }
        if( ASRUtils::is_array(ASRUtils::symbol_type(x->m_m)) ) {
            vars.push_back(al, current_expr);
        } else {
            ASR::BaseExprReplacer<ArrayVarAddressReplacer>::replace_StructInstanceMember(x);
        }
    }

    void replace_ArrayItem(ASR::ArrayItem_t* x) {
        if( ASRUtils::is_array(x->m_type) &&
            ASRUtils::is_array_indexed_with_array_indices(x) ) {
            vars.push_back(al, current_expr);
            return ;
        }
        // `w%u(2)` with `w` an array is an array although its subscripts are
        // scalar: they select one element of the component out of every
        // element of the base, so the shape comes from the base. Descend
        // past the component to the base array, so that the loop indexes
        // the array the shape actually comes from.
        if( !ASRUtils::is_array(x->m_type) ||
            ASRUtils::struct_base_lending_shape(x) == nullptr ) {
            return ;
        }
        ASR::StructInstanceMember_t* member =
            ASR::down_cast<ASR::StructInstanceMember_t>(x->m_v);
        ASR::expr_t** slot = &member->m_v;
        ASR::expr_t* node = member->m_v;
        // The subscripts consumed the rank of every component they index,
        // so the shape comes from the array below them, not from the
        // component expression itself: `a%x(2)` is shaped like `a`, not
        // like the rank-two `a%x`, and `a%x(2)%u(2)` likewise. Descend
        // past an array component selected out of an array base, and past
        // an element selection that lends the shape of its own base,
        // until reaching the expression the loops should index.
        while( true ) {
            if( ASR::is_a<ASR::Var_t>(*node) ) {
                break;
            }
            if( ASR::is_a<ASR::StructInstanceMember_t>(*node) ) {
                ASR::StructInstanceMember_t* sim =
                    ASR::down_cast<ASR::StructInstanceMember_t>(node);
                if( ASRUtils::is_array(ASRUtils::symbol_type(sim->m_m)) &&
                    ASRUtils::is_array(ASRUtils::expr_type(sim->m_v)) ) {
                    slot = &sim->m_v;
                    node = sim->m_v;
                    continue;
                }
                break;
            }
            if( ASR::is_a<ASR::ArrayItem_t>(*node) ) {
                ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(node);
                if( ASRUtils::is_array(item->m_type) &&
                    ASRUtils::struct_base_lending_shape(item) != nullptr ) {
                    slot = &item->m_v;
                    node = item->m_v;
                    continue;
                }
            }
            break;
        }
        current_expr = slot;
        BaseExprReplacer<ArrayVarAddressReplacer>::replace_expr(node);
    }

    void replace_FunctionCall(ASR::FunctionCall_t* x) {
        if( !ASRUtils::is_elemental(x->m_name) ) {
            return ;
        }

        // The first array gives the loop its extents, so the arrays of
        // optional dummies, which can be absent, come last.
        ASR::expr_t** current_expr_copy = current_expr;
        for( bool maybe_absent: {false, true} ) {
            for( size_t i = 0; i < x->n_args; i++ ) {
                if( x->m_args[i].m_value != nullptr &&
                        (get_presence_flag(*x, i) != nullptr) == maybe_absent ) {
                    current_expr = &(x->m_args[i].m_value);
                    replace_expr(x->m_args[i].m_value);
                }
            }
            if( !maybe_absent && x->m_dt != nullptr ) {
                current_expr = &(x->m_dt);
                replace_expr(x->m_dt);
            }
        }
        current_expr = current_expr_copy;
    }

    void replace_IntrinsicArrayFunction(ASR::IntrinsicArrayFunction_t* /*x*/) {
        // Do not descend into intrinsic array functions (reductions like
        // MaxVal, MinVal, Sum, etc.) because they operate on whole arrays
        // and their array arguments must not be replaced with element accesses.
    }

    void replace_IntrinsicImpureFunction(ASR::IntrinsicImpureFunction_t* /*x*/) {
        // Do not descend into impure intrinsic functions (e.g. etime) because
        // their whole-array arguments must not be replaced with element accesses.
    }

    void replace_BitCast(ASR::BitCast_t* x) {
        if( !ASRUtils::is_array(x->m_type) ) {
            // A scalar-result BitCast (transfer with a scalar mold) reads its
            // source as a whole to produce a single scalar; do not replace an
            // array source with element accesses.
            return ;
        }
        ASR::BaseExprReplacer<ArrayVarAddressReplacer>::replace_BitCast(x);
    }

};

class ArrayVarAddressCollector: public ASR::CallReplacerOnExpressionsVisitor<ArrayVarAddressCollector> {

    private:

    ArrayVarAddressReplacer replacer;

    public:

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.replace_expr(*current_expr);
    }

    ArrayVarAddressCollector(Allocator& al_, Vec<ASR::expr_t**>& vars_,
            bool collect_sections=false):
        replacer(al_, vars_, collect_sections) {
        visit_expr_after_replacement = false;
    }

    void visit_Allocate(const ASR::Allocate_t& /*x*/) {
    }

    void visit_ExplicitDeallocate(const ASR::ExplicitDeallocate_t& /*x*/) {
    }

    void visit_ImplicitDeallocate(const ASR::ImplicitDeallocate_t& /*x*/) {
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
        if( !ASRUtils::is_elemental(x.m_name) ) {
            return ;
        }
    }

    void visit_Associate(const ASR::Associate_t& /*x*/) {
    }

};

class FixTypeVisitor: public ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor> {
    public:

    Allocator& al;

    FixTypeVisitor(Allocator& al_): al(al_) {
    }

    void visit_Cast(const ASR::Cast_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_Cast(x);
        ASR::Cast_t& xx = const_cast<ASR::Cast_t&>(x);
        if( !ASRUtils::is_array(ASRUtils::expr_type(x.m_arg)) &&
             ASRUtils::is_array(x.m_type) ) {
            xx.m_type = ASRUtils::type_get_past_array(xx.m_type);
            xx.m_value = nullptr;
        }
    }

    void visit_IntrinsicElementalFunction(const ASR::IntrinsicElementalFunction_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_IntrinsicElementalFunction(x);
        ASR::IntrinsicElementalFunction_t& xx = const_cast<ASR::IntrinsicElementalFunction_t&>(x);
        if (ASRUtils::is_array(xx.m_type)) {
            xx.m_type = ASRUtils::extract_type(xx.m_type);
            xx.m_value = nullptr;
        }
    }

    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_FunctionCall(x);
        if( !ASRUtils::is_elemental(x.m_name) ) {
            return ;
        }
        ASR::FunctionCall_t& xx = const_cast<ASR::FunctionCall_t&>(x);
        if (ASRUtils::is_array(xx.m_type)) {
            xx.m_type = ASRUtils::extract_type(xx.m_type);
            xx.m_value = nullptr;
        }
    }

    template <typename T>
    void visit_ArrayOp(const T& x) {
        T& xx = const_cast<T&>(x);
        if( !ASRUtils::is_array(ASRUtils::expr_type(xx.m_left)) &&
            !ASRUtils::is_array(ASRUtils::expr_type(xx.m_right)) &&
            ASRUtils::is_array(xx.m_type) ) {
            xx.m_type = ASRUtils::extract_type(xx.m_type);
            xx.m_value = nullptr;
        }
    }

    void visit_IntegerBinOp(const ASR::IntegerBinOp_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_IntegerBinOp(x);
        visit_ArrayOp(x);
    }

    void visit_UnsignedIntegerBinOp(const ASR::UnsignedIntegerBinOp_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_UnsignedIntegerBinOp(x);
        visit_ArrayOp(x);
    }

    void visit_RealBinOp(const ASR::RealBinOp_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_RealBinOp(x);
        visit_ArrayOp(x);
    }

    void visit_ComplexBinOp(const ASR::ComplexBinOp_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_ComplexBinOp(x);
        visit_ArrayOp(x);
    }

    void visit_RealCompare(const ASR::RealCompare_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_RealCompare(x);
        visit_ArrayOp(x);
    }

    void visit_IntegerCompare(const ASR::IntegerCompare_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_IntegerCompare(x);
        visit_ArrayOp(x);
    }

    void visit_ComplexCompare(const ASR::ComplexCompare_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_ComplexCompare(x);
        visit_ArrayOp(x);
    }

    void visit_StringCompare(const ASR::StringCompare_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_StringCompare(x);
        visit_ArrayOp(x);
    }

    void visit_StringConcat(const ASR::StringConcat_t& x){
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_StringConcat(x);
        visit_ArrayOp(x);
    }

    void visit_LogicalBinOp(const ASR::LogicalBinOp_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_LogicalBinOp(x);
        visit_ArrayOp(x);
    }

    void visit_BitCast(const ASR::BitCast_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_BitCast(x);
        ASR::BitCast_t& xx = const_cast<ASR::BitCast_t&>(x);
        if (!ASRUtils::is_array(ASRUtils::expr_type(x.m_mold)) &&
             ASRUtils::is_array(x.m_type)) {
            xx.m_type = ASRUtils::type_get_past_array(xx.m_type);
            xx.m_value = nullptr;
        }
    }

    void visit_ComplexRe(const ASR::ComplexRe_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_ComplexRe(x);
        ASR::ComplexRe_t& xx = const_cast<ASR::ComplexRe_t&>(x);
        if (!ASRUtils::is_array(ASRUtils::expr_type(x.m_arg)) &&
             ASRUtils::is_array(x.m_type)) {
            xx.m_type = ASRUtils::type_get_past_array(xx.m_type);
            xx.m_value = nullptr;
        }
    }

    void visit_ComplexIm(const ASR::ComplexIm_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_ComplexIm(x);
        ASR::ComplexIm_t& xx = const_cast<ASR::ComplexIm_t&>(x);
        if (!ASRUtils::is_array(ASRUtils::expr_type(x.m_arg)) &&
             ASRUtils::is_array(x.m_type)) {
            xx.m_type = ASRUtils::type_get_past_array(xx.m_type);
            xx.m_value = nullptr;
        }
    }

    void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_StructInstanceMember(x);
        if( !ASRUtils::is_array(x.m_type) ) {
            return ;
        }
        if( ASRUtils::is_array(ASRUtils::expr_type(x.m_v)) ) {
            return ;
        }
        ASR::StructInstanceMember_t& xx = const_cast<ASR::StructInstanceMember_t&>(x);
        ASR::ttype_t* member_type = ASRUtils::symbol_type(x.m_m);
        if( !ASRUtils::is_array(member_type) ) {
            xx.m_type = ASRUtils::extract_type(x.m_type);
            return ;
        }
        // An array component of a vector-subscripted base, `w(idx)%u` in
        // `w(idx)%u(2)`, is typed with the shape of its base. Once the loop
        // has indexed the base, the component is the declared array again.
        // It has an explicit shape: a component to the right of a vector
        // subscript cannot be allocatable or a pointer.
        if( !ASRUtils::is_allocatable_or_pointer(x.m_type) &&
            !ASRUtils::is_allocatable_or_pointer(member_type) &&
            ASRUtils::is_fixed_size_array(member_type) ) {
            ASR::dimension_t* m_dims = nullptr;
            size_t n_dims = ASRUtils::extract_dimensions_from_ttype(
                member_type, m_dims);
            Vec<ASR::dimension_t> dims;
            dims.from_pointer_n_copy(al, m_dims, n_dims);
            xx.m_type = ASRUtils::duplicate_type(al, x.m_type, &dims,
                ASRUtils::extract_physical_type(member_type), true);
        }
    }

    void visit_StringSection(const ASR::StringSection_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_StringSection(x);
        if( ASRUtils::is_array(x.m_type) &&
                !ASRUtils::is_array(ASRUtils::expr_type(x.m_arg)) ) {
            clear_array_value_of_scalar(const_cast<ASR::StringSection_t&>(x));
        }
    }

    void visit_CoarrayRef(const ASR::CoarrayRef_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_CoarrayRef(x);
        ASR::CoarrayRef_t& xx = const_cast<ASR::CoarrayRef_t&>(x);
        if (!ASRUtils::is_array(ASRUtils::expr_type(x.m_var)) &&
             ASRUtils::is_array(x.m_type)) {
            xx.m_type = ASRUtils::extract_type(xx.m_type);
        }
    }

    void visit_ArrayItem(const ASR::ArrayItem_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_ArrayItem(x);
        // The shape of `w%u(2)` is the shape of its base `w`. Once the base
        // has been indexed by the loop this element selection is a scalar
        // again, so it must not keep claiming the shape it inherited.
        if( !ASRUtils::is_array(x.m_type) ||
            ASRUtils::is_array_indexed_with_array_indices(x.m_args, x.n_args) ||
            ASRUtils::struct_base_lending_shape(
                const_cast<ASR::ArrayItem_t*>(&x)) != nullptr ) {
            return ;
        }
        ASR::ArrayItem_t& xx = const_cast<ASR::ArrayItem_t&>(x);
        xx.m_type = ASRUtils::extract_type(x.m_type);
    }

    // Once the operand has been reduced to one element, the operation is a
    // scalar. A compile-time value of the whole array (the negated parameter
    // array, for example) no longer describes that element.
    template <typename T>
    void clear_array_value_of_scalar(T& xx) {
        xx.m_type = ASRUtils::extract_type(xx.m_type);
        if( xx.m_value != nullptr &&
                ASRUtils::is_array(ASRUtils::expr_type(xx.m_value)) &&
                !ASRUtils::is_array(xx.m_type) ) {
            xx.m_value = nullptr;
        }
    }

    void visit_RealUnaryMinus(const ASR::RealUnaryMinus_t& x){
        if( !ASRUtils::is_array(x.m_type) ) {
            return ;
        }
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_RealUnaryMinus(x);
        clear_array_value_of_scalar(const_cast<ASR::RealUnaryMinus_t&>(x));
    }

    void visit_IntegerUnaryMinus(const ASR::IntegerUnaryMinus_t& x){
        if( !ASRUtils::is_array(x.m_type) ) {
            return ;
        }
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_IntegerUnaryMinus(x);
        clear_array_value_of_scalar(const_cast<ASR::IntegerUnaryMinus_t&>(x));
    }

    void visit_ComplexUnaryMinus(const ASR::ComplexUnaryMinus_t& x){
        if( !ASRUtils::is_array(x.m_type) ) {
            return ;
        }
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_ComplexUnaryMinus(x);
        clear_array_value_of_scalar(const_cast<ASR::ComplexUnaryMinus_t&>(x));
    }

    void visit_LogicalNot(const ASR::LogicalNot_t& x){
        if( !ASRUtils::is_array(x.m_type) ) {
            return ;
        }
        ASR::CallReplacerOnExpressionsVisitor<FixTypeVisitor>::visit_LogicalNot(x);
        clear_array_value_of_scalar(const_cast<ASR::LogicalNot_t&>(x));
    }
};

class CleanupDegenerateArraySection: public ASR::BaseExprReplacer<CleanupDegenerateArraySection> {
    public:
    Allocator& al;
    CleanupDegenerateArraySection(Allocator& al_): al(al_) {}

    void replace_ArraySection(ASR::ArraySection_t* x) {
        ASR::BaseExprReplacer<CleanupDegenerateArraySection>::replace_ArraySection(x);
        if (!ASRUtils::is_array(ASRUtils::expr_type(x->m_v))) {
            *current_expr = x->m_v;
        }
    }

    void replace_StructInstanceMember(ASR::StructInstanceMember_t* x) {
        ASR::BaseExprReplacer<CleanupDegenerateArraySection>::replace_StructInstanceMember(x);
        if (ASRUtils::is_array(x->m_type) &&
            !ASRUtils::is_array(ASRUtils::expr_type(x->m_v)) &&
            !ASRUtils::is_array(ASRUtils::symbol_type(x->m_m))) {
            x->m_type = ASRUtils::extract_type(x->m_type);
        }
    }
};

class ReplaceArrayOp: public ASR::BaseExprReplacer<ReplaceArrayOp> {

    private:

    Allocator& al;
    Vec<ASR::stmt_t*>& pass_result;

    public:

    SymbolTable* current_scope;
    ASR::expr_t* result_expr;
    bool& remove_original_stmt;

    ReplaceArrayOp(Allocator& al_, Vec<ASR::stmt_t*>& pass_result_,
                   bool& remove_original_stmt_):
        al(al_), pass_result(pass_result_),
        current_scope(nullptr), result_expr(nullptr),
        remove_original_stmt(remove_original_stmt_) {}

    #define remove_original_stmt_if_size_0(type) if( ASRUtils::get_fixed_size_of_array(type) == 0 ) { \
            remove_original_stmt = true; \
            return ; \
        } \

    void replace_ArrayConstant(ASR::ArrayConstant_t* x) {
        remove_original_stmt_if_size_0(x->m_type)
        if (result_expr == nullptr) {
            return;
        }
        pass_result.reserve(al, x->m_n_data);
        const Location& loc = x->base.base.loc;
        ASR::ttype_t* result_type = ASRUtils::expr_type(result_expr);
        ASR::ttype_t* result_element_type = ASRUtils::extract_type(result_type);

        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(x->m_type, m_dims);

        // The elements are stored from the lower bounds of the variable,
        // which need not be those of the constant. A lower bound that is not
        // a compile-time constant is read once from the variable, because
        // its declared expression may have been redefined since entry.
        ASR::dimension_t* result_dims = nullptr;
        [[maybe_unused]] size_t n_result_dims = ASRUtils::extract_dimensions_from_ttype(
            result_type, result_dims);
        LCOMPILERS_ASSERT(n_result_dims == n_dims);
        std::vector<ASR::expr_t*> result_starts(n_dims, nullptr);
        std::vector<int64_t> result_start_values(n_dims, 1);
        for (size_t i = 0; i < n_dims; i++) {
            ASR::expr_t* result_start = result_dims[i].m_start;
            if (result_start != nullptr && ASRUtils::extract_value(
                    ASRUtils::expr_value(result_start), result_start_values[i])) {
                continue;
            }
            std::string name = current_scope->get_unique_name("__libasr_lbound_");
            ASR::stmt_t* assign_stmt = nullptr;
            result_starts[i] = PassUtils::create_auxiliary_variable_for_expr(
                PassUtils::get_bound(result_expr, i + 1, "lbound", al), name,
                al, current_scope, assign_stmt);
            pass_result.push_back(al, assign_stmt);
        }

        ASRUtils::ASRBuilder builder(al, loc);
        int64_t size = ASRUtils::get_fixed_size_of_array(x->m_type);
        int64_t repeat = 1;
        std::vector<std::vector<int64_t>> rank_indexes(n_dims, std::vector<int64_t>(size));
        for (size_t i = 0; i < n_dims; i++) {
            int64_t length = 0, start = 1, ubound;
            ASRUtils::extract_value(m_dims[i].m_length, length);
            ASRUtils::extract_value(m_dims[i].m_start, start);
            ubound = length + start - 1;
            int64_t c = 0;
            while (c != size) {
                for (int64_t j = start; j <= ubound; j++) {
                    for (int64_t k = 1; k <= repeat; k++) {
                        // Offset of the element from the lower bound
                        rank_indexes[i][c++] = j - start;
                    }
                }
            }
            repeat *= length;
        }

        for (int64_t i = 0; i < size; i++) {
            ASR::expr_t* x_i = ASRUtils::fetch_ArrayConstant_value(al, x, i);
            Vec<ASR::array_index_t> array_index_args;
            array_index_args.reserve(al, n_dims);
            for (size_t j = 0; j < n_dims; j++) {
                ASR::array_index_t array_index_arg;
                array_index_arg.loc = loc;
                array_index_arg.m_left = nullptr;
                if (result_starts[j] == nullptr) {
                    array_index_arg.m_right = make_ConstantWithKind(
                        make_IntegerConstant_t, make_Integer_t,
                        result_start_values[j] + rank_indexes[j][i], 4, loc);
                } else {
                    array_index_arg.m_right = builder.Add(result_starts[j],
                        make_ConstantWithKind(make_IntegerConstant_t, make_Integer_t,
                        rank_indexes[j][i], ASRUtils::extract_kind_from_ttype_t(
                            ASRUtils::expr_type(result_starts[j])), loc));
                }
                array_index_arg.m_step = nullptr;
                array_index_args.push_back(al, array_index_arg);
            }
            ASR::expr_t* y_i = ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(al, loc,
                result_expr, array_index_args.p, array_index_args.size(),
                result_element_type, ASR::arraystorageType::ColMajor, nullptr));
            pass_result.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, loc, y_i, x_i, nullptr, false, false)));
        }
    }

    void replace_IntrinsicElementalFunction(ASR::IntrinsicElementalFunction_t* x) {
        for (size_t i=0; i<x->n_args; i++) {
            current_expr = &(x->m_args[i]);
            replace_expr(*current_expr);
        }
        if (result_expr == nullptr) {
            return;
        }
    }

    bool are_all_elements_scalars(ASR::expr_t** args, size_t n) {
        for( size_t i = 0; i < n; i++ ) {
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*args[i])) {
                return false;
            }
            if( ASRUtils::is_array(ASRUtils::expr_type(args[i])) ) {
                return false;
            }
        }
        return true;
    }

    void replace_ArrayConstructor(ASR::ArrayConstructor_t* x) {
        // TODO: Remove this because the ArrayConstructor node should
        // be replaced with its value already (if present) in array_struct_temporary pass.
        if( x->m_value == nullptr ) {
            if( !are_all_elements_scalars(x->m_args, x->n_args) ) {
                PassUtils::ReplacerUtils::replace_ArrayConstructor_(
                    al, x, result_expr, &pass_result, current_scope);
                return ;
            }

            if( !ASRUtils::is_fixed_size_array(x->m_type) ) {
                PassUtils::ReplacerUtils::replace_ArrayConstructor_(
                    al, x, result_expr, &pass_result, current_scope);
                return ;
            }
        }

        ASR::ttype_t* arr_type = nullptr;
        ASR::ArrayConstant_t* arr_value = nullptr;
        if( x->m_value ) {
            arr_value = ASR::down_cast<ASR::ArrayConstant_t>(x->m_value);
            arr_type = arr_value->m_type;
        } else {
            arr_type = x->m_type;
        }

        remove_original_stmt_if_size_0(arr_type)

        if (result_expr == nullptr) {
            return;
        }
        pass_result.reserve(al, x->n_args);
        const Location& loc = x->base.base.loc;

        ASR::ttype_t* result_type = ASRUtils::expr_type(result_expr);
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::ttype_t* result_element_type = ASRUtils::extract_type(result_type);
        result_element_type = duplicator.duplicate_ttype(result_element_type);

        FixTypeVisitor fix_type_visitor(al);
        fix_type_visitor.current_scope = current_scope;
        fix_type_visitor.visit_ttype(*result_element_type);

        ASRUtils::ASRBuilder builder(al, loc);
        // The elements are stored from the lower bound of the variable
        ASR::dimension_t* m_dims = nullptr;
        ASRUtils::extract_dimensions_from_ttype(result_type, m_dims);
        ASR::expr_t* start = m_dims[0].m_start;
        if (start == nullptr) {
            start = PassUtils::get_bound(result_expr, 1, "lbound", al);
        }

        for( int64_t i = 0; i < ASRUtils::get_fixed_size_of_array(arr_type); i++ ) {
            ASR::expr_t* x_i = nullptr;
            if( x->m_value ) {
                x_i = ASRUtils::fetch_ArrayConstant_value(al, arr_value, i);
            } else {
                x_i = x->m_args[i];
            }
            LCOMPILERS_ASSERT(!ASRUtils::is_array(ASRUtils::expr_type(x_i)));
            Vec<ASR::array_index_t> array_index_args;
            array_index_args.reserve(al, 1);
            ASR::array_index_t array_index_arg;
            array_index_arg.loc = loc;
            array_index_arg.m_left = nullptr;
            array_index_arg.m_right = builder.Add(start, make_ConstantWithKind(
                make_IntegerConstant_t, make_Integer_t, i,
                ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(start)), loc));
            array_index_arg.m_step = nullptr;
            array_index_args.push_back(al, array_index_arg);
            ASR::expr_t* y_i = ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(al, loc,
                result_expr, array_index_args.p, array_index_args.size(),
                result_element_type, ASR::arraystorageType::ColMajor, nullptr));
            pass_result.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, loc, y_i, x_i, nullptr, false, false)));
        }
    }

};

ASR::expr_t* at(Vec<ASR::expr_t*>& vec, int64_t index) {
    index = index + vec.size();
    if( index < 0 ) {
        return nullptr;
    }
    return vec[index];
}

// Collect the array expressions which should be of the same size
// The arrays passed to the optional dummies of an elemental function, each
// with the expression that tells if it is present: an absent one has no shape
struct MaybeAbsentComponent {
    ASR::expr_t* array;
    ASR::expr_t* is_present;
};

// The presence flag of argument `i` of the elemental call `x`, which
// transform_optional_argument_functions adds after the argument of an
// optional dummy, or nullptr if the argument is always present
template <typename T>
static ASR::expr_t* get_presence_flag(const T& x, size_t i) {
    ASR::symbol_t* callee = ASRUtils::symbol_get_past_external(x.m_name);
    if (ASR::is_a<ASR::StructMethodDeclaration_t>(*callee)) {
        callee = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::StructMethodDeclaration_t>(callee)->m_proc);
    }
    if (i + 1 >= x.n_args || x.m_args[i + 1].m_value == nullptr ||
            !ASR::is_a<ASR::Function_t>(*callee)) {
        return nullptr;
    }
    ASR::Function_t* function = ASR::down_cast<ASR::Function_t>(callee);
    // The passed object may not be among the actual arguments
    size_t dummy = i + 1 + (function->n_args > x.n_args ? 1 : 0);
    if (dummy >= function->n_args || !ASR::is_a<ASR::Var_t>(*function->m_args[dummy])) {
        return nullptr;
    }
    const std::string prefix = "__libasr_is_present_";
    std::string name = ASRUtils::symbol_name(
        ASR::down_cast<ASR::Var_t>(function->m_args[dummy])->m_v);
    ASR::expr_t* flag = x.m_args[i + 1].m_value;
    bool is_present = false;
    if (name.compare(0, prefix.size(), prefix) != 0 ||
            (ASRUtils::is_value_constant(flag, is_present) && is_present)) {
        return nullptr;
    }
    return flag;
}

class CollectComponentsFromElementalExpr: public ASR::BaseWalkVisitor<CollectComponentsFromElementalExpr> {
private:
        Allocator& al;
        Vec<ASR::expr_t*>& vars;
        std::vector<MaybeAbsentComponent>* maybe_absent;
public:

        // The arrays of the optional dummies of an elemental function are
        // not in `vars_`: they are put in `maybe_absent_` if it is given,
        // and left out otherwise.
        CollectComponentsFromElementalExpr(Allocator& al_, Vec<ASR::expr_t*>& vars_,
                std::vector<MaybeAbsentComponent>* maybe_absent_ = nullptr) :
        al(al_), vars(vars_), maybe_absent(maybe_absent_) {}

        void push_expr_if_array(ASR::expr_t *v) {
            if (ASRUtils::is_array(ASRUtils::expr_type(v))) {
                vars.push_back(al, v);
            }
        }

        // Don't go inside these
        void visit_ttype(const ASR::ttype_t &) {}
        void visit_ArraySection(const ASR::ArraySection_t&) {}

        void visit_ArrayItem(const ASR::ArrayItem_t& x) {
            // An ordinary element selection is a scalar and has no shape to
            // contribute. `w%u(2)` with `w` an array is different: it reads
            // one element of the component out of every element of the base,
            // so it is shaped like that base. Contribute the base, which is
            // the expression that carries the shape.
            ASR::expr_t* base = ASRUtils::struct_base_lending_shape(
                const_cast<ASR::ArrayItem_t*>(&x));
            if (base != nullptr) {
                visit_expr(*base);
            }
        }
        void visit_ArraySize(const ASR::ArraySize_t&) {}
        void visit_ArrayReshape(const ASR::ArrayReshape_t&) {}
        void visit_ArrayBound(const ASR::ArrayBound_t&) {}
        void visit_ArrayRank(const ASR::ArrayRank_t&) {}
        void visit_ArrayIsContiguous(const ASR::ArrayIsContiguous_t&) {}
        void visit_TypeInquiry(const ASR::TypeInquiry_t&) {}
        void visit_StringLen(const ASR::StringLen_t&) {}

        void visit_Var(const ASR::Var_t& x) {
            ASR::Var_t *xx = const_cast<ASR::Var_t*>(&x);
            push_expr_if_array((ASR::expr_t *)xx);
        }

        void visit_ArrayPhysicalCast(const ASR::ArrayPhysicalCast_t& x) {
            ASR::ArrayPhysicalCast_t *xx = const_cast<ASR::ArrayPhysicalCast_t*>(&x);
            push_expr_if_array((ASR::expr_t *)xx);
        }

        void visit_PointerAssociated(const ASR::PointerAssociated_t&) {}

        void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t& x) {
            if (!is_scalar_inquiry(x)) {
                ASR::BaseWalkVisitor<CollectComponentsFromElementalExpr>::
                    visit_IntrinsicImpureFunction(x);
            }
        }

        void visit_IntrinsicElementalFunction(const ASR::IntrinsicElementalFunction_t& x) {
            if (!is_scalar_inquiry(x)) {
                ASR::BaseWalkVisitor<CollectComponentsFromElementalExpr>::
                    visit_IntrinsicElementalFunction(x);
            }
        }

        void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
            // `w%u(2)%v` is shaped like `w%u(2)`, see visit_ArrayItem.
            ASR::expr_t* base = x.m_v;
            while (ASR::is_a<ASR::StructInstanceMember_t>(*base)) {
                base = ASR::down_cast<ASR::StructInstanceMember_t>(base)->m_v;
            }
            if (ASR::is_a<ASR::ArrayItem_t>(*base) &&
                    ASRUtils::struct_base_lending_shape(
                        ASR::down_cast<ASR::ArrayItem_t>(base)) != nullptr) {
                visit_expr(*base);
                return;
            }
            ASR::StructInstanceMember_t *xx = const_cast<ASR::StructInstanceMember_t*>(&x);
            push_expr_if_array((ASR::expr_t *)xx);
        }

        void visit_BitCast(const ASR::BitCast_t& x) {
            ASR::BitCast_t *xx = const_cast<ASR::BitCast_t*>(&x);
            push_expr_if_array((ASR::expr_t *)xx);
        }

        void visit_ArrayConstant(const ASR::ArrayConstant_t& x) {
            ASR::ArrayConstant_t *xx = const_cast<ASR::ArrayConstant_t*>(&x);
            push_expr_if_array((ASR::expr_t *)xx);
        }

        // Only go inside the FunctionCall if the Function is elemental
        void visit_FunctionCall(const ASR::FunctionCall_t& x) {
            if (!ASRUtils::is_elemental(x.m_name)) {
                return;
            }
            for (size_t i = 0; i < x.n_args; i++) {
                ASR::expr_t* arg = x.m_args[i].m_value;
                if (arg == nullptr) {
                    continue;
                }
                if (ASR::expr_t* is_present = get_presence_flag(x, i)) {
                    Vec<ASR::expr_t*> optional_arrays;
                    optional_arrays.reserve(al, 1);
                    CollectComponentsFromElementalExpr collector(al, optional_arrays);
                    collector.visit_expr(*arg);
                    for (size_t j = 0; j < optional_arrays.size() && maybe_absent; j++) {
                        maybe_absent->push_back({optional_arrays[j], is_present});
                    }
                } else {
                    visit_expr(*arg);
                }
            }
        }
};

// Replaces BitCast (transfer) nodes that return arrays, or read array sources
// into scalar results, with temporary variables
class BitCastArrayReplacer: public ASR::BaseExprReplacer<BitCastArrayReplacer> {
    public:

    Allocator& al;
    SymbolTable* current_scope;
    Vec<ASR::stmt_t*> bc_stmts;

    BitCastArrayReplacer(Allocator& al_):
        al(al_), current_scope(nullptr) {
        bc_stmts.n = 0;
    }

    // An extent of a declared temporary is evaluated at the start of the
    // scoping unit, where a variable in it, such as the SIZE of the TRANSFER,
    // need not be defined yet.
    static bool has_runtime_extents(ASR::ttype_t* type) {
        return ASRUtils::is_array(type) && !ASRUtils::is_fixed_size_array(type) &&
            (!ASRUtils::is_character(*type) ||
             ASRUtils::is_value_constant(ASRUtils::get_string_type(type)->m_len));
    }

    // Allocates `tmp` with the extents of `type`, again in each execution
    void allocate_temporary(ASR::expr_t* tmp, ASR::ttype_t* type, const Location& loc) {
        Vec<ASR::expr_t*> tmps;
        tmps.reserve(al, 1);
        tmps.push_back(al, tmp);
        bc_stmts.push_back(al, ASRUtils::STMT(ASR::make_ImplicitDeallocate_t(
            al, loc, tmps.p, tmps.size())));
        ASR::dimension_t* dims = nullptr;
        size_t rank = ASRUtils::extract_dimensions_from_ttype(type, dims);
        ASRUtils::ASRBuilder b(al, loc);
        bc_stmts.push_back(al, b.Allocate(tmp, dims, rank, ASRUtils::is_character(*type) ?
            ASRUtils::get_string_type(type)->m_len : nullptr));
    }

    void replace_BitCast(ASR::BitCast_t* x) {
        ASR::BaseExprReplacer<BitCastArrayReplacer>::replace_BitCast(x);
        if( !ASRUtils::is_array(x->m_type) &&
            !ASRUtils::is_array(ASRUtils::expr_type(x->m_source)) ) {
            return ;
        }
        // Create a temporary variable with the BitCast's result type
        const Location& loc = x->base.base.loc;
        ASR::ttype_t* tmp_type = x->m_type;
        bool allocate_with_extents = has_runtime_extents(tmp_type);
        if( !ASRUtils::is_array(tmp_type) ) {
            tmp_type = normalize_string_temporary_type(al, loc, tmp_type, true);
        } else if( allocate_with_extents ) {
            tmp_type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc,
                ASRUtils::create_array_type_with_empty_dims(al,
                    ASRUtils::extract_n_dims_from_ttype(tmp_type), tmp_type)));
        }
        std::string tmp_name = current_scope->get_unique_name(
            "__libasr_bitcast_tmp_");
        ASR::symbol_t* tmp_sym = ASR::down_cast<ASR::symbol_t>(
            ASRUtils::make_Variable_t_util(
                al, loc, current_scope, s2c(al, tmp_name), nullptr, 0,
                ASR::intentType::Local, nullptr, nullptr,
                ASR::storage_typeType::Default, tmp_type, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false));
        current_scope->add_symbol(tmp_name, tmp_sym);
        ASR::expr_t* tmp_var = ASRUtils::EXPR(ASR::make_Var_t(al, loc, tmp_sym));

        if( allocate_with_extents ) {
            allocate_temporary(tmp_var, x->m_type, loc);
        }

        // Create assignment: tmp = BitCast(...)
        ASR::expr_t* bitcast_expr = ASRUtils::EXPR((ASR::asr_t*)x);
        bc_stmts.push_back(al, ASRUtils::STMT(
            ASRUtils::make_Assignment_t_util(
                al, loc, tmp_var, bitcast_expr, nullptr,
                ASRUtils::is_allocatable(tmp_type) && !allocate_with_extents, false)));

        // Replace the BitCast in the expression with the temporary
        *current_expr = tmp_var;
    }
};

class BitCastArrayVisitor: public ASR::CallReplacerOnExpressionsVisitor<BitCastArrayVisitor> {
    private:

    BitCastArrayReplacer replacer;

    public:

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.replace_expr(*current_expr);
    }

    BitCastArrayVisitor(Allocator& al_):
        replacer(al_) {}

    void set_scope(SymbolTable* scope) {
        replacer.current_scope = scope;
    }

    Vec<ASR::stmt_t*>& get_bc_stmts() {
        return replacer.bc_stmts;
    }

    void init_bc_stmts() {
        replacer.bc_stmts.n = 0;
        replacer.bc_stmts.reserve(replacer.al, 1);
    }
};

static bool is_hoistable_primitive_scalar_type(ASR::ttype_t* t) {
    if (t == nullptr) return false;
    return ASR::is_a<ASR::Integer_t>(*t) ||
           ASR::is_a<ASR::UnsignedInteger_t>(*t) ||
           ASR::is_a<ASR::Real_t>(*t) ||
           ASR::is_a<ASR::Complex_t>(*t) ||
           ASR::is_a<ASR::Logical_t>(*t);
}

static bool is_simple_scalar_rhs(ASR::expr_t* expr) {
    if (expr == nullptr) return true;
    if (ASRUtils::is_value_constant(expr)) return true;
    if (ASR::is_a<ASR::Var_t>(*expr)) return true;
    return false;
}

class ScalarCallDetector: public ASR::BaseWalkVisitor<ScalarCallDetector> {
    public:

    bool has_call = false;

    void visit_FunctionCall(const ASR::FunctionCall_t& /*x*/) {
        has_call = true;
    }

    void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t& /*x*/) {
        has_call = true;
    }
};

static bool contains_scalar_call(ASR::expr_t* expr) {
    if (expr == nullptr) return false;
    ScalarCallDetector detector;
    detector.visit_expr(*expr);
    return detector.has_call;
}

class ScalarLoadDetector: public ASR::BaseWalkVisitor<ScalarLoadDetector> {
    public:

    bool has_load = false;

    void visit_ArrayItem(const ASR::ArrayItem_t& /*x*/) {
        has_load = true;
    }

    void visit_StructInstanceMember(const ASR::StructInstanceMember_t& /*x*/) {
        has_load = true;
    }
};

// Whether the scalar `expr` reads an array element or a component, which the
// backend cannot prove to be unchanged by the stores of the element-wise loop
// if the target may share storage with it.
static bool contains_scalar_load(ASR::expr_t* expr) {
    if (expr == nullptr) return false;
    ScalarLoadDetector detector;
    detector.visit_expr(*expr);
    return detector.has_load;
}

// Hoists scalar call expressions inside array expressions (e.g.
// `a = b + this_image()` or `a = b + f()`) into scalar temporaries before
// the element-wise loop so they are evaluated once rather than per element.
// With `hoist_loads` also scalars that read an array element or a component,
// such as `c(j)` in `a(:,j) = b(:,j)/c(j)`. They are then read even if the
// target has no elements, so subscripts must not be checked at run time.
class HoistScalarBroadcastReplacer: public ASR::BaseExprReplacer<HoistScalarBroadcastReplacer> {
    public:

    Allocator& al;
    SymbolTable* current_scope;
    Vec<ASR::stmt_t*>& pass_result;
    bool hoist_loads;

    HoistScalarBroadcastReplacer(Allocator& al_, SymbolTable* scope_,
        Vec<ASR::stmt_t*>& pass_result_, bool hoist_loads_):
        al(al_), current_scope(scope_), pass_result(pass_result_),
        hoist_loads(hoist_loads_) {}

    ASR::expr_t* hoist_expr(ASR::expr_t* expr) {
        std::string scalar_name = current_scope->get_unique_name(
            "__libasr_scalar_rhs_");
        ASR::stmt_t* scalar_assign = nullptr;
        ASR::expr_t* scalar_var =
            PassUtils::create_auxiliary_variable_for_expr(
                expr, scalar_name, al, current_scope, scalar_assign);
        pass_result.push_back(al, scalar_assign);
        return scalar_var;
    }

    void replace_ttype(ASR::ttype_t* /*x*/) {
        // The expression does not evaluate the bounds in its type, and the
        // type can be shared with the declaration of an array, where a
        // hoisted scalar would be read before it is assigned.
    }

    void replace_ArraySection(ASR::ArraySection_t* /*x*/) {
        // Do not hoist calls inside array subscripts.
    }

    void replace_ArrayItem(ASR::ArrayItem_t* /*x*/) {
        // Do not hoist calls inside array subscripts.
    }

    // Whether the scalar `expr` is hoisted as a whole
    bool is_hoisted(ASR::expr_t* expr) const {
        return !ASR::is_a<ASR::BitCast_t>(*expr) &&
            !is_simple_scalar_rhs(expr) &&
            is_hoistable_primitive_scalar_type(ASRUtils::expr_type(expr)) &&
            (contains_scalar_call(expr) ||
                (hoist_loads && contains_scalar_load(expr)));
    }

    void replace_ArrayBroadcast(ASR::ArrayBroadcast_t* x) {
        if (x->m_array != nullptr && is_hoisted(x->m_array)) {
            x->m_array = hoist_expr(x->m_array);
            return;
        }
        ASR::BaseExprReplacer<HoistScalarBroadcastReplacer>::replace_ArrayBroadcast(x);
    }

    // The operands of an element-wise operation. The array_struct_temporary
    // pass leaves scalar operands without an ArrayBroadcast.
    void replace_operands(ASR::ttype_t* type, ASR::expr_t*& left, ASR::expr_t*& right) {
        for (ASR::expr_t** operand: {&left, &right}) {
            if (ASRUtils::is_array(type) &&
                    !ASRUtils::is_array(ASRUtils::expr_type(*operand)) &&
                    is_hoisted(*operand)) {
                *operand = hoist_expr(*operand);
            } else {
                ASR::expr_t** current_expr_copy = current_expr;
                current_expr = operand;
                replace_expr(*operand);
                current_expr = current_expr_copy;
            }
        }
    }

    void replace_IntegerBinOp(ASR::IntegerBinOp_t* x) {
        replace_operands(x->m_type, x->m_left, x->m_right);
    }

    void replace_RealBinOp(ASR::RealBinOp_t* x) {
        replace_operands(x->m_type, x->m_left, x->m_right);
    }

    void replace_ComplexBinOp(ASR::ComplexBinOp_t* x) {
        replace_operands(x->m_type, x->m_left, x->m_right);
    }

    void replace_IntegerCompare(ASR::IntegerCompare_t* x) {
        replace_operands(x->m_type, x->m_left, x->m_right);
    }

    void replace_RealCompare(ASR::RealCompare_t* x) {
        replace_operands(x->m_type, x->m_left, x->m_right);
    }

    void replace_FunctionCall(ASR::FunctionCall_t* x) {
        ASR::expr_t* expr = ASRUtils::EXPR((ASR::asr_t*)x);
        if (!is_simple_scalar_rhs(expr) &&
                is_hoistable_primitive_scalar_type(ASRUtils::expr_type(expr))) {
            *current_expr = hoist_expr(expr);
            return;
        }
        ASR::BaseExprReplacer<HoistScalarBroadcastReplacer>::replace_FunctionCall(x);
    }

    void replace_IntrinsicImpureFunction(ASR::IntrinsicImpureFunction_t* x) {
        ASR::expr_t* expr = ASRUtils::EXPR((ASR::asr_t*)x);
        if (!is_simple_scalar_rhs(expr) &&
                is_hoistable_primitive_scalar_type(ASRUtils::expr_type(expr))) {
            *current_expr = hoist_expr(expr);
            return;
        }
        ASR::BaseExprReplacer<HoistScalarBroadcastReplacer>::replace_IntrinsicImpureFunction(x);
    }
};

// Whether `components` is not empty and every component has the rank of
// `target`, so that the shape check of an assignment compares each of them
// with the target in every dimension.
static bool have_same_rank(ASR::expr_t* target, const Vec<ASR::expr_t*>& components) {
    int rank = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(target));
    if (components.size() == 0) {
        return false;
    }
    for (size_t i = 0; i < components.size(); i++) {
        if (ASRUtils::extract_n_dims_from_ttype(
                ASRUtils::expr_type(components[i])) != rank) {
            return false;
        }
    }
    return true;
}

// The extents of a section whose subscript triplets have compile-time
// start, end and stride, such as `a(:, i)` of an array `a` with constant
// bounds.
static bool get_compile_time_section_extents(ASR::ArraySection_t* section,
        std::vector<int64_t>& extents) {
    extents.clear();
    for (size_t i = 0; i < section->n_args; i++) {
        ASR::array_index_t& index = section->m_args[i];
        if (index.m_left == nullptr && index.m_step == nullptr) {
            continue;
        }
        int64_t start = 0, end = 0, step = 0;
        if (index.m_left == nullptr || index.m_right == nullptr ||
                index.m_step == nullptr ||
                !ASRUtils::extract_value(ASRUtils::expr_value(index.m_left), start) ||
                !ASRUtils::extract_value(ASRUtils::expr_value(index.m_right), end) ||
                !ASRUtils::extract_value(ASRUtils::expr_value(index.m_step), step) ||
                step == 0) {
            return false;
        }
        extents.push_back(std::max<int64_t>((end - start + step) / step, 0));
    }
    return true;
}

static bool get_compile_time_extents(ASR::expr_t* expr, std::vector<int64_t>& extents) {
    ASR::dimension_t* dims = nullptr;
    size_t rank = ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(expr), dims);
    extents.clear();
    for (size_t i = 0; i < rank; i++) {
        int64_t extent = 0;
        if (dims[i].m_length == nullptr ||
                !ASRUtils::extract_value(dims[i].m_length, extent)) {
            if (ASR::is_a<ASR::ArraySection_t>(*expr)) {
                return get_compile_time_section_extents(
                    ASR::down_cast<ASR::ArraySection_t>(expr), extents);
            }
            return false;
        }
        extents.push_back(extent);
    }
    return true;
}

// Whether the extents of `target` and of all `components` are known at
// compile time and equal, so that a runtime shape check cannot fail.
static bool have_same_compile_time_shape(ASR::expr_t* target,
        const Vec<ASR::expr_t*>& components) {
    std::vector<int64_t> target_extents, extents;
    if (!get_compile_time_extents(target, target_extents)) {
        return false;
    }
    for (size_t i = 0; i < components.size(); i++) {
        if (!get_compile_time_extents(components[i], extents) ||
                extents != target_extents) {
            return false;
        }
    }
    return true;
}

// Replaces each occurrence of the expression `placeholder` with a copy of
// `value`.
class ReplacePlaceholder: public ASR::BaseExprReplacer<ReplacePlaceholder> {

    private:

    Allocator& al;
    ASR::expr_t* placeholder;
    ASR::expr_t* value;

    public:

    ReplacePlaceholder(Allocator& al_, ASR::expr_t* placeholder_, ASR::expr_t* value_):
        al(al_), placeholder(placeholder_), value(value_) {}

    void replace_Var(ASR::Var_t* x) {
        if (&x->base == placeholder) {
            ASRUtils::ExprStmtDuplicator duplicator(al);
            *current_expr = duplicator.duplicate_expr(value);
        }
    }

};

class ArrayOpVisitor: public ASR::CallReplacerOnExpressionsVisitor<ArrayOpVisitor> {
    private:

    Allocator& al;
    ReplaceArrayOp replacer;
    Vec<ASR::stmt_t*> pass_result;
    Vec<ASR::stmt_t*>* parent_body;
    bool realloc_lhs;
    bool bounds_checking;
    bool remove_original_stmt;
    const LCompilers::PassOptions& pass_options;
    inline static std::set<const ASR::Assignment_t*> debug_inserted;

    public:

    int get_index_kind() const {
        return pass_options.descriptor_index_64 ? 8 : 4;
    }

    ASR::ttype_t* get_index_type(const Location& loc) {
        return ASRUtils::TYPE(ASR::make_Integer_t(al, loc, get_index_kind()));
    }

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.current_scope = current_scope;
        replacer.replace_expr(*current_expr);
    }

    ArrayOpVisitor(Allocator& al_, const LCompilers::PassOptions& pass_options_):
        al(al_), replacer(al, pass_result, remove_original_stmt),
        parent_body(nullptr), realloc_lhs(pass_options_.realloc_lhs_arrays),
        bounds_checking(pass_options_.bounds_checking),
        remove_original_stmt(false), pass_options(pass_options_) {
        pass_result.n = 0;
        pass_result.reserve(al, 0);
    }

    void visit_Template(const ASR::Template_t& /*x*/) {
        // Scalarize concrete specializations, not deferred-type definitions.
    }

    void visit_Variable(const ASR::Variable_t& /*x*/) {
        // Do nothing
    }

    void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
        bool remove_original_stmt_copy = remove_original_stmt;
        Vec<ASR::stmt_t*> body;
        body.reserve(al, n_body);
        if( parent_body ) {
            for (size_t j=0; j < pass_result.size(); j++) {
                parent_body->push_back(al, pass_result[j]);
            }
        }
        for (size_t i = 0; i < n_body; i++) {
            pass_result.n = 0;
            pass_result.reserve(al, 1);
            remove_original_stmt = false;
            Vec<ASR::stmt_t*>* parent_body_copy = parent_body;
            parent_body = &body;
            visit_stmt(*m_body[i]);
            parent_body = parent_body_copy;
            if( pass_result.size() > 0 ) {
                for (size_t j=0; j < pass_result.size(); j++) {
                    body.push_back(al, pass_result[j]);
                }
            } else {
                if( !remove_original_stmt ) {
                    body.push_back(al, m_body[i]);
                    remove_original_stmt = false;
                }
            }
        }
        m_body = body.p;
        n_body = body.size();
        pass_result.n = 0;
        remove_original_stmt = remove_original_stmt_copy;
    }

    bool call_replace_on_expr(ASR::exprType expr_type) {
        switch( expr_type ) {
            case ASR::exprType::ArrayConstant:
            case ASR::exprType::ArrayConstructor: {
                return true;
            }
            default: {
                return false;
            }
        }
    }

    void increment_index_variables(std::unordered_map<size_t, Vec<ASR::expr_t*>>& var2indices,
                                   size_t var_with_maxrank, int64_t loop_depth,
                                   Vec<ASR::stmt_t*>& do_loop_body, const Location& loc,
                                   std::unordered_map<ASR::expr_t*, ASR::expr_t*>* index2step = nullptr) {
        ASR::expr_t* default_step = make_ConstantWithKind(make_IntegerConstant_t, make_Integer_t, 1, get_index_kind(), loc);
        for( size_t i = 0; i < var2indices.size(); i++ ) {
            if( i == var_with_maxrank ) {
                continue;
            }
            // Skip variables with lower rank than the current loop depth
            if( loop_depth >= static_cast<int64_t>(var2indices[i].n) ) {
                continue;
            }
            ASR::expr_t* index_var = var2indices[i].p[loop_depth];
            if( index_var == nullptr ) {
                continue;
            }
            ASR::expr_t* step = default_step;
            if( index2step != nullptr ) {
                auto it = index2step->find(index_var);
                if( it != index2step->end() ) {
                    step = it->second;
                }
            }
            ASR::expr_t* plus_one = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, loc, index_var,
                ASR::binopType::Add, step, ASRUtils::expr_type(index_var), nullptr));
            ASR::stmt_t* increment = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                al, loc, index_var, plus_one, nullptr, false, false));
            do_loop_body.push_back(al, increment);
        }
    }

    void set_index_variables(std::unordered_map<size_t, Vec<ASR::expr_t*>>& var2indices,
                             Vec<ASR::expr_t*>& vars_expr, size_t var_with_maxrank,
                             int64_t loop_depth, Vec<ASR::stmt_t*>& dest_vec, const Location& loc) {
        for( size_t i = 0; i < var2indices.size(); i++ ) {
            if( i == var_with_maxrank ) {
                continue;
            }
            // Skip variables with lower rank than the current loop depth
            if( loop_depth >= static_cast<int64_t>(var2indices[i].n) ) {
                continue;
            }
            ASR::expr_t* index_var = var2indices[i].p[loop_depth];
            if( index_var == nullptr ) {
                continue;
            }
            ASR::expr_t* lbound = nullptr;
            ASR::expr_t* ubound = nullptr;
            ASR::expr_t* step = nullptr;
            get_loop_bounds(vars_expr[i], loop_depth, lbound, ubound, step);
            ASR::stmt_t* set_index_var = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                al, loc, index_var, lbound, nullptr, false, false));
            dest_vec.push_back(al, set_index_var);
        }
    }

    ASR::expr_t* to_index_kind(ASR::expr_t* expr) {
        if( ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(expr)) ==
                get_index_kind() ) {
            return expr;
        }
        ASRUtils::ASRBuilder builder(al, expr->base.loc);
        return builder.i2i_t(expr, get_index_type(expr->base.loc));
    }

    // The bounds and step that dimension `dim` (0-based) of the array `var`
    // is traversed with: for a vector-subscripted selection, the bounds of the
    // vector subscript or the subscript triplet; for a plain section, those of
    // its subscript triplet; and its own bounds otherwise.
    // `step` is nullptr for a unit step.
    void get_loop_bounds(ASR::expr_t* var, size_t dim, ASR::expr_t*& start,
            ASR::expr_t*& end, ASR::expr_t*& step) {
        step = nullptr;
        if( ASRUtils::is_vector_subscripted_selection(var) ) {
            ASR::array_index_t* m_args = nullptr;
            size_t n_args = 0;
            ASRUtils::extract_indices(var, m_args, n_args);
            ASR::expr_t* base = ASR::is_a<ASR::ArraySection_t>(*var)
                ? ASR::down_cast<ASR::ArraySection_t>(var)->m_v
                : ASR::down_cast<ASR::ArrayItem_t>(var)->m_v;
            size_t arg = 0;
            for( size_t rank_dim = 0; arg < n_args; arg++ ) {
                if( !is_scalar_subscript(m_args[arg]) ) {
                    if( rank_dim == dim ) {
                        break;
                    }
                    rank_dim++;
                }
            }
            LCOMPILERS_ASSERT(arg < n_args);
            ASR::array_index_t& index = m_args[arg];
            if( is_vector_subscript(index) ) {
                ASR::expr_t* bound_src = vector_subscript_bound_source(index.m_right);
                start = PassUtils::get_bound(bound_src, 1, "lbound", al, get_index_kind());
                end = PassUtils::get_bound(bound_src, 1, "ubound", al, get_index_kind());
                return ;
            }
            ASRUtils::ExprStmtDuplicator duplicator(al);
            start = index.m_left ? to_index_kind(duplicator.duplicate_expr(index.m_left))
                : PassUtils::get_bound(base, arg + 1, "lbound", al, get_index_kind());
            end = index.m_right ? to_index_kind(duplicator.duplicate_expr(index.m_right))
                : PassUtils::get_bound(base, arg + 1, "ubound", al, get_index_kind());
            int64_t step_value = 0;
            if( index.m_step != nullptr && !(ASRUtils::extract_value(
                    ASRUtils::expr_value(index.m_step), step_value) && step_value == 1) ) {
                step = to_index_kind(duplicator.duplicate_expr(index.m_step));
            }
            return ;
        }
        if( !ASR::is_a<ASR::ArraySection_t>(*var) ) {
            start = PassUtils::get_bound(var, dim + 1, "lbound", al, get_index_kind());
            end = PassUtils::get_bound(var, dim + 1, "ubound", al, get_index_kind());
            return ;
        }
        ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(var);
        size_t arg = 0;
        for( size_t rank_dim = 0; arg < section->n_args; arg++ ) {
            if( !is_scalar_subscript(section->m_args[arg]) ) {
                if( rank_dim == dim ) {
                    break;
                }
                rank_dim++;
            }
        }
        LCOMPILERS_ASSERT(arg < section->n_args);
        ASR::array_index_t& triplet = section->m_args[arg];
        ASRUtils::ExprStmtDuplicator duplicator(al);
        start = triplet.m_left ? to_index_kind(duplicator.duplicate_expr(triplet.m_left))
            : PassUtils::get_bound(section->m_v, arg + 1, "lbound", al, get_index_kind());
        end = triplet.m_right ? to_index_kind(duplicator.duplicate_expr(triplet.m_right))
            : PassUtils::get_bound(section->m_v, arg + 1, "ubound", al, get_index_kind());
        int64_t step_value = 0;
        if( triplet.m_step != nullptr && !(ASRUtils::extract_value(
                ASRUtils::expr_value(triplet.m_step), step_value) && step_value == 1) ) {
            step = to_index_kind(duplicator.duplicate_expr(triplet.m_step));
        }
    }

    // Whether `subscript` of dimension `dim` (0-based) of the array `v` is
    // known not to lie beyond its bound `bound` of that dimension: below the
    // lower bound for `LBound`, above the upper one for `UBound`.
    static bool is_subscript_within_bound(ASR::expr_t* v, size_t dim,
            ASR::expr_t* subscript, ASR::arrayboundType bound) {
        if( ASR::is_a<ASR::ArrayBound_t>(*subscript) ) {
            ASR::ArrayBound_t* array_bound = ASR::down_cast<ASR::ArrayBound_t>(subscript);
            int64_t bound_dim = 0;
            if( array_bound->m_bound == bound && array_bound->m_dim != nullptr &&
                ASR::is_a<ASR::Var_t>(*array_bound->m_v) && ASR::is_a<ASR::Var_t>(*v) &&
                ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(array_bound->m_v)->m_v) ==
                ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(v)->m_v) &&
                ASRUtils::extract_value(ASRUtils::expr_value(array_bound->m_dim), bound_dim) &&
                bound_dim == static_cast<int64_t>(dim) + 1 ) {
                return true;
            }
        }
        ASR::dimension_t* dims = nullptr;
        size_t rank = ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(v), dims);
        int64_t value = 0, start = 0, length = 0;
        if( dim >= rank || dims[dim].m_start == nullptr || dims[dim].m_length == nullptr ||
            !ASRUtils::extract_value(ASRUtils::expr_value(subscript), value) ||
            !ASRUtils::extract_value(ASRUtils::expr_value(dims[dim].m_start), start) ||
            !ASRUtils::extract_value(ASRUtils::expr_value(dims[dim].m_length), length) ) {
            return false;
        }
        return bound == ASR::arrayboundType::LBound ? value >= start
            : value <= start + length - 1;
    }

    // Whether evaluating `subscript` once more has no effect.
    static bool can_reevaluate_subscript(ASR::expr_t* subscript) {
        return ASRUtils::is_value_constant(ASRUtils::expr_value(subscript)) ||
            ASR::is_a<ASR::Var_t>(*subscript) ||
            PassUtils::is_reevaluable_integer_expr(subscript, true, true);
    }

    // The reference to the element of the base array of `section` that
    // `subscripts` select, which checks it to be within the bounds.
    ASR::stmt_t* check_section_element(ASR::ArraySection_t* section,
            Vec<ASR::array_index_t>& subscripts, const std::string& name_hint,
            const Location& loc) {
        ASRUtils::ASRBuilder b(al, loc);
        ASR::ttype_t* element_type = ASRUtils::extract_type(section->m_type);
        ASR::expr_t* element = ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(al,
            loc, section->m_v, subscripts.p, subscripts.size(), element_type,
            ASR::arraystorageType::ColMajor, nullptr, false));
        std::string name = current_scope->get_unique_name(name_hint);
        ASR::symbol_t* temp = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
            al, loc, current_scope, s2c(al, name), nullptr, 0, ASR::intentType::Local,
            nullptr, nullptr, ASR::storage_typeType::Default,
            ASRUtils::duplicate_type(al, element_type), nullptr, ASR::abiType::Source,
            ASR::accessType::Public, ASR::presenceType::Required, false));
        current_scope->add_symbol(name, temp);
        return b.Assignment(ASRUtils::EXPR(ASR::make_Var_t(al, loc, temp)), element);
    }

    // Whether every element of the base array that the loops over the
    // triplets of the section `section` reference is within its bounds.
    // The subscripts that the loop over a triplet runs through lie between
    // its start and its end, so it suffices that its end is known to be
    // within the bounds and that the subscripts of the first element
    // referenced, its starts and the scalar subscripts, are. With bounds
    // checking, those not known at compile time are checked once, before
    // the loops, by referencing that element if the section is not empty
    // and its elements are of intrinsic numeric or logical type. With
    // `check_last_element`, an end not known to be within the bounds is
    // checked the same way, by referencing the last element of the section.
    bool is_section_traversal_in_bounds(ASR::ArraySection_t* section,
            const Location& loc, bool check_last_element=false) {
        ASRUtils::ASRBuilder b(al, loc);
        bool check_first_element = false;
        bool check_last = false;
        ASR::expr_t* is_not_empty = nullptr;
        for( size_t i = 0; i < section->n_args; i++ ) {
            ASR::array_index_t& index = section->m_args[i];
            if( is_scalar_subscript(index) ) {
                if( index.m_right == nullptr ) {
                    return false;
                }
                check_first_element = check_first_element ||
                    !is_subscript_within_bound(section->m_v, i, index.m_right,
                        ASR::arrayboundType::LBound) ||
                    !is_subscript_within_bound(section->m_v, i, index.m_right,
                        ASR::arrayboundType::UBound);
                continue;
            }
            int64_t step = 0;
            if( index.m_left == nullptr || index.m_right == nullptr ||
                index.m_step == nullptr ||
                !ASRUtils::extract_value(ASRUtils::expr_value(index.m_step), step) ||
                step == 0 ) {
                return false;
            }
            ASR::arrayboundType start_bound = step > 0 ?
                ASR::arrayboundType::LBound : ASR::arrayboundType::UBound;
            ASR::arrayboundType end_bound = step > 0 ?
                ASR::arrayboundType::UBound : ASR::arrayboundType::LBound;
            if( !is_subscript_within_bound(section->m_v, i, index.m_right, end_bound) ) {
                if( !check_last_element ) {
                    return false;
                }
                check_last = true;
            }
            check_first_element = check_first_element ||
                !is_subscript_within_bound(section->m_v, i, index.m_left, start_bound);
            int64_t start = 0, end = 0;
            if( ASRUtils::extract_value(ASRUtils::expr_value(index.m_left), start) &&
                ASRUtils::extract_value(ASRUtils::expr_value(index.m_right), end) ) {
                if( step > 0 ? start > end : start < end ) {
                    // The section is empty, no element is referenced
                    return true;
                }
                continue;
            }
            ASRUtils::ExprStmtDuplicator duplicator(al);
            ASR::expr_t* start_expr = duplicator.duplicate_expr(index.m_left);
            ASR::expr_t* end_expr = duplicator.duplicate_expr(index.m_right);
            ASR::expr_t* is_dim_not_empty = step > 0 ? b.LtE(start_expr, end_expr)
                : b.GtE(start_expr, end_expr);
            is_not_empty = is_not_empty ? b.And(is_not_empty, is_dim_not_empty)
                : is_dim_not_empty;
        }
        if( !check_first_element && !check_last ) {
            return true;
        }
        ASR::ttype_t* element_type = ASRUtils::extract_type(section->m_type);
        if( !bounds_checking || !(ASR::is_a<ASR::Integer_t>(*element_type) ||
                ASR::is_a<ASR::UnsignedInteger_t>(*element_type) ||
                ASR::is_a<ASR::Real_t>(*element_type) ||
                ASR::is_a<ASR::Complex_t>(*element_type) ||
                ASR::is_a<ASR::Logical_t>(*element_type)) ) {
            return false;
        }
        for( size_t i = 0; i < section->n_args; i++ ) {
            ASR::array_index_t& index = section->m_args[i];
            if( !can_reevaluate_subscript(index.m_right) ||
                (index.m_left != nullptr && !can_reevaluate_subscript(index.m_left)) ) {
                return false;
            }
        }
        ASRUtils::ExprStmtDuplicator duplicator(al);
        std::vector<ASR::stmt_t*> checks;
        if( check_first_element ) {
            Vec<ASR::array_index_t> args;
            args.reserve(al, section->n_args);
            for( size_t i = 0; i < section->n_args; i++ ) {
                ASR::array_index_t arg;
                arg.loc = loc;
                arg.m_left = nullptr;
                arg.m_step = nullptr;
                arg.m_right = duplicator.duplicate_expr(is_scalar_subscript(section->m_args[i]) ?
                    section->m_args[i].m_right : section->m_args[i].m_left);
                args.push_back(al, arg);
            }
            checks.push_back(check_section_element(section, args,
                "__libasr_section_first_element_", loc));
        }
        if( check_last ) {
            // The last subscript a triplet selects is
            // start + (end - start) / step * step
            Vec<ASR::array_index_t> args;
            args.reserve(al, section->n_args);
            for( size_t i = 0; i < section->n_args; i++ ) {
                ASR::array_index_t& index = section->m_args[i];
                ASR::array_index_t arg;
                arg.loc = loc;
                arg.m_left = nullptr;
                arg.m_step = nullptr;
                if( is_scalar_subscript(index) ) {
                    arg.m_right = duplicator.duplicate_expr(index.m_right);
                } else {
                    int64_t step = 0;
                    ASRUtils::extract_value(ASRUtils::expr_value(index.m_step), step);
                    ASR::expr_t* end = to_index_kind(duplicator.duplicate_expr(index.m_right));
                    if( step == 1 ) {
                        arg.m_right = end;
                    } else {
                        ASR::expr_t* start = to_index_kind(duplicator.duplicate_expr(index.m_left));
                        ASR::expr_t* step_expr = to_index_kind(duplicator.duplicate_expr(index.m_step));
                        arg.m_right = b.Add(duplicator.duplicate_expr(start), b.Mul(b.Div(
                            b.Sub(end, start), step_expr), duplicator.duplicate_expr(step_expr)));
                    }
                }
                args.push_back(al, arg);
            }
            checks.push_back(check_section_element(section, args,
                "__libasr_section_last_element_", loc));
        }
        if( is_not_empty != nullptr ) {
            pass_result.push_back(al, b.If(is_not_empty, checks, {}));
        } else {
            for( ASR::stmt_t* check: checks ) {
                pass_result.push_back(al, check);
            }
        }
        return true;
    }

    ASR::expr_t* contiguous_array_storage(ASR::expr_t* array,
            const Location& loc) {
        // Device preparation owns array storage; its arrays already lower to
        // device pointers, not the host descriptors this optimization exposes.
        for( SymbolTable* scope = current_scope; scope; scope = scope->parent ) {
            if( scope->asr_owner && ASR::is_a<ASR::symbol_t>(*scope->asr_owner) &&
                    ASRUtils::runs_on_device(
                        ASR::down_cast<ASR::symbol_t>(scope->asr_owner)) ) {
                return array;
            }
        }
        ASR::ttype_t* type = ASRUtils::expr_type(array);
        if( !pass_options.fast || bounds_checking || !ASRUtils::is_array(type) ||
                !ASRUtils::is_contiguous_array_designator(array) ||
                ASRUtils::extract_physical_type(type) !=
                    ASR::array_physical_typeType::DescriptorArray ) {
            return array;
        }
        ASR::ttype_t* element = ASRUtils::extract_type(type);
        if( !ASR::is_a<ASR::Integer_t>(*element) &&
                !ASR::is_a<ASR::UnsignedInteger_t>(*element) &&
                !ASR::is_a<ASR::Real_t>(*element) &&
                !ASR::is_a<ASR::Complex_t>(*element) ) {
            return array;
        }
        ASR::expr_t* base = array;
        while( ASR::is_a<ASR::StructInstanceMember_t>(*base) ) {
            base = ASR::down_cast<ASR::StructInstanceMember_t>(base)->m_v;
        }
        if( !ASR::is_a<ASR::Var_t>(*base) ) {
            return array;
        }
        // Expose the layout promised by the declaration without changing
        // the descriptor's lower bounds.
        size_t rank = ASRUtils::extract_n_dims_from_ttype(type);
        Vec<ASR::dimension_t> dims;
        dims.reserve(al, rank);
        ASRUtils::ASRBuilder b(al, loc);
        ASR::ttype_t* index_type = get_index_type(loc);
        for( size_t i = 0; i < rank; i++ ) {
            ASR::dimension_t dim;
            dim.loc = loc;
            dim.m_start = PassUtils::get_bound(array, i + 1,
                "lbound", al, get_index_kind());
            dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(al, loc,
                array, b.i_t(i + 1, index_type), index_type, nullptr));
            dims.push_back(al, dim);
        }
        ASR::ttype_t* storage_type = ASRUtils::duplicate_type(al,
            ASRUtils::type_get_past_allocatable_pointer(type), &dims,
            ASR::array_physical_typeType::PointerArray, true);
        return ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
            al, loc, array, ASR::array_physical_typeType::DescriptorArray,
            ASR::array_physical_typeType::PointerArray, storage_type, nullptr));
    }

    ASR::expr_t* contiguous_array_item(ASR::expr_t* item,
            const Location& loc) {
        ASR::ArrayItem_t* ref = ASR::down_cast<ASR::ArrayItem_t>(item);
        ref->m_v = contiguous_array_storage(ref->m_v, loc);
        return item;
    }

    void visit_Associate(const ASR::Associate_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<ArrayOpVisitor>::visit_Associate(x);
        // Unlike an assignment, the association with an array of size zero
        // has an effect: the pointer gets a target and bounds.
        remove_original_stmt = false;
        ASR::expr_t* value = ASRUtils::get_past_array_physical_cast(x.m_value);
        if( ASR::is_a<ASR::ArraySection_t>(*value) ) {
            ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(value);
            ASR::expr_t* storage = contiguous_array_storage(section->m_v,
                section->base.base.loc);
            if( storage != section->m_v ) {
                // A vector subscript can also reference this section through
                // an ArrayItem that still expects its descriptor.
                ASRUtils::ExprStmtDuplicator duplicator(al);
                ASR::Associate_t& associate = const_cast<ASR::Associate_t&>(x);
                associate.m_value = duplicator.duplicate_expr(x.m_value);
                section = ASR::down_cast<ASR::ArraySection_t>(
                    ASRUtils::get_past_array_physical_cast(associate.m_value));
                section->m_v = storage;
            }
        }
    }

    // The element of the base array of `selection` (a vector-subscripted
    // ArrayItem or ArraySection) that the loop indices `indices` select:
    // scalar subscripts stay as written, vector subscripts index into their
    // subscript array, and triplet dimensions use the loop index directly.
    ASR::expr_t* index_vector_subscripted_selection(ASR::expr_t* selection,
            Vec<ASR::expr_t*>& indices, const Location& loc) {
        ASR::array_index_t* m_args = nullptr;
        size_t n_args = 0;
        ASRUtils::extract_indices(selection, m_args, n_args);
        ASR::expr_t* base = ASR::is_a<ASR::ArraySection_t>(*selection)
            ? ASR::down_cast<ASR::ArraySection_t>(selection)->m_v
            : ASR::down_cast<ASR::ArrayItem_t>(selection)->m_v;
        Vec<ASR::array_index_t> args;
        args.reserve(al, n_args);
        size_t k = 0;
        for( size_t a = 0; a < n_args; a++ ) {
            ASR::array_index_t arg;
            arg.loc = loc;
            arg.m_left = nullptr;
            arg.m_step = nullptr;
            if( is_scalar_subscript(m_args[a]) ) {
                arg.m_right = m_args[a].m_right;
            } else if( is_vector_subscript(m_args[a]) ) {
                arg.m_right = vector_subscript_element(
                    m_args[a].m_right, indices[k++], loc);
            } else {
                arg.m_right = indices[k++];
            }
            args.push_back(al, arg);
        }
        return contiguous_array_item(ASRUtils::EXPR(
            ASRUtils::make_ArrayItem_t_util(al, loc,
            base, args.p, args.size(),
            ASRUtils::extract_type(ASRUtils::expr_type(selection)),
            ASR::arraystorageType::ColMajor, nullptr,
            /*in_bounds=*/false)), loc);
    }

    // The element of the base array of `section` that the loop indices
    // `indices` select, one index for each subscript triplet.
    ASR::expr_t* index_section_through_base(ASR::ArraySection_t* section,
            Vec<ASR::expr_t*>& indices, const Location& loc, bool in_bounds) {
        Vec<ASR::array_index_t> args;
        args.reserve(al, section->n_args);
        size_t k = 0;
        for( size_t i = 0; i < section->n_args; i++ ) {
            ASR::array_index_t arg;
            arg.loc = loc;
            arg.m_left = nullptr;
            arg.m_step = nullptr;
            arg.m_right = is_scalar_subscript(section->m_args[i]) ?
                section->m_args[i].m_right : indices[k++];
            args.push_back(al, arg);
        }
        return contiguous_array_item(ASRUtils::EXPR(
            ASRUtils::make_ArrayItem_t_util(al, loc,
            section->m_v, args.p, args.size(),
            ASRUtils::extract_type(section->m_type),
            ASR::arraystorageType::ColMajor, nullptr, in_bounds)), loc);
    }

    enum IndexType {
        ScalarIndex, ArrayIndex
    };

    void set_index_variables(std::unordered_map<size_t, Vec<ASR::expr_t*>>& var2indices,
                             std::unordered_map<ASR::expr_t*, std::pair<ASR::expr_t*, IndexType>>& index2var,
                             size_t var_with_maxrank, int64_t loop_depth,
                             Vec<ASR::stmt_t*>& dest_vec, const Location& loc) {
        for( size_t i = 0; i < var2indices.size(); i++ ) {
            if( i == var_with_maxrank ) {
                continue;
            }
            // Skip variables with lower rank than the current loop depth
            if( loop_depth >= static_cast<int64_t>(var2indices[i].n) ) {
                continue;
            }
            ASR::expr_t* index_var = var2indices[i].p[loop_depth];
            if( index_var == nullptr ) {
                continue;
            }
            size_t bound_dim = loop_depth + 1;
            if( index2var[index_var].second == IndexType::ArrayIndex ) {
                bound_dim = 1;
            }
            ASR::expr_t* lbound;
            if( !ASRUtils::is_array(ASRUtils::expr_type(index2var[index_var].first)) ){
                lbound = index2var[index_var].first;
            } else {
                lbound = PassUtils::get_bound(
                    index2var[index_var].first, bound_dim, "lbound", al, get_index_kind());
            }
            ASR::stmt_t* set_index_var = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                al, loc, index_var, lbound, nullptr, false, false));
            dest_vec.push_back(al, set_index_var);
        }
    }

    inline void fill_array_indices_in_vars_expr(
        ASR::expr_t* expr, bool is_expr_array,
        Vec<ASR::expr_t*>& vars_expr,
        size_t& offset_for_array_indices) {
        if( is_expr_array ) {
            ASR::array_index_t* m_args = nullptr; size_t n_args = 0;
            ASRUtils::extract_indices(expr, m_args, n_args);
            for( size_t i = 0; i < n_args; i++ ) {
                if( m_args[i].m_left == nullptr &&
                    m_args[i].m_right != nullptr &&
                    m_args[i].m_step == nullptr ) {
                    if( ASRUtils::is_array(ASRUtils::expr_type(
                            m_args[i].m_right)) ) {
                        vars_expr.push_back(al, m_args[i].m_right);
                    }
                }
            }
            offset_for_array_indices++;
        }
    }

    // The array whose bounds are the index space of `at` in
    // `vector_subscript_element`. For `A(B(V))` that is `V`, not `B(V)`:
    // the bounds of `B(V)` are an array reference indexed by the whole of `V`.
    ASR::expr_t* vector_subscript_bound_source(ASR::expr_t* vector) {
        while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vector)) {
            vector = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vector)->m_arg;
        }
        if (ASR::is_a<ASR::ArrayItem_t>(*vector)) {
            ASR::ArrayItem_t* inner = ASR::down_cast<ASR::ArrayItem_t>(vector);
            if (ASRUtils::is_array_indexed_with_array_indices(
                    inner->m_args, inner->n_args)) {
                for (size_t i = 0; i < inner->n_args; i++) {
                    ASR::array_index_t arg = inner->m_args[i];
                    if (arg.m_left == nullptr && arg.m_right != nullptr &&
                            arg.m_step == nullptr &&
                            ASRUtils::is_array(ASRUtils::expr_type(arg.m_right))) {
                        return vector_subscript_bound_source(arg.m_right);
                    }
                }
            }
        }
        if (ASR::is_a<ASR::ArraySection_t>(*vector)) {
            ASR::ArraySection_t* inner = ASR::down_cast<ASR::ArraySection_t>(vector);
            int triplets = 0;
            ASR::expr_t* vector_index = nullptr;
            for (size_t i = 0; i < inner->n_args; i++) {
                ASR::array_index_t arg = inner->m_args[i];
                bool indexed = arg.m_left == nullptr && arg.m_right != nullptr &&
                    arg.m_step == nullptr;
                if (indexed && ASRUtils::is_array(ASRUtils::expr_type(arg.m_right))) {
                    vector_index = arg.m_right;
                } else if (!indexed) {
                    triplets++;
                }
            }
            if (vector_index != nullptr && triplets == 0) {
                return vector_subscript_bound_source(vector_index);
            }
        }
        return vector;
    }

    // Element `at` of a vector subscript. The element of `A(V)` is `A(V(at))`.
    // Indexing the whole vector expression, `(A(V))(at)`, leaves `V` as the
    // index, and code generation then sign-extends that array.
    ASR::expr_t* vector_subscript_element(ASR::expr_t* vector, ASR::expr_t* at,
            const Location& loc) {
        while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vector)) {
            vector = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vector)->m_arg;
        }
        if (ASR::is_a<ASR::ArrayItem_t>(*vector)) {
            ASR::ArrayItem_t* inner = ASR::down_cast<ASR::ArrayItem_t>(vector);
            if (ASRUtils::is_array_indexed_with_array_indices(
                    inner->m_args, inner->n_args)) {
                Vec<ASR::array_index_t> args;
                args.reserve(al, inner->n_args);
                for (size_t i = 0; i < inner->n_args; i++) {
                    ASR::array_index_t arg = inner->m_args[i];
                    if (arg.m_left == nullptr && arg.m_right != nullptr &&
                            arg.m_step == nullptr &&
                            ASRUtils::is_array(ASRUtils::expr_type(arg.m_right))) {
                        arg.m_right = vector_subscript_element(
                            arg.m_right, at, loc);
                    }
                    args.push_back(al, arg);
                }
                ASR::ttype_t* elem_type = ASRUtils::extract_type(
                    ASRUtils::expr_type(vector));
                return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(al, loc,
                    inner->m_v, args.p, args.size(), elem_type,
                    ASR::arraystorageType::ColMajor, nullptr));
            }
        }
        if (ASR::is_a<ASR::ArraySection_t>(*vector)) {
            ASR::ArraySection_t* inner = ASR::down_cast<ASR::ArraySection_t>(vector);
            int triplets = 0;
            int triplet_pos = -1;
            bool has_vector = false;
            for (size_t i = 0; i < inner->n_args; i++) {
                ASR::array_index_t arg = inner->m_args[i];
                bool indexed = arg.m_left == nullptr && arg.m_right != nullptr &&
                    arg.m_step == nullptr;
                if (indexed && ASRUtils::is_array(ASRUtils::expr_type(arg.m_right))) {
                    has_vector = true;
                } else if (!indexed) {
                    triplets++;
                    triplet_pos = static_cast<int>(i);
                }
            }
            if (has_vector) {
                Vec<ASR::array_index_t> args;
                args.reserve(al, inner->n_args);
                for (size_t i = 0; i < inner->n_args; i++) {
                    ASR::array_index_t arg = inner->m_args[i];
                    if (arg.m_left == nullptr && arg.m_right != nullptr &&
                            arg.m_step == nullptr &&
                            ASRUtils::is_array(ASRUtils::expr_type(arg.m_right))) {
                        arg.m_right = vector_subscript_element(
                            arg.m_right, at, loc);
                    }
                    args.push_back(al, arg);
                }
                if (triplets == 0) {
                    ASR::ttype_t* elem_type = ASRUtils::extract_type(
                        ASRUtils::expr_type(vector));
                    return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(al, loc,
                        inner->m_v, args.p, args.size(), elem_type,
                        ASR::arraystorageType::ColMajor, nullptr));
                }
            } else if (triplets == 1) {
                ASR::ttype_t* int_type = get_index_type(loc);
                int ikind = get_index_kind();
                ASR::expr_t* one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, loc, 1, int_type));
                ASR::array_index_t triplet = inner->m_args[triplet_pos];
                ASRUtils::ExprStmtDuplicator duplicator(al);
                ASR::expr_t* start = triplet.m_left != nullptr ?
                    to_index_kind(duplicator.duplicate_expr(triplet.m_left)) :
                    PassUtils::get_bound(inner->m_v, triplet_pos + 1, "lbound",
                        al, ikind);
                ASR::expr_t* step = triplet.m_step != nullptr ?
                    to_index_kind(duplicator.duplicate_expr(triplet.m_step)) : one;
                ASR::expr_t* lb = PassUtils::get_bound(vector, 1, "lbound", al, ikind);
                ASR::expr_t* offset = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(
                    al, loc, at, ASR::binopType::Sub, lb, int_type, nullptr));
                ASR::expr_t* scaled = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(
                    al, loc, offset, ASR::binopType::Mul, step, int_type, nullptr));
                ASR::expr_t* subscript = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(
                    al, loc, start, ASR::binopType::Add, scaled, int_type, nullptr));
                Vec<ASR::array_index_t> args;
                args.reserve(al, inner->n_args);
                for (size_t i = 0; i < inner->n_args; i++) {
                    ASR::array_index_t arg = inner->m_args[i];
                    if (static_cast<int>(i) == triplet_pos) {
                        arg.m_left = nullptr;
                        arg.m_right = subscript;
                        arg.m_step = nullptr;
                    }
                    args.push_back(al, arg);
                }
                ASR::ttype_t* elem_type = ASRUtils::extract_type(
                    ASRUtils::expr_type(vector));
                return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(al, loc,
                    inner->m_v, args.p, args.size(), elem_type,
                    ASR::arraystorageType::ColMajor, nullptr));
            }
        }
        Vec<ASR::array_index_t> indices;
        indices.reserve(al, 1);
        ASR::array_index_t index;
        index.loc = loc;
        index.m_left = nullptr;
        index.m_right = at;
        index.m_step = nullptr;
        indices.push_back(al, index);
        ASR::ttype_t* nested_index_type = ASRUtils::extract_type(
            ASRUtils::expr_type(vector));
        return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(al, loc,
            vector, indices.p, 1, nested_index_type,
            ASR::arraystorageType::ColMajor, nullptr));
    }

    // The address of the array the loop indexes: `s` in `s%val` with `s` an array.
    ASR::expr_t** indexed_array_address(ASR::expr_t** expr_address) {
        ASR::expr_t** vector_subscripted_base =
            ASRUtils::vector_subscripted_struct_base(expr_address);
        if( vector_subscripted_base != nullptr ) {
            return vector_subscripted_base;
        }
        ASR::expr_t* expr = *expr_address;
        if( !ASR::is_a<ASR::StructInstanceMember_t>(*expr) &&
            !(ASR::is_a<ASR::ArrayItem_t>(*expr) &&
              ASRUtils::struct_base_lending_shape(
                ASR::down_cast<ASR::ArrayItem_t>(expr)) != nullptr) ) {
            return expr_address;
        }
        Vec<ASR::expr_t**> arrays; arrays.reserve(al, 1);
        ArrayVarAddressCollector collector(al, arrays);
        collector.current_expr = expr_address;
        collector.call_replacer();
        return arrays.size() == 1 ? arrays[0] : expr_address;
    }

    inline void create_array_item_array_indexed_expr(
            ASR::expr_t* expr, ASR::expr_t** expr_address,
            bool is_expr_array, int var2indices_key,
            size_t var_rank, const Location& loc,
            std::unordered_map<size_t, Vec<ASR::expr_t*>>& var2indices,
            size_t& j) {
        if( is_expr_array ) {
            ASR::array_index_t* m_args = nullptr; size_t n_args = 0;
            Vec<ASR::array_index_t> array_item_args;
            array_item_args.reserve(al, n_args);
            ASRUtils::extract_indices(expr, m_args, n_args);
            ASRUtils::ExprStmtDuplicator expr_duplicator(al);
            Vec<ASR::expr_t*> new_indices; new_indices.reserve(al, n_args);
            int k = 0;
            for( size_t i = 0; i < (n_args == 0 ? var_rank : n_args); i++ ) {
                if( m_args && m_args[i].m_left == nullptr &&
                    m_args[i].m_right != nullptr &&
                    m_args[i].m_step == nullptr ) {
                    if( ASRUtils::is_array(ASRUtils::expr_type(
                            m_args[i].m_right)) ) {
                        ASR::array_index_t array_index;
                        array_index.loc = loc;
                        array_index.m_left = nullptr;
                        ASR::expr_t* at = var2indices[j][0];
                        new_indices.push_back(al, at);
                        array_index.m_right = vector_subscript_element(
                            m_args[i].m_right, at, loc);
                        array_index.m_step = nullptr;
                        array_item_args.push_back(al, array_index);
                        j++;
                        k++;
                    } else {
                        array_item_args.push_back(al, m_args[i]);
                    }
                } else {
                    ASR::array_index_t index1; index1.loc = loc; index1.m_left = nullptr;
                    index1.m_right = var2indices[var2indices_key][k]; index1.m_step = nullptr;
                    array_item_args.push_back(al, index1);
                    new_indices.push_back(al, var2indices[var2indices_key][k]);
                    k++;
                }
            }
            var2indices[var2indices_key] = new_indices;
            ASR::ttype_t* expr_type = ASRUtils::extract_type(
                    ASRUtils::expr_type(expr));
            *expr_address = ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(
                al, loc, ASRUtils::extract_array_variable(expr), array_item_args.p,
                array_item_args.size(), expr_type, ASR::arraystorageType::ColMajor, nullptr));
        }
    }

    template <typename T>
    void generate_loop_for_array_indexed_with_array_indices(const T& x,
        ASR::expr_t** target_address, ASR::expr_t** value_address,
        const Location& loc) {
        ASR::expr_t** whole_target_address = target_address;
        ASR::expr_t** whole_value_address = value_address;
        target_address = indexed_array_address(target_address);
        value_address = indexed_array_address(value_address);
        ASR::expr_t* target = *target_address;
        ASR::expr_t* value = *value_address;
        size_t var_rank = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(target));
        Vec<ASR::expr_t*> vars_expr; vars_expr.reserve(al, 2);
        bool is_target_array = ASRUtils::is_array(ASRUtils::expr_type(target));
        bool is_value_array = ASRUtils::is_array(ASRUtils::expr_type(value));
        Vec<ASR::array_index_t> array_indices_args; array_indices_args.reserve(al, 1);
        Vec<ASR::array_index_t> rhs_array_indices_args; rhs_array_indices_args.reserve(al, 1);
        int n_array_indices_args = -1;
        int temp_n = -1;
        size_t do_loop_depth = 0;
        if( is_target_array ) {
            vars_expr.push_back(al, ASRUtils::extract_array_variable(target));
            ASRUtils::extract_array_indices(target, al, array_indices_args, n_array_indices_args);
        }
        if( is_value_array ) {
            vars_expr.push_back(al, ASRUtils::extract_array_variable(value));
            ASRUtils::extract_array_indices(value, al, rhs_array_indices_args, temp_n);
        }

        size_t offset_for_array_indices = 0;

        fill_array_indices_in_vars_expr(
            target, is_target_array,
            vars_expr, offset_for_array_indices);
        fill_array_indices_in_vars_expr(
            value, is_value_array,
            vars_expr, offset_for_array_indices);

        // Common code for target and value
        std::unordered_map<size_t, Vec<ASR::expr_t*>> var2indices;
        std::unordered_map<ASR::expr_t*, std::pair<ASR::expr_t*, IndexType>> index2var;
        std::unordered_map<ASR::expr_t*, ASR::expr_t*> index2step;
        ASR::ttype_t* index_type = get_index_type(loc);
        for( size_t i = 0; i < vars_expr.size(); i++ ) {
            Vec<ASR::expr_t*> indices;
            indices.reserve(al, var_rank);
            for( size_t j = 0; j < (i >= offset_for_array_indices ? 1 : var_rank); j++ ) {
                std::string index_var_name = current_scope->get_unique_name(
                    "__libasr_index_" + std::to_string(j) + "_");
                ASR::symbol_t* index = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
                    al, loc, current_scope, s2c(al, index_var_name), nullptr, 0, ASR::intentType::Local,
                    nullptr, nullptr, ASR::storage_typeType::Default, index_type, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false));
                current_scope->add_symbol(index_var_name, index);
                ASR::expr_t* index_expr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, index));
                if ((i == offset_for_array_indices - 1) && is_value_array && j < rhs_array_indices_args.size() &&
                        rhs_array_indices_args[j].m_left != nullptr) {
                    index2var[index_expr] = std::make_pair(
                        to_index_kind(rhs_array_indices_args[j].m_left), IndexType::ScalarIndex);
                    if (rhs_array_indices_args[j].m_step != nullptr) {
                        index2step[index_expr] = to_index_kind(rhs_array_indices_args[j].m_step);
                    }
                } else {
                    ASR::expr_t* bound_expr = vars_expr[i];
                    if (i >= offset_for_array_indices) {
                        bound_expr = vector_subscript_bound_source(vars_expr[i]);
                    }
                    index2var[index_expr] = std::make_pair(bound_expr,
                        i >= offset_for_array_indices ? IndexType::ArrayIndex : IndexType::ScalarIndex);
                }
                indices.push_back(al, index_expr);
            }
            var2indices[i] = indices;
        }

        size_t j = offset_for_array_indices;

        create_array_item_array_indexed_expr(
            target, target_address, is_target_array, 0,
            var_rank, loc, var2indices, j);
        create_array_item_array_indexed_expr(
            value, value_address, is_value_array, 1,
            var_rank, loc, var2indices, j);
        if( target_address != whole_target_address ) {
            // The components selected from the indexed element are scalars
            FixTypeVisitor fix_types(al);
            fix_types.current_scope = current_scope;
            fix_types.visit_expr(**whole_target_address);
        }
        if( value_address != whole_value_address ) {
            // The components selected from the indexed element are scalars
            FixTypeVisitor fix_types(al);
            fix_types.current_scope = current_scope;
            fix_types.visit_expr(**whole_value_address);
        }

        size_t vars_expr_size = vars_expr.size();
        for( size_t i = offset_for_array_indices; i < vars_expr_size; i++ ) {
            var2indices.erase(i);
        }
        vars_expr.n = offset_for_array_indices;

        size_t var_with_maxrank = 0;

        ASR::do_loop_head_t do_loop_head;
        do_loop_head.loc = loc;
        do_loop_head.m_v = var2indices[var_with_maxrank].p[0];
        size_t bound_dim = do_loop_depth + 1;
        if( index2var[do_loop_head.m_v].second == IndexType::ArrayIndex ) {
            bound_dim = 1;
        }
        int64_t array_indices_args_i = 0;
        if( n_array_indices_args > -1 && array_indices_args[array_indices_args_i].m_right != nullptr &&
                array_indices_args[array_indices_args_i].m_left != nullptr &&
                array_indices_args[array_indices_args_i].m_step != nullptr) {
            do_loop_head.m_start = to_index_kind(array_indices_args[array_indices_args_i].m_left);
            do_loop_head.m_end = to_index_kind(array_indices_args[array_indices_args_i].m_right);
            do_loop_head.m_increment = to_index_kind(array_indices_args[array_indices_args_i].m_step);
        } else {
            do_loop_head.m_start = PassUtils::get_bound(
                index2var[do_loop_head.m_v].first, bound_dim, "lbound", al, get_index_kind());
            do_loop_head.m_end = PassUtils::get_bound(
                index2var[do_loop_head.m_v].first, bound_dim, "ubound", al, get_index_kind());
            do_loop_head.m_increment = nullptr;
        }
        Vec<ASR::stmt_t*> parent_do_loop_body; parent_do_loop_body.reserve(al, 1);
        Vec<ASR::stmt_t*> do_loop_body; do_loop_body.reserve(al, 1);
        set_index_variables(var2indices, index2var, var_with_maxrank,
                            0, parent_do_loop_body, loc);
        do_loop_body.push_back(al, const_cast<ASR::stmt_t*>(&(x.base)));
        increment_index_variables(var2indices, var_with_maxrank, 0,
                                  do_loop_body, loc, &index2step);
        ASR::stmt_t* do_loop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc, nullptr,
            do_loop_head, do_loop_body.p, do_loop_body.size(), nullptr, 0));
        do_loop_depth += 1;
        array_indices_args_i += 1;
        parent_do_loop_body.push_back(al, do_loop);
        do_loop_body.from_pointer_n_copy(al, parent_do_loop_body.p, parent_do_loop_body.size());
        parent_do_loop_body.reserve(al, 1);

        for( int64_t i = 1; i < static_cast<int64_t>(var_rank); i++ ) {
            set_index_variables(var2indices, index2var, var_with_maxrank,
                                i, parent_do_loop_body, loc);
            increment_index_variables(var2indices, var_with_maxrank, i,
                                      do_loop_body, loc, &index2step);
            ASR::do_loop_head_t do_loop_head;
            do_loop_head.loc = loc;
            do_loop_head.m_v = var2indices[var_with_maxrank].p[i];
            bound_dim = do_loop_depth + 1;
            if( index2var[do_loop_head.m_v].second == IndexType::ArrayIndex ) {
                bound_dim = 1;
            }
            if( n_array_indices_args > -1 && array_indices_args[array_indices_args_i].m_right != nullptr &&
                    array_indices_args[array_indices_args_i].m_left != nullptr &&
                    array_indices_args[array_indices_args_i].m_step != nullptr) {
                do_loop_head.m_start = to_index_kind(array_indices_args[array_indices_args_i].m_left);
                do_loop_head.m_end = to_index_kind(array_indices_args[array_indices_args_i].m_right);
                do_loop_head.m_increment = to_index_kind(array_indices_args[array_indices_args_i].m_step);
            } else {
                do_loop_head.m_start = PassUtils::get_bound(
                    index2var[do_loop_head.m_v].first, bound_dim, "lbound", al, get_index_kind());
                do_loop_head.m_end = PassUtils::get_bound(
                    index2var[do_loop_head.m_v].first, bound_dim, "ubound", al, get_index_kind());
                do_loop_head.m_increment = nullptr;
            }
            ASR::stmt_t* do_loop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc, nullptr,
                do_loop_head, do_loop_body.p, do_loop_body.size(), nullptr, 0));
            do_loop_depth++;
            array_indices_args_i += 1;
            parent_do_loop_body.push_back(al, do_loop);
            do_loop_body.from_pointer_n_copy(al, parent_do_loop_body.p, parent_do_loop_body.size());
            parent_do_loop_body.reserve(al, 1);
        }

        for( size_t i = 0; i < do_loop_body.size(); i++ ) {
            pass_result.push_back(al, do_loop_body[i]);
        }
    }

    template <typename T>
    void generate_loop(const T& x, Vec<ASR::expr_t**>& vars,
                       Vec<ASR::expr_t**>& fix_types_args,
                       const Location& loc,
                       const std::vector<ASR::expr_t*>* scalar_targets = nullptr,
                       const std::set<ASR::expr_t*>* conforming_operands = nullptr,
                       bool check_section_ends = false,
                       ASR::stmt_t* next_stmt = nullptr,
                       char* outer_loop_name = nullptr,
                       bool rank_one_in_element_order = false) {
        Vec<size_t> var_ranks;
        Vec<ASR::expr_t*> vars_expr;
        var_ranks.reserve(al, vars.size()); vars_expr.reserve(al, vars.size());
        for( size_t i = 0; i < vars.size(); i++ ) {
            ASR::expr_t* expr = *vars[i];
            ASR::ttype_t* type = ASRUtils::expr_type(expr);
            var_ranks.push_back(al, ASRUtils::extract_n_dims_from_ttype(type));
            vars_expr.push_back(al, expr);
        }

        std::unordered_map<size_t, Vec<ASR::expr_t*>> var2indices;
        ASR::ttype_t* index_type = get_index_type(loc);
        for( size_t i = 0; i < vars.size(); i++ ) {
            Vec<ASR::expr_t*> indices;
            indices.reserve(al, var_ranks[i]);
            for( size_t j = 0; j < var_ranks[i]; j++ ) {
                std::string index_var_name = current_scope->get_unique_name(
                    "__libasr_index_" + std::to_string(j) + "_");
                ASR::symbol_t* index = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
                    al, loc, current_scope, s2c(al, index_var_name), nullptr, 0, ASR::intentType::Local,
                    nullptr, nullptr, ASR::storage_typeType::Default, index_type, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false));
                current_scope->add_symbol(index_var_name, index);
                ASR::expr_t* index_expr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, index));
                indices.push_back(al, index_expr);
            }
            var2indices[i] = indices;
        }

        size_t var_with_maxrank = 0;
        for( size_t i = 0; i < var_ranks.size(); i++ ) {
            if( var_ranks[i] > var_ranks[var_with_maxrank] ) {
                var_with_maxrank = i;
            }
        }
        // The loops run over the bounds of the operand with the maximum
        // rank, so its elements are always in bounds. The index of every
        // other operand starts at its lower bound and advances with the
        // loops, so its elements are in bounds if its shape is known to
        // conform with that operand.
        auto is_conforming = [&](size_t i) {
            return conforming_operands != nullptr &&
                var_ranks[i] == var_ranks[var_with_maxrank] &&
                conforming_operands->count(vars_expr[i]) > 0 &&
                conforming_operands->count(vars_expr[var_with_maxrank]) > 0;
        };
        std::vector<bool> in_bounds(vars.size(), false);
        for( size_t i = 0; i < vars.size(); i++ ) {
            ASR::expr_t* var = *vars[i];
            in_bounds[i] = (ASR::is_a<ASR::Var_t>(*var) ||
                    ASR::is_a<ASR::StructInstanceMember_t>(*var) ||
                    ASR::is_a<ASR::ArrayConstant_t>(*var)) &&
                (i == var_with_maxrank || is_conforming(i));
        }

        // The index of a section, which runs over the elements of its base
        // array the section selects, advances by the stride of the section.
        std::unordered_map<ASR::expr_t*, ASR::expr_t*> index2step;
        for( size_t i = 0; i < vars.size(); i++ ) {
            if (var_ranks[i] == 0) continue;
            if (ASRUtils::is_vector_subscripted_selection(vars_expr[i])) {
                for( size_t j = 0; j < var_ranks[i]; j++ ) {
                    ASR::expr_t *start = nullptr, *end = nullptr, *step = nullptr;
                    get_loop_bounds(vars_expr[i], j, start, end, step);
                    if (step != nullptr) {
                        index2step[var2indices[i][j]] = step;
                    }
                }
                *vars[i] = index_vector_subscripted_selection(
                    vars_expr[i], var2indices[i], loc);
                continue;
            }
            if (ASR::is_a<ASR::ArraySection_t>(*vars_expr[i])) {
                for( size_t j = 0; j < var_ranks[i]; j++ ) {
                    ASR::expr_t *start = nullptr, *end = nullptr, *step = nullptr;
                    get_loop_bounds(vars_expr[i], j, start, end, step);
                    if (step != nullptr) {
                        index2step[var2indices[i][j]] = step;
                    }
                }
                ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(
                    vars_expr[i]);
                // The loops run over the triplets of the section only if it
                // drives them. With `check_section_ends`, the index of a
                // section that conforms with that operand runs over its
                // triplets too, and both ends of each triplet are checked
                // before the loops.
                bool section_in_bounds = (i == var_with_maxrank ||
                        (check_section_ends && is_conforming(i))) &&
                    is_section_traversal_in_bounds(section, loc, check_section_ends);
                *vars[i] = index_section_through_base(section, var2indices[i], loc,
                    section_in_bounds);
                continue;
            }
            Vec<ASR::array_index_t> indices;
            indices.reserve(al, var_ranks[i]);
            for( size_t j = 0; j < var_ranks[i]; j++ ) {
                ASR::array_index_t array_index;
                array_index.loc = loc;
                array_index.m_left = nullptr;
                array_index.m_right = get_singleton_safe_index(*vars[i],
                    var2indices[i][j], j + 1, loc, scalar_targets);
                array_index.m_step = nullptr;
                if( array_index.m_right != var2indices[i][j] ) {
                    in_bounds[i] = false;
                }
                indices.push_back(al, array_index);
            }
            ASR::ttype_t* var_i_type = ASRUtils::extract_type(
                ASRUtils::expr_type(*vars[i]));
            *vars[i] = contiguous_array_item(ASRUtils::EXPR(
                ASRUtils::make_ArrayItem_t_util(al, loc, *vars[i], indices.p,
                indices.size(), var_i_type, ASR::arraystorageType::ColMajor, nullptr,
                in_bounds[i])), loc);
        }

        ASRUtils::RemoveArrayProcessingNodeVisitor array_broadcast_visitor(al);
        for( size_t i = 0; i < fix_types_args.size(); i++ ) {
            array_broadcast_visitor.current_expr = fix_types_args[i];
            array_broadcast_visitor.call_replacer();
        }

        CleanupDegenerateArraySection cleanup(al);
        for( size_t i = 0; i < fix_types_args.size(); i++ ) {
            cleanup.current_expr = fix_types_args[i];
            cleanup.replace_expr(*fix_types_args[i]);
        }

        FixTypeVisitor fix_types(al);
        fix_types.current_scope = current_scope;
        for( size_t i = 0; i < fix_types_args.size(); i++ ) {
            fix_types.visit_expr(*(*fix_types_args[i]));
        }

        ASR::do_loop_head_t do_loop_head;
        do_loop_head.loc = loc;
        do_loop_head.m_v = var2indices[var_with_maxrank].p[0];
        get_loop_bounds(vars_expr[var_with_maxrank], 0, do_loop_head.m_start,
            do_loop_head.m_end, do_loop_head.m_increment);
        Vec<ASR::stmt_t*> parent_do_loop_body; parent_do_loop_body.reserve(al, 1);
        Vec<ASR::stmt_t*> do_loop_body; do_loop_body.reserve(al, 1);
        // With `rank_one_in_element_order`, an operand of rank one has one
        // element for each element of the operand with the maximum rank, in
        // array element order, instead of one for each index of its first
        // dimension: its index starts once, before all loops.
        Vec<ASR::stmt_t*> before_loops; before_loops.reserve(al, 1);
        set_index_variables(var2indices, vars_expr, var_with_maxrank, 0,
            rank_one_in_element_order ? before_loops : parent_do_loop_body, loc);
        do_loop_body.push_back(al, const_cast<ASR::stmt_t*>(&(x.base)));
        if( next_stmt != nullptr ) {
            do_loop_body.push_back(al, next_stmt);
        }
        increment_index_variables(var2indices, var_with_maxrank, 0,
                                  do_loop_body, loc, &index2step);
        size_t max_rank = var_ranks[var_with_maxrank];
        ASR::stmt_t* do_loop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc,
            max_rank == 1 ? outer_loop_name : nullptr,
            do_loop_head, do_loop_body.p, do_loop_body.size(), nullptr, 0));
        parent_do_loop_body.push_back(al, do_loop);
        do_loop_body.from_pointer_n_copy(al, parent_do_loop_body.p, parent_do_loop_body.size());
        parent_do_loop_body.reserve(al, 1);

        for( int64_t i = 1; i < static_cast<int64_t>(max_rank); i++ ) {
            set_index_variables(var2indices, vars_expr, var_with_maxrank,
                                i, parent_do_loop_body, loc);
            increment_index_variables(var2indices, var_with_maxrank, i,
                                      do_loop_body, loc, &index2step);
            ASR::do_loop_head_t do_loop_head;
            do_loop_head.loc = loc;
            do_loop_head.m_v = var2indices[var_with_maxrank].p[i];
            get_loop_bounds(vars_expr[var_with_maxrank], i, do_loop_head.m_start,
                do_loop_head.m_end, do_loop_head.m_increment);
            ASR::stmt_t* do_loop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc,
                i == static_cast<int64_t>(max_rank) - 1 ? outer_loop_name : nullptr,
                do_loop_head, do_loop_body.p, do_loop_body.size(), nullptr, 0));
            parent_do_loop_body.push_back(al, do_loop);
            do_loop_body.from_pointer_n_copy(al, parent_do_loop_body.p, parent_do_loop_body.size());
            parent_do_loop_body.reserve(al, 1);
        }

        for( size_t i = 0; i < before_loops.size(); i++ ) {
            pass_result.push_back(al, before_loops[i]);
        }
        for( size_t i = 0; i < do_loop_body.size(); i++ ) {
            pass_result.push_back(al, do_loop_body[i]);
        }
    }

    ASR::expr_t* compute_indexed_dim_size(const ASR::array_index_t& idx,
            const Location& loc, ASRUtils::ASRBuilder& builder,
            ASR::ttype_t* idx_type) {
        if (idx.m_left == nullptr && idx.m_step == nullptr &&
                idx.m_right != nullptr &&
                ASRUtils::is_array(ASRUtils::expr_type(idx.m_right))) {
            ASRUtils::ExprStmtDuplicator d(al);
            ASR::expr_t* dim_one = builder.i_t(1, idx_type);
            return ASRUtils::EXPR(ASR::make_ArraySize_t(al, loc,
                d.duplicate_expr(idx.m_right), dim_one, idx_type, nullptr));
        }
        if (idx.m_left != nullptr && idx.m_right != nullptr) {
            ASRUtils::ExprStmtDuplicator d(al);
            int idx_kind = ASRUtils::extract_kind_from_ttype_t(idx_type);
            auto to_idx_type = [&](ASR::expr_t* e) -> ASR::expr_t* {
                if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(e)) != idx_kind) {
                    return builder.i2i_t(e, idx_type);
                }
                return e;
            };
            ASR::expr_t* lo = to_idx_type(d.duplicate_expr(idx.m_left));
            ASR::expr_t* hi = to_idx_type(d.duplicate_expr(idx.m_right));
            ASR::expr_t* step = idx.m_step
                ? to_idx_type(d.duplicate_expr(idx.m_step))
                : builder.i_t(1, idx_type);
            ASR::expr_t* num = builder.Div(
                builder.Add(builder.Sub(hi, lo), step), step);
            ASR::expr_t* zero = builder.i_t(0, idx_type);
            return ASRUtils::EXPR(ASR::make_IfExp_t(al, loc,
                builder.Gt(num, zero), d.duplicate_expr(num),
                builder.i_t(0, idx_type), idx_type, nullptr));
        }
        return nullptr;
    }

    void emit_bounds_check_for_indexed_value(ASR::expr_t* target,
            ASR::expr_t* value, const Location& loc, bool move_allocation) {
        ASR::ttype_t* target_type = ASRUtils::expr_type(target);
        bool is_allocatable_target = ASRUtils::is_allocatable(target_type);
        bool is_assumed_size = ASRUtils::is_assumed_size_array(target_type);

        ASR::array_index_t* args = nullptr;
        size_t n_args = 0;
        if (ASR::is_a<ASR::ArrayItem_t>(*value)) {
            ASR::ArrayItem_t* ai = ASR::down_cast<ASR::ArrayItem_t>(value);
            args = ai->m_args; n_args = ai->n_args;
        } else if (ASR::is_a<ASR::ArraySection_t>(*value)) {
            ASR::ArraySection_t* as = ASR::down_cast<ASR::ArraySection_t>(value);
            args = as->m_args; n_args = as->n_args;
        }

        ASR::dimension_t* target_dims = nullptr;
        size_t target_rank = ASRUtils::extract_dimensions_from_ttype(
            target_type, target_dims);
        ASR::ttype_t* int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        ASRUtils::ASRBuilder builder(al, loc);
        ASRUtils::ExprStmtDuplicator duplicator(al);

        Vec<ASR::expr_t*> rhs_extents;
        rhs_extents.reserve(al, target_rank);
        bool all_rhs_extents_computed = (args != nullptr);
        if (all_rhs_extents_computed) {
            for (size_t i = 0; i < n_args; i++) {
                const ASR::array_index_t& idx = args[i];
                bool is_scalar_index = (idx.m_left == nullptr &&
                    idx.m_step == nullptr && idx.m_right != nullptr &&
                    !ASRUtils::is_array(ASRUtils::expr_type(idx.m_right)));
                if (is_scalar_index) continue;
                ASR::expr_t* dim_size = compute_indexed_dim_size(
                    idx, loc, builder, int32_type);
                if (dim_size == nullptr) {
                    all_rhs_extents_computed = false;
                    break;
                }
                rhs_extents.push_back(al, dim_size);
            }
            if (rhs_extents.size() != target_rank) {
                all_rhs_extents_computed = false;
            }
        }

        Vec<ASR::array_extent_check_t> checks;
        checks.reserve(al, target_rank);
        if (all_rhs_extents_computed) {
            for (size_t dim = 0; dim < target_rank; dim++) {
                if (is_assumed_size && dim == target_rank - 1) {
                    continue;
                }
                int64_t left_length = 0, right_length = 0;
                if (target_dims[dim].m_length != nullptr &&
                        ASRUtils::extract_value(target_dims[dim].m_length, left_length) &&
                        ASRUtils::extract_value(rhs_extents[dim], right_length) &&
                        left_length == right_length) {
                    continue;
                }
                ASR::expr_t* left_extent = ASRUtils::EXPR(ASR::make_ArraySize_t(
                    al, target->base.loc, duplicator.duplicate_expr(target),
                    builder.i32(dim + 1), int32_type, nullptr));
                ASR::array_extent_check_t check;
                check.loc = target->base.loc;
                check.m_left = 0;
                check.m_right = 1;
                check.m_dim = dim + 1;
                check.m_left_extent = left_extent;
                check.m_right_extent = rhs_extents[dim];
                checks.push_back(al, check);
            }
        }

        if (!is_allocatable_target && checks.size() == 0) {
            return;
        }

        ASR::expr_t* result = duplicator.duplicate_expr(target);
        result->base.loc = value->base.loc;
        Vec<ASR::expr_t*> components;
        components.reserve(al, 1);
        components.push_back(al, result);
        pass_result.push_back(al, ASRUtils::STMT(ASR::make_DebugCheckArrayBounds_t(
            al, loc, duplicator.duplicate_expr(target),
            components.p, components.size(), checks.p, checks.size(),
            move_allocation, false)));
    }

    bool insert_realloc_for_indexed_value(ASR::expr_t* target,
            ASR::expr_t* value, const Location& loc) {
        ASR::array_index_t* args = nullptr;
        size_t n_args = 0;
        if (ASR::is_a<ASR::ArrayItem_t>(*value)) {
            ASR::ArrayItem_t* ai = ASR::down_cast<ASR::ArrayItem_t>(value);
            args = ai->m_args; n_args = ai->n_args;
        } else if (ASR::is_a<ASR::ArraySection_t>(*value)) {
            ASR::ArraySection_t* as = ASR::down_cast<ASR::ArraySection_t>(value);
            args = as->m_args; n_args = as->n_args;
        } else {
            return false;
        }
        ASRUtils::ASRBuilder builder(al, loc);
        ASR::ttype_t* idx_type = get_index_type(loc);
        Vec<ASR::dimension_t> realloc_dims;
        realloc_dims.reserve(al, n_args);
        for (size_t i = 0; i < n_args; i++) {
            const ASR::array_index_t& idx = args[i];
            bool is_scalar_index = (idx.m_left == nullptr &&
                idx.m_step == nullptr && idx.m_right != nullptr &&
                !ASRUtils::is_array(ASRUtils::expr_type(idx.m_right)));
            if (is_scalar_index) continue;
            ASR::expr_t* dim_size = compute_indexed_dim_size(idx, loc,
                builder, idx_type);
            if (dim_size == nullptr) return false;
            ASR::dimension_t d;
            d.loc = loc;
            d.m_start = builder.i_t(1, idx_type);
            d.m_length = dim_size;
            realloc_dims.push_back(al, d);
        }
        size_t target_rank = ASRUtils::extract_n_dims_from_ttype(
            ASRUtils::expr_type(target));
        if (realloc_dims.size() != target_rank) return false;

        ASR::expr_t* realloc_str_len = nullptr;
        ASR::ttype_t* target_type = ASRUtils::expr_type(target);
        if (ASRUtils::is_character(*target_type)) {
            ASR::String_t* target_str = ASR::down_cast<ASR::String_t>(
                ASRUtils::extract_type(target_type));
            ASRUtils::ExprStmtDuplicator d(al);
            if (target_str->m_len_kind != ASR::string_length_kindType::DeferredLength) {
                int64_t target_len {};
                if (target_str->m_len == nullptr) {
                    // An assumed-length target retains its runtime element length.
                    realloc_str_len = ASRUtils::EXPR(ASR::make_StringLen_t(
                        al, loc, d.duplicate_expr(target), int32, nullptr));
                } else if (ASRUtils::is_value_constant(target_str->m_len, target_len)) {
                    realloc_str_len = builder.i32(target_len);
                } else {
                    realloc_str_len = d.duplicate_expr(target_str->m_len);
                }
            } else {
                ASR::expr_t* len_value = nullptr;
                int64_t len {};
                ASR::String_t* val_str = ASR::down_cast<ASR::String_t>(
                    ASRUtils::extract_type(ASRUtils::expr_type(value)));
                if (val_str->m_len != nullptr &&
                        ASRUtils::is_value_constant(val_str->m_len, len)) {
                    len_value = builder.i32(len);
                }
                ASR::expr_t* len_src = nullptr;
                if (ASR::is_a<ASR::ArrayItem_t>(*value)) {
                    len_src = ASR::down_cast<ASR::ArrayItem_t>(value)->m_v;
                } else if (ASR::is_a<ASR::ArraySection_t>(*value)) {
                    len_src = ASR::down_cast<ASR::ArraySection_t>(value)->m_v;
                }
                if (len_src == nullptr) {
                    return false;
                }
                realloc_str_len = ASRUtils::EXPR(ASR::make_StringLen_t(
                    al, loc, d.duplicate_expr(len_src), int32, len_value));
            }
        }

        ASRUtils::ExprStmtDuplicator target_duplicator(al);
        ASR::alloc_arg_t aa;
        aa.loc = loc;
        aa.m_a = target_duplicator.duplicate_expr(target);
        aa.m_dims = realloc_dims.p;
        aa.n_dims = realloc_dims.size();
        aa.m_len_expr = realloc_str_len;
        aa.m_type = nullptr;
        aa.m_sym_subclass = nullptr;
        aa.m_codims = nullptr;
        aa.n_codims = 0;
        reallocate_target(aa, target, value, loc);
        return true;
    }

    // Whether the target is a temporary of intrinsic type that
    // array_struct_temporary allocated with the shape of the value. A new
    // target that the assignment reallocates may not be allocated yet.
    static bool is_allocated_with_shape_of_value(const ASR::Assignment_t& x) {
        return x.m_new_target && !x.m_realloc_lhs &&
            ASRUtils::ElementwiseReduction::has_elementwise_element_type(x.m_target);
    }

    void insert_realloc_for_target(ASR::expr_t* target, ASR::expr_t* value, Vec<ASR::expr_t**>& vars, bool per_assign_realloc = false) {
        ASR::ttype_t* target_type = ASRUtils::expr_type(target);
        ASR::expr_t* underlying_target = ASRUtils::get_past_array_physical_cast(target);
        ASR::ttype_t* underlying_target_type = ASRUtils::expr_type(underlying_target);
        ASR::expr_t* underlying_value = ASRUtils::get_past_array_physical_cast(value);
        bool array_copy = ASR::is_a<ASR::Var_t>(*underlying_value) && ASR::is_a<ASR::Var_t>(*underlying_target);
        if (!realloc_lhs && !per_assign_realloc) {
            return;
        }
        bool is_bitcast = ASR::is_a<ASR::BitCast_t>(*underlying_value);
        if( (!ASRUtils::is_allocatable(underlying_target_type) || vars.size() == 1) &&
            !(array_copy && ASRUtils::is_allocatable(underlying_target_type)) &&
            !(is_bitcast && ASRUtils::is_allocatable(underlying_target_type)) ) {
            return ;
        }

        ASRUtils::ExprStmtDuplicator d(al);
        ASR::expr_t* size_expr = ASRUtils::get_expr_size_expr(value);
        if (size_expr == nullptr) {
            return;
        }
        ASR::expr_t* realloc_var = d.duplicate_expr(size_expr);

        Location loc; loc.first = 1, loc.last = 1;
        ASRUtils::ASRBuilder builder(al, loc);
        ASR::ttype_t* idx_type = get_index_type(loc);
        int idx_kind = get_index_kind();
        // When assigning back from function result, the LHS
        // allocatable variable must have lower bounds reset to 1, 
        // It should not inherit the bounds set within the function from target. 
        // Note: Instead of string matching, a more robust approach can be using 
        // m_move_allocation flags, but it requires parsing entire ASR to 
        // extract those flags, which might increase time for this rare edge case.
        // So, using string matching patterns for now.
        bool from_function_result = false;
        if (ASR::is_a<ASR::Var_t>(*value)) {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(value)->m_v);
            if (ASR::is_a<ASR::Variable_t>(*sym)) {
                // Temporary allocatable array for return type 
                // Created inside pass: subroutine_from_function
                std::string src_name = std::string(ASR::down_cast<ASR::Variable_t>(sym)->m_name);
                from_function_result = src_name.find("__libasr_created__function_call_") == 0;
            }
        }
        // F2018 10.2.1.3 allocates the variable with LBOUND(expr), which is
        // the operand's lower bound only for a whole array (F2018 16.9.109).
        // Any other array expression has lower bounds of 1.
        bool value_is_whole_array = ASR::is_a<ASR::Var_t>(*underlying_value) ||
            (ASR::is_a<ASR::StructInstanceMember_t>(*underlying_value) &&
             !ASRUtils::is_array(ASRUtils::expr_type(
                ASR::down_cast<ASR::StructInstanceMember_t>(underlying_value)->m_v)));
        Vec<ASR::dimension_t> realloc_dims;
        size_t target_rank = ASRUtils::extract_n_dims_from_ttype(target_type);
        realloc_dims.reserve(al, target_rank);
        for( size_t i = 0; i < target_rank; i++ ) {
            ASR::dimension_t realloc_dim;
            realloc_dim.loc = loc;
            if (from_function_result || !value_is_whole_array) {
                // Reset lower bound to 1, for function return assignment
                // and for array expressions
                realloc_dim.m_start = make_ConstantWithKind(make_IntegerConstant_t, make_Integer_t, 1, idx_kind, loc);
            } else {
                // For other cases (For example, variable copy a = b) preserve source lbounds
                realloc_dim.m_start = PassUtils::get_bound(realloc_var, i + 1, "lbound", al, idx_kind);
            }
            ASR::expr_t* dim_expr = make_ConstantWithKind(make_IntegerConstant_t, make_Integer_t, i + 1, idx_kind, loc);
            realloc_dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
                al, loc, realloc_var, dim_expr, idx_type, nullptr));
            realloc_dims.push_back(al, realloc_dim);
        }
        ASR::expr_t* realloc_str_len {};
        if(ASRUtils::is_character(*ASRUtils::expr_type(value))){
            bool use_target_len = false;
            if (ASRUtils::is_character(*target_type)) {
                ASR::String_t* target_str = ASR::down_cast<ASR::String_t>(
                    ASRUtils::extract_type(target_type));
                if (target_str->m_len_kind != ASR::string_length_kindType::DeferredLength) {
                    int64_t target_len {};
                    if (target_str->m_len == nullptr) {
                        // An assumed-length target retains its runtime element length.
                        realloc_str_len = ASRUtils::EXPR(ASR::make_StringLen_t(
                            al, loc, d.duplicate_expr(underlying_target), int32, nullptr));
                    } else if (ASRUtils::is_value_constant(target_str->m_len, target_len)) {
                        realloc_str_len = builder.i32(target_len);
                    } else {
                        ASRUtils::ExprStmtDuplicator d2(al);
                        realloc_str_len = d2.duplicate_expr(target_str->m_len);
                    }
                    use_target_len = true;
                }
            }
            if (!use_target_len) {
                ASR::String_t* value_str = ASRUtils::get_string_type(
                    ASRUtils::expr_type(value));
                if (value_str->m_len != nullptr) {
                    realloc_str_len = d.duplicate_expr(value_str->m_len);
                } else if (ASR::is_a<ASR::IntrinsicElementalFunction_t>(*value) &&
                    ASR::down_cast<ASR::IntrinsicElementalFunction_t>(value)->m_intrinsic_id ==
                        static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::StringConcat)) {
                    realloc_str_len = ASRUtils::StringConcat::get_safe_string_len(
                        al, loc, value, ASRUtils::expr_type(value), builder);
                } else {
                    ASR::expr_t* len_value{}; // Compile-Time Length
                    int64_t len {};
                    if(ASRUtils::is_value_constant(ASR::down_cast<ASR::String_t>(
                        ASRUtils::extract_type(ASRUtils::expr_type(realloc_var)))->m_len), len) {
                        len_value = builder.i32(len);
                    }
                    realloc_str_len = ASRUtils::EXPR(ASR::make_StringLen_t(
                        al, loc, realloc_var, int32, len_value));
                }
            }
        }

        ASR::alloc_arg_t alloc_arg;
        alloc_arg.loc = loc;
        alloc_arg.m_a = underlying_target;
        alloc_arg.m_dims = realloc_dims.p;
        alloc_arg.n_dims = realloc_dims.size();
        alloc_arg.m_len_expr = realloc_str_len;
        alloc_arg.m_type = nullptr;
        alloc_arg.m_sym_subclass = nullptr;
        alloc_arg.m_codims = nullptr;
        alloc_arg.n_codims = 0;
        reallocate_target(alloc_arg, underlying_target, value, loc);
    }

    // F2018 10.2.1.3: assigning a scalar character expression to an allocated
    // deferred-length allocatable character array preserves the array's bounds
    // while reallocating it if its character length differs from the RHS.
    // Returns a temporary scalar string to deallocate after the loop, or
    // nullptr when no temporary was needed.
    ASR::expr_t* insert_realloc_for_scalar_char_target(
            ASR::Assignment_t& xx, const Location& loc) {
        if (xx.m_overloaded != nullptr || xx.m_move_allocation) {
            return nullptr;
        }
        if (!ASRUtils::is_array(ASRUtils::expr_type(xx.m_target))) {
            return nullptr;
        }
        ASR::expr_t* scalar_value = ASRUtils::get_past_array_broadcast(xx.m_value);
        if (ASRUtils::is_array(ASRUtils::expr_type(scalar_value)) ||
                !ASRUtils::is_character(*ASRUtils::expr_type(scalar_value))) {
            return nullptr;
        }
        ASR::expr_t* underlying_target =
            ASRUtils::get_past_array_physical_cast(xx.m_target);
        if (!ASR::is_a<ASR::Var_t>(*underlying_target) &&
                !ASR::is_a<ASR::StructInstanceMember_t>(*underlying_target)) {
            return nullptr;
        }
        ASR::ttype_t* underlying_target_type = ASRUtils::expr_type(underlying_target);
        if (!ASRUtils::is_allocatable(underlying_target_type) ||
                !ASRUtils::is_array(underlying_target_type) ||
                !ASRUtils::is_character(*underlying_target_type)) {
            return nullptr;
        }
        ASR::String_t* target_str = ASR::down_cast<ASR::String_t>(
            ASRUtils::extract_type(underlying_target_type));
        if (target_str->m_len_kind != ASR::string_length_kindType::DeferredLength) {
            return nullptr;
        }
        bool per_assign_realloc = xx.m_realloc_lhs ||
            should_auto_realloc_component_assignment(underlying_target);
        if (!realloc_lhs && !per_assign_realloc) {
            return nullptr;
        }
        size_t target_rank = ASRUtils::extract_n_dims_from_ttype(underlying_target_type);
        if (target_rank == 0) {
            return nullptr;
        }

        ASRUtils::ExprStmtDuplicator d(al);
        ASRUtils::ASRBuilder builder(al, loc);
        ASR::expr_t* temp_str = nullptr;
        ASR::expr_t* realloc_str_len = nullptr;
        if (ASR::is_a<ASR::StringConstant_t>(*scalar_value)) {
            ASR::String_t* value_str = ASRUtils::get_string_type(
                ASRUtils::expr_type(scalar_value));
            if (value_str->m_len != nullptr) {
                realloc_str_len = d.duplicate_expr(value_str->m_len);
            } else {
                realloc_str_len = ASRUtils::EXPR(ASR::make_StringLen_t(
                    al, loc, d.duplicate_expr(scalar_value), int32, nullptr));
            }
        } else {
            // Evaluate non-constant scalar RHS into a temporary before
            // reallocating the target, so expressions aliasing the target
            // (e.g. `p = p(1)(1:3)` or `p = trim(p(1))`) or having side
            // effects are evaluated once against the pre-reallocation value.
            ASR::ttype_t* tmp_str_type = builder.allocatable(builder.String(
                nullptr, ASR::string_length_kindType::DeferredLength,
                ASR::string_physical_typeType::DescriptorString,
                target_str->m_kind));
            temp_str = builder.Variable(current_scope,
                current_scope->get_unique_name("__libasr_scalar_str_rhs_"),
                tmp_str_type, ASR::intentType::Local);
            pass_result.push_back(al, ASRUtils::STMT(
                ASRUtils::make_Assignment_t_util(
                    al, loc, temp_str, scalar_value, nullptr, true, false)));
            xx.m_value = d.duplicate_expr(temp_str);
            realloc_str_len = ASRUtils::EXPR(ASR::make_StringLen_t(
                al, loc, d.duplicate_expr(temp_str), int32, nullptr));
        }

        ASR::ttype_t* idx_type = get_index_type(loc);
        int idx_kind = get_index_kind();
        Vec<ASR::dimension_t> realloc_dims;
        realloc_dims.reserve(al, target_rank);
        for (size_t i = 0; i < target_rank; i++) {
            ASR::dimension_t realloc_dim;
            realloc_dim.loc = loc;
            realloc_dim.m_start = PassUtils::get_bound(
                d.duplicate_expr(underlying_target), i + 1, "lbound", al, idx_kind);
            ASR::expr_t* dim_expr = make_ConstantWithKind(
                make_IntegerConstant_t, make_Integer_t, i + 1, idx_kind, loc);
            realloc_dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
                al, loc, d.duplicate_expr(underlying_target), dim_expr, idx_type, nullptr));
            realloc_dims.push_back(al, realloc_dim);
        }

        ASR::alloc_arg_t alloc_arg;
        alloc_arg.loc = loc;
        alloc_arg.m_a = d.duplicate_expr(underlying_target);
        alloc_arg.m_dims = realloc_dims.p;
        alloc_arg.n_dims = realloc_dims.size();
        alloc_arg.m_len_expr = realloc_str_len;
        alloc_arg.m_type = nullptr;
        alloc_arg.m_sym_subclass = nullptr;
        alloc_arg.m_codims = nullptr;
        alloc_arg.n_codims = 0;
        reallocate_target(alloc_arg, underlying_target, xx.m_value, loc);
        return temp_str;
    }

    // Reallocates the target of `alloc_arg` for the assignment of `value`.
    // A polymorphic target takes the dynamic type of the value: a value
    // that is not polymorphic gives it statically, and a polymorphic one
    // gives it at run time, as the MOLD= of an ALLOCATE of the target.
    void reallocate_target(ASR::alloc_arg_t& alloc_arg, ASR::expr_t* target,
            ASR::expr_t* value, const Location& loc) {
        ASR::expr_t* mold = get_polymorphic_mold(target, value);
        set_dynamic_type_of_polymorphic_target(alloc_arg, target, value, mold);
        deallocate_polymorphic_target_of_other_shape_or_type(alloc_arg, mold,
            loc);
        Vec<ASR::alloc_arg_t> alloc_args;
        alloc_args.reserve(al, 1);
        alloc_args.push_back(al, alloc_arg);
        if (mold == nullptr) {
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_ReAlloc_t(
                al, loc, alloc_args.p, alloc_args.size(),
                make_shape_differs(alloc_arg, loc))));
            return;
        }
        ASRUtils::ASRBuilder b(al, loc);
        ASR::stmt_t* allocate = ASRUtils::STMT(ASR::make_Allocate_t(al, loc,
            alloc_args.p, alloc_args.size(), nullptr, nullptr, mold));
        pass_result.push_back(al, b.If(b.Not(make_allocated(alloc_arg.m_a,
            loc)), {allocate}, {}));
    }

    ASR::expr_t* make_shape_differs(const ASR::alloc_arg_t& alloc_arg,
            const Location& loc) {
        return PassUtils::make_shape_differs(al, loc, alloc_arg,
            get_index_type(loc));
    }

    // The variable whose dynamic type a polymorphic array `value` has, for
    // a polymorphic `target`, or nullptr when the value is not polymorphic
    // or that variable is not known.
    ASR::expr_t* get_polymorphic_mold(ASR::expr_t* target, ASR::expr_t* value) {
        if (!ASRUtils::is_class_type(ASRUtils::extract_type(
                    ASRUtils::expr_type(target)))) {
            return nullptr;
        }
        return PassUtils::get_polymorphic_array_mold(al, value);
    }

    ASR::expr_t* make_allocated(ASR::expr_t* target, const Location& loc) {
        Vec<ASR::expr_t*> allocated_args;
        allocated_args.reserve(al, 1);
        allocated_args.push_back(al, target);
        return ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(al, loc,
            static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
            allocated_args.p, allocated_args.size(), 0,
            ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
    }

    // F2018 10.2.1.3: an allocatable polymorphic variable that is
    // (re)allocated by an intrinsic assignment takes the dynamic type of
    // the expression. When the expression is not polymorphic, that type is
    // its declared type (an intrinsic type only for an unlimited
    // polymorphic variable), so allocate the target with it. Otherwise it
    // is the dynamic type of `mold`, and the declared type of the mold
    // marks the allocation as one with MOLD=.
    void set_dynamic_type_of_polymorphic_target(ASR::alloc_arg_t& alloc_arg,
            ASR::expr_t* target, ASR::expr_t* value, ASR::expr_t* mold) {
        if (mold != nullptr) {
            alloc_arg.m_type = ASRUtils::duplicate_type(al,
                ASRUtils::extract_type(ASRUtils::expr_type(mold)));
            return;
        }
        ASR::ttype_t* target_el_type = ASRUtils::extract_type(
            ASRUtils::expr_type(target));
        ASR::ttype_t* value_el_type = ASRUtils::extract_type(
            ASRUtils::expr_type(value));
        if (!ASRUtils::is_class_type(target_el_type) ||
                ASRUtils::is_class_type(value_el_type)) {
            return;
        }
        if (!ASR::is_a<ASR::StructType_t>(*value_el_type)) {
            if (ASRUtils::is_unlimited_polymorphic_type(target_el_type)) {
                alloc_arg.m_type = ASRUtils::duplicate_type(al, value_el_type);
            }
            return;
        }
        ASR::symbol_t* value_struct_sym =
            ASRUtils::get_struct_sym_from_struct_expr(value);
        if (value_struct_sym == nullptr) {
            return;
        }
        alloc_arg.m_type = ASRUtils::make_StructType_t_util(al,
            alloc_arg.loc, value_struct_sym, true);
        alloc_arg.m_sym_subclass = value_struct_sym;
    }

    // F2018 10.2.1.3: an allocated polymorphic variable whose shape or
    // dynamic type differs from the expression's is deallocated before the
    // ReAlloc of `alloc_arg`, which then allocates it with the dynamic type
    // set by set_dynamic_type_of_polymorphic_target, or the ALLOCATE with
    // `mold`, which then allocates it with the dynamic type of the mold.
    // The ReAlloc itself only compares the shape. The value is read after
    // the deallocation: a function result is already in a temporary here,
    // and a value that can refer to the variable is evaluated into one by
    // array_struct_temporary.
    void deallocate_polymorphic_target_of_other_shape_or_type(
            const ASR::alloc_arg_t& alloc_arg, ASR::expr_t* mold,
            const Location& loc) {
        if (alloc_arg.m_type == nullptr) {
            return;
        }
        ASR::expr_t* target = alloc_arg.m_a;
        ASRUtils::ASRBuilder b(al, loc);
        ASRUtils::ExprStmtDuplicator d(al);
        ASR::ttype_t* logical_type = ASRUtils::TYPE(
            ASR::make_Logical_t(al, loc, 4));
        auto make_deallocate = [&]() {
            Vec<ASR::expr_t*> vars;
            vars.reserve(al, 1);
            vars.push_back(al, target);
            return ASRUtils::STMT(ASR::make_ImplicitDeallocate_t(
                al, loc, vars.p, vars.size()));
        };
        ASR::expr_t* shape_differs = alloc_arg.n_dims > 0
            ? make_shape_differs(alloc_arg, loc) : nullptr;
        // The guard naming the type of the expression keeps a variable of
        // that type. A character expression has no guard, as its length is
        // part of its dynamic type but not of a guard. A variable of the
        // dynamic type of a mold is kept as well.
        ASR::type_stmt_t* same_type_guard = nullptr;
        if (mold == nullptr && alloc_arg.m_sym_subclass != nullptr) {
            same_type_guard = ASR::down_cast<ASR::type_stmt_t>(
                ASR::make_TypeStmtName_t(al, loc,
                    alloc_arg.m_sym_subclass, nullptr, 0));
        } else if (mold == nullptr &&
                !ASRUtils::is_character(*alloc_arg.m_type)) {
            same_type_guard = ASR::down_cast<ASR::type_stmt_t>(
                ASR::make_TypeStmtType_t(al, loc,
                    ASRUtils::duplicate_type(al, alloc_arg.m_type), nullptr, 0));
        }
        ASR::stmt_t* deallocate_if_other_type = make_deallocate();
        if (mold != nullptr) {
            Vec<ASR::expr_t*> same_type_as_args;
            same_type_as_args.reserve(al, 2);
            same_type_as_args.push_back(al, target);
            same_type_as_args.push_back(al, d.duplicate_expr(mold));
            ASR::expr_t* same_type = ASRUtils::EXPR(
                ASR::make_IntrinsicElementalFunction_t(al, loc,
                    static_cast<int64_t>(
                        ASRUtils::IntrinsicElementalFunctions::SameTypeAs),
                    same_type_as_args.p, same_type_as_args.size(),
                    ASRUtils::SameTypeAs::exact_dynamic_type,
                    logical_type, nullptr));
            deallocate_if_other_type = b.If(b.Not(same_type),
                {deallocate_if_other_type}, {});
        } else if (same_type_guard != nullptr) {
            Vec<ASR::type_stmt_t*> type_guards;
            type_guards.reserve(al, 1);
            type_guards.push_back(al, same_type_guard);
            Vec<ASR::stmt_t*> other_type_body;
            other_type_body.reserve(al, 1);
            other_type_body.push_back(al, deallocate_if_other_type);
            deallocate_if_other_type = ASRUtils::STMT(ASR::make_SelectType_t(
                al, loc, nullptr, target, nullptr, type_guards.p, type_guards.size(),
                other_type_body.p, other_type_body.size()));
        }
        ASR::expr_t* is_allocated = make_allocated(target, loc);
        ASR::stmt_t* deallocate_if_differs = deallocate_if_other_type;
        if (shape_differs != nullptr) {
            deallocate_if_differs = b.If(shape_differs, {make_deallocate()},
                {deallocate_if_other_type});
        }
        pass_result.push_back(al, b.If(is_allocated, {deallocate_if_differs},
            {}));
    }

    ASR::Variable_t* get_base_variable(ASR::expr_t* expr) {
        ASR::expr_t* cur = expr;
        while (cur) {
            if (ASR::is_a<ASR::Var_t>(*cur)) {
                ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(cur)->m_v);
                if (ASR::is_a<ASR::Variable_t>(*sym)) {
                    return ASR::down_cast<ASR::Variable_t>(sym);
                }
                return nullptr;
            } else if (ASR::is_a<ASR::StructInstanceMember_t>(*cur)) {
                cur = ASR::down_cast<ASR::StructInstanceMember_t>(cur)->m_v;
            } else if (ASR::is_a<ASR::ArrayItem_t>(*cur)) {
                cur = ASR::down_cast<ASR::ArrayItem_t>(cur)->m_v;
            } else if (ASR::is_a<ASR::ArraySection_t>(*cur)) {
                cur = ASR::down_cast<ASR::ArraySection_t>(cur)->m_v;
            } else if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*cur)) {
                cur = ASR::down_cast<ASR::ArrayPhysicalCast_t>(cur)->m_arg;
            } else if (ASR::is_a<ASR::Cast_t>(*cur)) {
                cur = ASR::down_cast<ASR::Cast_t>(cur)->m_arg;
            } else {
                return nullptr;
            }
        }
        return nullptr;
    }

    // `a op b` of integer(4) sizes, folded when both are constants
    ASR::expr_t* size_binop(ASR::expr_t* a, ASR::binopType op, ASR::expr_t* b,
            const Location& loc) {
        ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        int64_t a_value = 0, b_value = 0;
        if (ASRUtils::expr_value(a) && ASRUtils::expr_value(b) &&
                ASRUtils::extract_value(ASRUtils::expr_value(a), a_value) &&
                ASRUtils::extract_value(ASRUtils::expr_value(b), b_value)) {
            int64_t result = op == ASR::binopType::Add ? a_value + b_value : a_value * b_value;
            return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, result, int_type));
        }
        return ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, loc, a, op, b, int_type, nullptr));
    }

    // The integer(4) number of elements of a constructor with elements
    // `args`, or nullptr if it is only known once they are evaluated
    ASR::expr_t* get_constructor_size(ASR::expr_t** args, size_t n_args,
            const Location& loc) {
        ASRUtils::ASRBuilder builder(al, loc);
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        auto to_int = [&](ASR::expr_t* e) -> ASR::expr_t* {
            if (e == nullptr) return nullptr;
            e = duplicator.duplicate_expr(e);
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(e)) != 4) {
                e = builder.i2i_t(e, int_type);
            }
            return e;
        };
        ASR::expr_t* size = builder.i32(0);
        for (size_t i = 0; i < n_args; i++) {
            ASR::expr_t* arg = args[i];
            ASR::expr_t* arg_size = nullptr;
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*arg)) {
                ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(arg);
                ASR::expr_t* values_size = get_constructor_size(
                    idl->m_values, idl->n_values, loc);
                if (values_size == nullptr || !ASR::is_a<ASR::Var_t>(*idl->m_var) ||
                        ASRUtils::expr_references_symbol(values_size,
                            ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v)) {
                    return nullptr;
                }
                ASR::expr_t* trips = ASRUtils::compute_length_from_start_end_step(al,
                    to_int(idl->m_start), to_int(idl->m_end), to_int(idl->m_increment));
                if (ASRUtils::expr_value(trips) == nullptr) {
                    // An empty loop has no elements rather than a negative number
                    trips = builder.Max(trips, builder.i32(0));
                    ASR::IfExp_t* max = ASR::down_cast<ASR::IfExp_t>(trips);
                    max->m_body = duplicator.duplicate_expr(max->m_body);
                }
                arg_size = size_binop(values_size, ASR::binopType::Mul, trips, loc);
            } else if (ASR::is_a<ASR::ArrayConstructor_t>(*arg)) {
                ASR::ArrayConstructor_t* constructor = ASR::down_cast<ASR::ArrayConstructor_t>(arg);
                arg_size = get_constructor_size(constructor->m_args, constructor->n_args, loc);
                if (arg_size == nullptr) {
                    return nullptr;
                }
            } else if (!ASRUtils::is_array(ASRUtils::expr_type(arg))) {
                arg_size = builder.i32(1);
            } else if (ASR::is_a<ASR::Var_t>(*arg) ||
                    ASR::is_a<ASR::StructInstanceMember_t>(*arg)) {
                arg_size = ASRUtils::EXPR(ASR::make_ArraySize_t(al, loc,
                    duplicator.duplicate_expr(arg), nullptr, int_type, nullptr));
            } else {
                return nullptr;
            }
            size = size_binop(size, ASR::binopType::Add, arg_size, loc);
        }
        return size;
    }

    // A copy of constructor `x` whose type gives its size, where a shape
    // check reads it from, or nullptr if the size is not known in advance
    ASR::expr_t* get_constructor_with_size(ASR::ArrayConstructor_t* x) {
        const Location& loc = x->base.base.loc;
        ASR::expr_t* size = get_constructor_size(x->m_args, x->n_args, loc);
        if (size == nullptr) {
            return nullptr;
        }
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::ArrayConstructor_t* constructor = ASR::down_cast<ASR::ArrayConstructor_t>(
            duplicator.duplicate_expr(&x->base));
        Vec<ASR::dimension_t> dims;
        dims.reserve(al, 1);
        ASR::dimension_t dim;
        dim.loc = loc;
        dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1,
            ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
        dim.m_length = size;
        dims.push_back(al, dim);
        constructor->m_type = ASRUtils::make_Array_t_util(al, loc,
            ASRUtils::type_get_past_array(constructor->m_type), dims.p, dims.size());
        return &constructor->base;
    }

    bool should_auto_realloc_component_assignment(ASR::expr_t* target) {
        if (!ASR::is_a<ASR::StructInstanceMember_t>(*target)) {
            return false;
        }
        ASR::ttype_t* target_type = ASRUtils::expr_type(target);
        if (!ASRUtils::is_array(target_type) || !ASRUtils::is_allocatable(target_type)) {
            return false;
        }
        ASR::Variable_t* base_var = get_base_variable(target);
        if (!base_var) {
            return false;
        }
        return base_var->m_intent == ASR::intentType::Out ||
            base_var->m_intent == ASR::intentType::ReturnVar;
    }

    void collect_array_if_scalar_targets(ASR::stmt_t** body, size_t n_body,
            std::vector<ASR::expr_t*>& scalar_targets) {
        for (size_t i = 0; i < n_body; i++) {
            ASR::stmt_t* stmt = body[i];
            if (ASR::is_a<ASR::Assignment_t>(*stmt)) {
                ASR::Assignment_t& assignment = *ASR::down_cast<ASR::Assignment_t>(stmt);
                ASR::expr_t* value = ASRUtils::get_past_array_broadcast(assignment.m_value);
                if (assignment.m_move_allocation ||
                    !ASRUtils::is_array(ASRUtils::expr_type(assignment.m_target)) ||
                    ASRUtils::is_array(ASRUtils::expr_type(value))) {
                    continue;
                }

                if (std::find(scalar_targets.begin(), scalar_targets.end(),
                        assignment.m_target) != scalar_targets.end()) {
                    continue;
                }
                scalar_targets.push_back(assignment.m_target);
            } else if (ASR::is_a<ASR::If_t>(*stmt)) {
                ASR::If_t& if_stmt = *ASR::down_cast<ASR::If_t>(stmt);
                collect_array_if_scalar_targets(if_stmt.m_body,
                    if_stmt.n_body, scalar_targets);
                collect_array_if_scalar_targets(if_stmt.m_orelse,
                    if_stmt.n_orelse, scalar_targets);
            }
        }
    }

    ASR::expr_t* get_singleton_safe_index(ASR::expr_t* expr, ASR::expr_t* index_expr,
            size_t dim, const Location& loc,
            const std::vector<ASR::expr_t*>* scalar_targets) {
        if (!scalar_targets ||
                std::find(scalar_targets->begin(), scalar_targets->end(), expr) ==
                    scalar_targets->end()) {
            return index_expr;
        }

        ASRUtils::ASRBuilder builder(al, loc);
        ASR::ttype_t* idx_type = get_index_type(loc);
        int idx_kind = get_index_kind();
        ASR::expr_t* dim_expr = make_ConstantWithKind(make_IntegerConstant_t,
            make_Integer_t, dim, idx_kind, loc);
        ASR::expr_t* one = make_ConstantWithKind(make_IntegerConstant_t,
            make_Integer_t, 1, idx_kind, loc);
        ASR::expr_t* target_extent = ASRUtils::EXPR(ASR::make_ArraySize_t(
            al, loc, expr, dim_expr, idx_type, nullptr));
        ASR::expr_t* is_singleton_extent = builder.Eq(target_extent, one);
        ASR::expr_t* lower_bound = PassUtils::get_bound(expr, dim,
            "lbound", al, idx_kind);
        return ASRUtils::EXPR(ASR::make_IfExp_t(al, loc, is_singleton_extent,
            lower_bound, index_expr, idx_type, nullptr));
    }

    void generate_assumed_rank_source_loop(ASR::Allocate_t& xx, size_t arg_i,
            const Location& loc) {
        size_t n_dims = xx.m_args[arg_i].n_dims;
        ASR::expr_t* target_var = xx.m_args[arg_i].m_a;
        ASR::ttype_t* idx_type = get_index_type(loc);
        int idx_kind = get_index_kind();

        ASR::ttype_t* base_type = ASRUtils::type_get_past_allocatable_pointer(
            ASRUtils::expr_type(target_var));
        ASR::ttype_t* descriptor_array_type =
            ASRUtils::create_array_type_with_empty_dims(al, n_dims,
                ASRUtils::extract_type(base_type));
        ASR::expr_t* casted_target = ASRUtils::EXPR(
            ASRUtils::make_ArrayPhysicalCast_t_util(al, loc, target_var,
                ASR::array_physical_typeType::AssumedRankArray,
                ASR::array_physical_typeType::DescriptorArray,
                descriptor_array_type, nullptr));

        Vec<ASR::expr_t*> index_exprs;
        index_exprs.reserve(al, n_dims);
        for (size_t j = 0; j < n_dims; j++) {
            std::string idx_name = current_scope->get_unique_name(
                "__libasr_index_" + std::to_string(j) + "_");
            ASR::symbol_t* idx_sym = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(al, loc, current_scope,
                    s2c(al, idx_name), nullptr, 0, ASR::intentType::Local,
                    nullptr, nullptr, ASR::storage_typeType::Default, idx_type,
                    nullptr, ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false));
            current_scope->add_symbol(idx_name, idx_sym);
            index_exprs.push_back(al, ASRUtils::EXPR(
                ASR::make_Var_t(al, loc, idx_sym)));
        }

        Vec<ASR::array_index_t> array_indices;
        array_indices.reserve(al, n_dims);
        for (size_t j = 0; j < n_dims; j++) {
            ASR::array_index_t ai;
            ai.loc = loc;
            ai.m_left = nullptr;
            ai.m_right = index_exprs[j];
            ai.m_step = nullptr;
            array_indices.push_back(al, ai);
        }
        ASR::ttype_t* elem_type = ASRUtils::extract_type(
            ASRUtils::expr_type(target_var));
        ASR::expr_t* indexed_target = ASRUtils::EXPR(
            ASRUtils::make_ArrayItem_t_util(al, loc, casted_target,
                array_indices.p, array_indices.size(), elem_type,
                ASR::arraystorageType::ColMajor, nullptr));

        ASRUtils::ExprStmtDuplicator dup(al);
        ASR::expr_t* source_copy = dup.duplicate_expr(xx.m_source);

        // The elements are new: they are defined by the copy, not finalized.
        ASR::stmt_t* curr_stmt = ASRUtils::STMT(
            ASRUtils::make_Assignment_t_util(al, loc, indexed_target,
                source_copy, nullptr, realloc_lhs, false, true));

        for (size_t k = 0; k < n_dims; k++) {
            size_t dim = n_dims - 1 - k;
            ASRUtils::ExprStmtDuplicator bound_dup(al);
            ASR::expr_t* lb_arr = bound_dup.duplicate_expr(casted_target);
            ASR::expr_t* ub_arr = bound_dup.duplicate_expr(casted_target);
            ASR::do_loop_head_t loop_head;
            loop_head.loc = loc;
            loop_head.m_v = index_exprs[dim];
            loop_head.m_start = PassUtils::get_bound(lb_arr,
                dim + 1, "lbound", al, idx_kind);
            loop_head.m_end = PassUtils::get_bound(ub_arr,
                dim + 1, "ubound", al, idx_kind);
            loop_head.m_increment = nullptr;
            Vec<ASR::stmt_t*> body;
            body.reserve(al, 1);
            body.push_back(al, curr_stmt);
            curr_stmt = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc, nullptr,
                loop_head, body.p, body.size(), nullptr, 0));
        }
        pass_result.push_back(al, curr_stmt);
    }

    static bool is_array_indexed_with_array_indices_check(const ASR::expr_t* expr) {
        return ASR::is_a<ASR::ArraySection_t>(*expr) || (
            ASR::is_a<ASR::ArrayItem_t>(*expr) &&
            ASRUtils::is_array_indexed_with_array_indices(
                ASR::down_cast<ASR::ArrayItem_t>(expr)));
    }

    void visit_Allocate(const ASR::Allocate_t& x) {
        ASR::Allocate_t& xx = const_cast<ASR::Allocate_t&>(x);
        if (xx.m_source) {
            size_t allocate_pos = pass_result.size();
            pass_result.push_back(al, &(xx.base));
            bool generated_loop = false;
            ASR::expr_t* mold = nullptr;
            // Pushing assignment statements to source
            for (size_t i = 0; i < x.n_args ; i++) {
                if( !ASRUtils::is_array(
                        ASRUtils::expr_type(x.m_args[i].m_a)) ) {
                    continue;
                }
                // Skip mold-based allocations: m_type being set indicates
                // the allocate uses mold= (type/shape only, no data copy).
                if (x.m_args[i].m_type != nullptr) {
                    continue;
                }
                // Assumed-rank target: generate_loop can't read the rank from
                // the variable's static type (which has 0 dims). The runtime
                // rank is given by the allocate dims, so build the loop nest
                // explicitly using m_args[i].n_dims.
                ASR::ttype_t* tgt_t = ASRUtils::type_get_past_allocatable_pointer(
                    ASRUtils::expr_type(x.m_args[i].m_a));
                if (ASRUtils::is_assumed_rank_array(tgt_t) &&
                        x.m_args[i].n_dims > 0) {
                    generate_assumed_rank_source_loop(xx, i, x.base.base.loc);
                    generated_loop = true;
                    continue;
                }
                ASRUtils::ExprStmtDuplicator duplicator(al);
                ASR::expr_t* source_copy = duplicator.duplicate_expr(xx.m_source);
                ASR::expr_t* source_unwrapped =
                    ASRUtils::get_past_array_physical_cast(source_copy);
                bool source_is_indexed =
                    is_array_indexed_with_array_indices_check(source_unwrapped);
                if (source_is_indexed) {
                    source_copy = source_unwrapped;
                }
                // The source is copied into the new elements, which are
                // defined by the copy and not finalized (F2018 7.5.6.3).
                ASR::stmt_t* assign = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                    al, xx.m_args[i].m_a->base.loc, xx.m_args[i].m_a, source_copy, nullptr, false, false, true));
                ASR::Assignment_t* assignment_t = ASR::down_cast<ASR::Assignment_t>(assign);
                if (source_is_indexed) {
                    if (xx.m_args[i].n_dims == 0) {
                        insert_realloc_for_indexed_value(
                            xx.m_args[i].m_a, source_copy, x.base.base.loc);
                    }
                    generate_loop_for_array_indexed_with_array_indices(
                        *assignment_t, &(assignment_t->m_target),
                        &(assignment_t->m_value), x.base.base.loc);
                } else {
                    Vec<ASR::expr_t**> fix_type_args;
                    fix_type_args.reserve(al, 2);
                    fix_type_args.push_back(al, const_cast<ASR::expr_t**>(&(assignment_t->m_target)));
                    fix_type_args.push_back(al, const_cast<ASR::expr_t**>(&(assignment_t->m_value)));

                    Vec<ASR::expr_t**> vars1;
                    vars1.reserve(al, 1);
                    ArrayVarAddressCollector var_collector_target(al, vars1);
                    var_collector_target.current_expr = const_cast<ASR::expr_t**>(&(assignment_t->m_target));
                    var_collector_target.call_replacer();
                    ArrayVarAddressCollector var_collector_value(al, vars1);
                    var_collector_value.current_expr = const_cast<ASR::expr_t**>(&(assignment_t->m_value));
                    var_collector_value.call_replacer();

                    // TODO: Remove the following. Instead directly handle
                    // allocate with source in the backend.
                    if( xx.m_args[i].n_dims == 0 ) {
                        Vec<ASR::expr_t**> vars2;
                        vars2.reserve(al, 1);
                        ArrayVarAddressCollector var_collector2_target(al, vars2);
                        var_collector2_target.current_expr = const_cast<ASR::expr_t**>(&(assignment_t->m_target));
                        var_collector2_target.call_replacer();
                        ArrayVarAddressCollector var_collector2_value(al, vars2);
                        var_collector2_value.current_expr = const_cast<ASR::expr_t**>(&(assignment_t->m_value));
                        var_collector2_value.call_replacer();
                        insert_realloc_for_target(
                            xx.m_args[i].m_a, xx.m_source, vars2);
                    }
                    generate_loop(*assignment_t, vars1, fix_type_args, x.base.base.loc);
                }
                generated_loop = true;
                // A polymorphic array takes the dynamic type of a
                // polymorphic source, which the loops do not copy, so it
                // is allocated with that source as its mold.
                ASR::expr_t* arg_mold = get_polymorphic_mold(
                    xx.m_args[i].m_a, xx.m_source);
                // Record the source's type at allocation, independently of
                // the element copy loop, which is empty for a zero-sized array.
                set_dynamic_type_of_polymorphic_target(xx.m_args[i],
                    xx.m_args[i].m_a, xx.m_source, arg_mold);
                if (arg_mold != nullptr) {
                    mold = arg_mold;
                }
            }
            // Clear source when data copy loops were generated, since
            // the loops handle the copy. Keeping array-typed source
            // expressions (e.g. real(a)) would cause backend errors. Only
            // the mold of a polymorphic array is kept.
            if (generated_loop) {
                xx.m_source = mold;
            }
            if (mold != nullptr) {
                split_polymorphic_allocate(xx, allocate_pos);
            }
        }
    }

    // Moves the objects allocated with a mold out of `x`, which is at
    // `allocate_pos` in pass_result, into their own ALLOCATE with the mold
    // as SOURCE=, placed right after `x`, when `x` also allocates other
    // objects. A later run of this pass generates the copy loops of the
    // other objects again and clears SOURCE=, which would leave the
    // objects allocated with a mold without it.
    void split_polymorphic_allocate(ASR::Allocate_t& x, size_t allocate_pos) {
        Vec<ASR::alloc_arg_t> mold_args, other_args;
        mold_args.reserve(al, x.n_args);
        other_args.reserve(al, x.n_args);
        for (size_t i = 0; i < x.n_args; i++) {
            if (x.m_args[i].m_type != nullptr) {
                mold_args.push_back(al, x.m_args[i]);
            } else {
                other_args.push_back(al, x.m_args[i]);
            }
        }
        if (other_args.size() == 0) {
            return;
        }
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::stmt_t* mold_allocate = ASRUtils::STMT(ASR::make_Allocate_t(al,
            x.base.base.loc, mold_args.p, mold_args.size(),
            duplicator.duplicate_expr(x.m_stat),
            duplicator.duplicate_expr(x.m_errmsg), x.m_source));
        x.m_args = other_args.p;
        x.n_args = other_args.size();
        x.m_source = nullptr;
        pass_result.push_back(al, mold_allocate);
        for (size_t j = pass_result.size() - 1; j > allocate_pos + 1; j--) {
            pass_result.p[j] = pass_result.p[j - 1];
        }
        pass_result.p[allocate_pos + 1] = mold_allocate;
        if (x.m_stat != nullptr) {
            // The mold ALLOCATE and the copy loops run only when `x`
            // succeeded, so that its failure stays in STAT= (F2018 9.7.4).
            ASRUtils::ASRBuilder b(al, x.base.base.loc);
            ASR::expr_t* stat = duplicator.duplicate_expr(x.m_stat);
            std::vector<ASR::stmt_t*> body(pass_result.p + allocate_pos + 1,
                pass_result.p + pass_result.size());
            pass_result.n = allocate_pos + 1;
            pass_result.push_back(al, b.If(b.Eq(stat,
                b.i_t(0, ASRUtils::expr_type(stat))), body, {}));
        }
    }

    // Don't visit inside DebugCheckArrayBounds, it may contain ArrayConstant and result_expr will be nullptr
    void visit_DebugCheckArrayBounds(const ASR::DebugCheckArrayBounds_t& x) {
        (void)x;
    }

    bool is_scalar_to_array_bitcast(ASR::BitCast_t* bc) {
        ASR::ttype_t* src_type = ASRUtils::expr_type(bc->m_source);
        return !ASRUtils::is_array(src_type) &&
            !ASRUtils::is_string_only(src_type) &&
            ASRUtils::is_array(bc->m_type) &&
            !ASRUtils::is_character(*ASRUtils::extract_type(bc->m_type));
    }

    bool is_contiguous_bitcast_target(ASR::expr_t* target) {
        ASR::expr_t* underlying_target =
            ASRUtils::get_past_array_physical_cast(target);
        if (!ASR::is_a<ASR::Var_t>(*underlying_target) &&
            !ASR::is_a<ASR::StructInstanceMember_t>(*underlying_target)) {
            return false;
        }
        if (ASR::is_a<ASR::StructInstanceMember_t>(*underlying_target)) {
            ASR::expr_t* base = underlying_target;
            while (ASR::is_a<ASR::StructInstanceMember_t>(*base)) {
                base = ASR::down_cast<ASR::StructInstanceMember_t>(base)->m_v;
                if (ASRUtils::is_array(ASRUtils::expr_type(base))) {
                    return false;
                }
            }
        }
        ASR::ttype_t* target_type = ASRUtils::expr_type(underlying_target);
        ASR::array_physical_typeType target_ptype =
            ASRUtils::extract_physical_type(target_type);
        return target_ptype == ASR::array_physical_typeType::FixedSizeArray ||
            target_ptype == ASR::array_physical_typeType::PointerArray ||
            ASRUtils::is_allocatable(target_type);
    }

    bool is_struct_with_owning_component(ASR::expr_t* expr) {
        if (!ASR::is_a<ASR::StructType_t>(
                *ASRUtils::extract_type(ASRUtils::expr_type(expr)))) {
            return false;
        }
        ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(
            ASRUtils::get_struct_sym_from_struct_expr(expr));
        if (struct_sym == nullptr || !ASR::is_a<ASR::Struct_t>(*struct_sym)) {
            return true;
        }
        return ASRUtils::struct_has_owning_component(
            ASR::down_cast<ASR::Struct_t>(struct_sym));
    }

    void materialize_scalar_to_array_bitcast(
            const ASR::Assignment_t& x, ASR::BitCast_t* bc, const Location& loc) {
        ASR::ttype_t* elem_type = ASRUtils::extract_type(bc->m_type);
        int64_t bc_n_elems = ASRUtils::get_fixed_size_of_array(bc->m_type);
        int64_t elem_bytes = ASRUtils::get_type_byte_size(elem_type);
        bool use_fixed_tmp = (bc_n_elems > 0 && elem_bytes > 0 &&
            bc_n_elems * elem_bytes <= 4096);

        ASR::symbol_t* elem_struct_sym = ASR::is_a<ASR::StructType_t>(*elem_type)
            ? ASRUtils::import_type_declaration(al,
                ASRUtils::get_struct_sym_from_struct_expr(bc->m_mold),
                current_scope)
            : nullptr;
        std::string tmp_name = current_scope->get_unique_name(
            "__libasr_bitcast_tmp_");
        ASR::symbol_t* tmp_sym = nullptr;
        ASR::expr_t* tmp_var = nullptr;

        if (use_fixed_tmp) {
            ASR::ttype_t* tmp_type = ASRUtils::duplicate_type(al, bc->m_type);
            if (ASR::is_a<ASR::Array_t>(*tmp_type)) {
                ASR::down_cast<ASR::Array_t>(tmp_type)->m_physical_type =
                    ASR::array_physical_typeType::FixedSizeArray;
            }
            tmp_sym = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(
                    al, loc, current_scope, s2c(al, tmp_name), nullptr, 0,
                    ASR::intentType::Local, nullptr, nullptr,
                    ASR::storage_typeType::Default, tmp_type, elem_struct_sym,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false));
            current_scope->add_symbol(tmp_name, tmp_sym);
            tmp_var = ASRUtils::EXPR(ASR::make_Var_t(al, loc, tmp_sym));
        } else {
            Vec<ASR::dimension_t> empty_dims;
            empty_dims.reserve(al, 1);
            ASR::dimension_t empty_dim;
            empty_dim.loc = loc;
            empty_dim.m_start = nullptr;
            empty_dim.m_length = nullptr;
            empty_dims.push_back(al, empty_dim);
            ASR::ttype_t* arr_type = ASRUtils::make_Array_t_util(
                al, loc, elem_type, empty_dims.p, empty_dims.size(),
                ASR::abiType::Source, false,
                ASR::array_physical_typeType::DescriptorArray);
            ASR::ttype_t* alloc_type = ASRUtils::TYPE(
                ASR::make_Allocatable_t(al, loc, arr_type));
            tmp_sym = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(
                    al, loc, current_scope, s2c(al, tmp_name), nullptr, 0,
                    ASR::intentType::Local, nullptr, nullptr,
                    ASR::storage_typeType::Default, alloc_type, elem_struct_sym,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false));
            current_scope->add_symbol(tmp_name, tmp_sym);
            tmp_var = ASRUtils::EXPR(ASR::make_Var_t(al, loc, tmp_sym));

            ASR::dimension_t* bc_dims = nullptr;
            size_t bc_ndims = ASRUtils::extract_dimensions_from_ttype(
                bc->m_type, bc_dims);
            ASRUtils::ExprStmtDuplicator d(al);
            ASR::expr_t* len_expr = nullptr;
            if (bc->m_size != nullptr) {
                len_expr = d.duplicate_expr(bc->m_size);
            } else if (bc_ndims > 0 && bc_dims[0].m_length != nullptr) {
                len_expr = d.duplicate_expr(bc_dims[0].m_length);
            } else {
                ASR::ttype_t* idx_type = get_index_type(loc);
                len_expr = ASRUtils::EXPR(ASR::make_ArraySize_t(
                    al, loc, d.duplicate_expr(x.m_target),
                    make_ConstantWithKind(make_IntegerConstant_t,
                        make_Integer_t, 1, get_index_kind(), loc),
                    idx_type, nullptr));
            }
            Vec<ASR::dimension_t> alloc_dims;
            alloc_dims.reserve(al, 1);
            ASR::dimension_t alloc_dim;
            alloc_dim.loc = loc;
            alloc_dim.m_start = make_ConstantWithKind(
                make_IntegerConstant_t, make_Integer_t, 1,
                get_index_kind(), loc);
            alloc_dim.m_length = len_expr;
            alloc_dims.push_back(al, alloc_dim);
            Vec<ASR::alloc_arg_t> alloc_args;
            alloc_args.reserve(al, 1);
            ASR::alloc_arg_t alloc_arg;
            alloc_arg.loc = loc;
            alloc_arg.m_a = tmp_var;
            alloc_arg.m_dims = alloc_dims.p;
            alloc_arg.n_dims = alloc_dims.size();
            alloc_arg.m_len_expr = nullptr;
            alloc_arg.m_type = nullptr;
            alloc_arg.m_sym_subclass = nullptr;
            alloc_arg.m_codims = nullptr;
            alloc_arg.n_codims = 0;
            alloc_args.push_back(al, alloc_arg);
            pass_result.push_back(al, ASRUtils::STMT(
                ASR::make_Allocate_t(al, loc, alloc_args.p, alloc_args.size(),
                    nullptr, nullptr, nullptr)));
        }

        // tmp = BitCast(...) — contiguous target, lowered directly in backend
        ASR::expr_t* bc_expr = ASRUtils::EXPR((ASR::asr_t*)bc);
        pass_result.push_back(al, ASRUtils::STMT(
            ASRUtils::make_Assignment_t_util(
                al, loc, tmp_var, bc_expr, nullptr, false, false)));

        // Copy tmp into the possibly non-contiguous target via normal array_op
        ASR::stmt_t* copy_stmt = ASRUtils::STMT(
            ASRUtils::make_Assignment_t_util(
                al, loc, x.m_target, tmp_var, x.m_overloaded,
                x.m_realloc_lhs, x.m_move_allocation,
                x.m_new_target, x.m_new_allocation));
        Vec<ASR::stmt_t*> saved_pass_result;
        saved_pass_result.from_pointer_n_copy(al,
            pass_result.p, pass_result.size());
        pass_result.n = 0;
        pass_result.reserve(al, 1);
        visit_stmt(*copy_stmt);
        if (pass_result.size() > 0) {
            for (size_t i = 0; i < pass_result.size(); i++) {
                saved_pass_result.push_back(al, pass_result[i]);
            }
        } else {
            saved_pass_result.push_back(al, copy_stmt);
        }
        pass_result.from_pointer_n_copy(al,
            saved_pass_result.p, saved_pass_result.size());

        if (!use_fixed_tmp) {
            Vec<ASR::expr_t*> dealloc_vars;
            dealloc_vars.reserve(al, 1);
            dealloc_vars.push_back(al, tmp_var);
            pass_result.push_back(al, ASRUtils::STMT(
                ASR::make_ImplicitDeallocate_t(al, loc,
                    dealloc_vars.p, dealloc_vars.size())));
        }
    }

    // An element of the array `mold`, for its type. It is not evaluated.
    ASR::expr_t* get_element_as_mold(ASR::expr_t* mold, const Location& loc) {
        ASR::ttype_t* mold_type = ASRUtils::expr_type(mold);
        size_t rank = ASRUtils::extract_n_dims_from_ttype(mold_type);
        Vec<ASR::array_index_t> indices;
        indices.reserve(al, rank);
        for (size_t i = 0; i < rank; i++) {
            ASR::array_index_t index;
            index.loc = loc;
            index.m_left = nullptr;
            index.m_right = make_ConstantWithKind(make_IntegerConstant_t,
                make_Integer_t, 1, get_index_kind(), loc);
            index.m_step = nullptr;
            indices.push_back(al, index);
        }
        return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(al, loc, mold,
            indices.p, indices.size(), ASRUtils::extract_type(mold_type),
            ASR::arraystorageType::ColMajor, nullptr, true));
    }

    bool is_looping_necessary_for_bitcast(ASR::expr_t* value) {
        return ASR::is_a<ASR::BitCast_t>(*value);
    }

    // Size in bytes of one element of `expr`, or -1 when it is not known at
    // compile time.
    int64_t get_element_byte_size(ASR::expr_t* expr) {
        ASR::ttype_t* elem_type = ASRUtils::extract_type(ASRUtils::expr_type(expr));
        if( ASR::is_a<ASR::String_t>(*elem_type) ) {
            int64_t len = -1;
            if( !ASRUtils::extract_value(
                    ASR::down_cast<ASR::String_t>(elem_type)->m_len, len) ) {
                return -1;
            }
            return len;
        }
        int64_t nbytes = ASRUtils::get_expr_element_byte_size(expr);
        return nbytes > 0 ? nbytes : -1;
    }

    // Computes into a new variable how many bytes of the array source of `bc`
    // fill its result, whose number of elements of `elem_bytes` bytes each is
    // not constant: the size of the result, or of the source if it is shorter.
    // Returns the variable, or nullptr if a size is not known.
    ASR::expr_t* store_bitcast_buffer_size(ASR::BitCast_t* bc, int64_t elem_bytes,
            const Location& loc) {
        ASR::dimension_t* dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(bc->m_type, dims);
        ASR::expr_t* n_elems = bc->m_size ? bc->m_size :
            (n_dims == 1 ? dims[0].m_length : nullptr);
        int64_t source_elem_bytes = get_element_byte_size(bc->m_source);
        if( n_elems == nullptr || source_elem_bytes <= 0 ||
            !ASRUtils::is_array(ASRUtils::expr_type(bc->m_source)) ) {
            return nullptr;
        }
        ASRUtils::ASRBuilder b(al, loc);
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::ttype_t* int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
        std::string name = current_scope->get_unique_name("__libasr_bitcast_nbytes_");
        ASR::expr_t* nbytes = b.Variable(current_scope, name, int64_type,
            ASR::intentType::Local);
        ASR::expr_t* source_nbytes = b.Mul(ASRUtils::EXPR(
            ASRUtils::make_ArraySize_t_util(al, loc,
                duplicator.duplicate_expr(bc->m_source), nullptr, int64_type,
                nullptr, false)), b.i64(source_elem_bytes));
        pass_result.push_back(al, b.Assignment(nbytes, b.Mul(
            b.i2i_t(duplicator.duplicate_expr(n_elems), int64_type),
            b.i64(elem_bytes))));
        pass_result.push_back(al, b.If(b.Gt(nbytes, source_nbytes),
            {b.Assignment(nbytes, duplicator.duplicate_expr(source_nbytes))}, {}));
        return nbytes;
    }

    // Lowers `target = transfer(source, mold)` for a CHARACTER result whose
    // element length `result_len` is only known at run time:
    //
    //     len = result_len
    //     buffer = <all bytes of source>    ! unless source is a constant
    //     do i = lbound(target, 1), ubound(target, 1)
    //         target(i) = buffer((i-lbound)*len+1 : (i-lbound)*len+len)
    //     end do
    //
    // Elements past the end of the source are blank. The buffer is needed also
    // for a string, which can overlap the target. Returns false if the size of
    // the source is not known.
    bool lower_runtime_length_bitcast(ASR::expr_t* target, ASR::BitCast_t* bc,
            ASR::expr_t* result_len, const Location& loc) {
        ASRUtils::ASRBuilder b(al, loc);
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::ttype_t* int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
        auto new_int64 = [&](const std::string& name) {
            return b.Variable(current_scope, current_scope->get_unique_name(name),
                int64_type, ASR::intentType::Local);
        };
        auto string_type = [&](ASR::expr_t* len) {
            return b.String(len, ASR::string_length_kindType::ExpressionLength,
                ASR::string_physical_typeType::DescriptorString, 1);
        };
        ASR::ttype_t* source_type = ASRUtils::expr_type(bc->m_source);
        bool source_is_string = ASRUtils::is_string_only(source_type);

        ASR::expr_t* source_nbytes = nullptr;
        int64_t source_elem_bytes = get_element_byte_size(bc->m_source);
        if( source_is_string || (source_elem_bytes <= 0 &&
                ASRUtils::is_character(*source_type)) ) {
            source_nbytes = ASRUtils::EXPR(ASR::make_StringLen_t(al, loc,
                duplicator.duplicate_expr(bc->m_source), int64_type, nullptr));
        } else if( source_elem_bytes > 0 ) {
            source_nbytes = b.i64(source_elem_bytes);
        } else {
            return false;
        }
        if( ASRUtils::is_array(source_type) ) {
            source_nbytes = b.Mul(ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(
                al, loc, duplicator.duplicate_expr(bc->m_source), nullptr,
                int64_type, nullptr, false)), source_nbytes);
        }

        ASR::expr_t* len = new_int64("__libasr_bitcast_len_");
        pass_result.push_back(al, b.Assignment(len,
            b.i2i_t(duplicator.duplicate_expr(result_len), int64_type)));
        ASR::expr_t* nbytes = new_int64("__libasr_bitcast_nbytes_");
        pass_result.push_back(al, b.Assignment(nbytes, source_nbytes));

        ASR::expr_t* buffer = bc->m_source;
        bool needs_buffer = !ASR::is_a<ASR::StringConstant_t>(*bc->m_source);
        if( needs_buffer ) {
            ASR::ttype_t* buffer_type = b.allocatable(b.String(nullptr,
                ASR::string_length_kindType::DeferredLength,
                ASR::string_physical_typeType::DescriptorString, 1));
            buffer = b.Variable(current_scope,
                current_scope->get_unique_name("__libasr_bitcast_buf_"),
                buffer_type, ASR::intentType::Local);
            pass_result.push_back(al, b.Allocate(buffer, nullptr, 0, nbytes));
            pass_result.push_back(al, b.Assignment(buffer, source_is_string ?
                bc->m_source :
                ASRUtils::EXPR(ASR::make_BitCast_t(al, loc, bc->m_source, buffer,
                    nullptr, string_type(nbytes), nullptr))));
        }

        ASR::expr_t* index = b.Variable(current_scope,
            current_scope->get_unique_name("__libasr_index_0_"),
            get_index_type(loc), ASR::intentType::Local);
        ASR::expr_t* start = new_int64("__libasr_bitcast_start_");
        ASR::expr_t* end = b.Sub(b.Add(start, len), b.i64(1));
        auto get_bound = [&](const std::string& bound) {
            return PassUtils::get_bound(duplicator.duplicate_expr(target), 1,
                bound, al, get_index_kind());
        };
        auto assign_item = [&](ASR::expr_t* value) {
            Vec<ASR::array_index_t> indices;
            indices.reserve(al, 1);
            ASR::array_index_t array_index;
            array_index.loc = loc;
            array_index.m_left = nullptr;
            array_index.m_right = index;
            array_index.m_step = nullptr;
            indices.push_back(al, array_index);
            return b.Assignment(ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(
                al, loc, duplicator.duplicate_expr(target), indices.p,
                indices.size(), ASRUtils::extract_type(ASRUtils::expr_type(target)),
                ASR::arraystorageType::ColMajor, nullptr)), value);
        };
        auto slice = [&](ASR::expr_t* last, ASR::expr_t* slice_len) {
            return ASRUtils::EXPR(ASR::make_StringSection_t(al, loc,
                duplicator.duplicate_expr(buffer), start, last, b.i64(1),
                string_type(slice_len), nullptr));
        };
        pass_result.push_back(al, b.DoLoop(index, get_bound("lbound"),
            get_bound("ubound"), {
                b.Assignment(start, b.Add(b.Mul(b.i2i_t(
                    b.Sub(index, get_bound("lbound")), int64_type), len), b.i64(1))),
                b.If(b.LtE(end, nbytes), {
                    assign_item(slice(end, len))
                }, {
                    b.If(b.LtE(start, nbytes), {
                        assign_item(slice(nbytes,
                            b.Add(b.Sub(nbytes, start), b.i64(1))))
                    }, {
                        assign_item(b.StringBlank(1))
                    })
                })
            }));
        if( needs_buffer ) {
            Vec<ASR::expr_t*> dealloc_vars;
            dealloc_vars.reserve(al, 1);
            dealloc_vars.push_back(al, buffer);
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_ImplicitDeallocate_t(
                al, loc, dealloc_vars.p, dealloc_vars.size())));
        }
        return true;
    }

    // `transfer()` with CHARACTER on the array side cannot be scalarised into
    // an element-wise loop. The bytes of result element `i` start at byte
    // `i * storage_size(mold)/8` of the source, an offset that is not
    // expressible as an element index of the source, so an element-wise loop
    // would bit-cast every element from byte 0 of the source (and, for a
    // CHARACTER result, hand the backend a whole-array source it cannot
    // lower at all).
    //
    // Lower such an assignment into a loop over the result elements that
    // slices a CHARACTER buffer holding the source bytes, one slice of
    // `elem_bytes` characters per element. Returns false when the assignment
    // is not of a shape handled here, and the caller then falls back to the
    // generic lowering.
    bool lower_character_bitcast(const ASR::Assignment_t& x,
            ASR::BitCast_t* bc, const Location& loc) {
        if( !ASRUtils::is_array(bc->m_type) ) {
            return false;
        }
        ASR::expr_t* target = ASRUtils::get_past_array_physical_cast(
            const_cast<ASR::expr_t*>(x.m_target));
        if( !ASR::is_a<ASR::Var_t>(*target) &&
            !ASR::is_a<ASR::StructInstanceMember_t>(*target) ) {
            return false;
        }
        ASR::ttype_t* target_type = ASRUtils::type_get_past_allocatable_pointer(
            ASRUtils::expr_type(target));
        if( !ASRUtils::is_array(target_type) ||
            ASRUtils::extract_n_dims_from_ttype(target_type) != 1 ) {
            return false;
        }
        ASR::ttype_t* source_type = ASRUtils::expr_type(bc->m_source);
        bool source_is_string = ASRUtils::is_string_only(source_type);
        ASR::ttype_t* elem_type = ASRUtils::extract_type(target_type);
        bool target_is_string = ASR::is_a<ASR::String_t>(*elem_type);
        // A scalar source that fills several elements of the result is sliced the same way
        int64_t target_elem_bytes = get_element_byte_size(target);
        bool source_fills_several_elements = !ASRUtils::is_array(source_type) &&
            target_elem_bytes > 0 && get_element_byte_size(bc->m_source) > target_elem_bytes;
        if( !source_is_string && !target_is_string && !source_fills_several_elements ) {
            return false;
        }
        // Only default character kind can be sliced byte by byte.
        if( (source_is_string &&
             ASRUtils::extract_kind_from_ttype_t(source_type) != 1) ||
            (target_is_string &&
             ASRUtils::extract_kind_from_ttype_t(elem_type) != 1) ) {
            return false;
        }
        int64_t elem_bytes = target_elem_bytes;
        if( target_is_string ) {
            // The slices have the length of the mold, which can differ from
            // the length of the target
            ASR::expr_t* result_len = ASRUtils::get_string_type(bc->m_type)->m_len;
            if( result_len ) {
                elem_bytes = -1;
                if( !ASRUtils::extract_value(result_len, elem_bytes) ) {
                    return lower_runtime_length_bitcast(target, bc, result_len, loc);
                }
            }
        }
        if( elem_bytes <= 0 ) {
            return false;
        }

        ASRUtils::ASRBuilder b(al, loc);
        ASR::expr_t* buffer = nullptr;
        ASR::expr_t* allocated_buffer = nullptr;
        if( source_is_string ) {
            buffer = bc->m_source;
        } else {
            // Materialise the source bytes into a CHARACTER buffer first;
            // `buffer = transfer(source, buffer)` with a scalar CHARACTER
            // result is already a plain byte copy in the backend.
            int64_t n_elems = -1;
            if( bc->m_size && ASRUtils::expr_value(bc->m_size) ) {
                ASRUtils::extract_value(ASRUtils::expr_value(bc->m_size), n_elems);
            }
            if( n_elems <= 0 ) {
                n_elems = ASRUtils::get_fixed_size_of_array(bc->m_type);
            }
            if( n_elems <= 0 ) {
                n_elems = ASRUtils::get_fixed_size_of_array(target_type);
            }
            // The number of elements is only known at run time: allocate the buffer
            bool runtime_size = n_elems <= 0;
            ASR::expr_t* buffer_nbytes = nullptr;
            if( runtime_size ) {
                buffer_nbytes = store_bitcast_buffer_size(bc, elem_bytes, loc);
                if( buffer_nbytes == nullptr ) {
                    return false;
                }
            }
            ASR::ttype_t* buffer_type = runtime_size ?
                b.allocatable(b.String(nullptr,
                    ASR::string_length_kindType::DeferredLength,
                    ASR::string_physical_typeType::DescriptorString, 1)) :
                b.String(b.i32(n_elems * elem_bytes),
                    ASR::string_length_kindType::ExpressionLength,
                    ASR::string_physical_typeType::DescriptorString, 1);
            std::string buffer_name = current_scope->get_unique_name(
                "__libasr_bitcast_buf_");
            ASR::symbol_t* buffer_sym = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(
                    al, loc, current_scope, s2c(al, buffer_name), nullptr, 0,
                    ASR::intentType::Local, nullptr, nullptr,
                    ASR::storage_typeType::Default, buffer_type, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false));
            current_scope->add_symbol(buffer_name, buffer_sym);
            buffer = ASRUtils::EXPR(ASR::make_Var_t(al, loc, buffer_sym));
            ASR::ttype_t* buffer_value_type = buffer_type;
            if( runtime_size ) {
                pass_result.push_back(al, b.Allocate(buffer, nullptr, 0, buffer_nbytes));
                buffer_value_type = b.String(buffer_nbytes,
                    ASR::string_length_kindType::ExpressionLength,
                    ASR::string_physical_typeType::DescriptorString, 1);
                allocated_buffer = buffer;
            }
            ASR::expr_t* buffer_value = ASRUtils::EXPR(ASR::make_BitCast_t(
                al, loc, bc->m_source, buffer, nullptr, buffer_value_type, nullptr));
            pass_result.push_back(al, ASRUtils::STMT(
                ASRUtils::make_Assignment_t_util(al, loc, buffer, buffer_value,
                    nullptr, false, false)));
        }

        int index_kind = get_index_kind();
        ASR::ttype_t* index_type = get_index_type(loc);
        std::string index_name = current_scope->get_unique_name(
            "__libasr_index_0_");
        ASR::symbol_t* index_sym = ASR::down_cast<ASR::symbol_t>(
            ASRUtils::make_Variable_t_util(
                al, loc, current_scope, s2c(al, index_name), nullptr, 0,
                ASR::intentType::Local, nullptr, nullptr,
                ASR::storage_typeType::Default, index_type, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false));
        current_scope->add_symbol(index_name, index_sym);
        ASR::expr_t* index = ASRUtils::EXPR(ASR::make_Var_t(al, loc, index_sym));

        ASRUtils::ExprStmtDuplicator duplicator(al);
        // start = (index - lbound(target, 1)) * elem_bytes + 1
        ASR::expr_t* offset = b.Mul(
            b.Sub(index, PassUtils::get_bound(
                    duplicator.duplicate_expr(target), 1, "lbound", al, index_kind)),
            b.i_t(elem_bytes, index_type));
        ASR::expr_t* start = b.Add(offset, b.i_t(1, index_type));
        ASR::expr_t* end = b.Add(duplicator.duplicate_expr(start),
            b.i_t(elem_bytes - 1, index_type));
        ASR::ttype_t* section_type = b.String(b.i32(elem_bytes),
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString, 1);
        ASR::expr_t* section = ASRUtils::EXPR(ASR::make_StringSection_t(
            al, loc, buffer, start, end, b.i_t(1, index_type),
            section_type, nullptr));

        Vec<ASR::array_index_t> indices;
        indices.reserve(al, 1);
        ASR::array_index_t array_index;
        array_index.loc = loc;
        array_index.m_left = nullptr;
        array_index.m_right = index;
        array_index.m_step = nullptr;
        indices.push_back(al, array_index);
        ASR::expr_t* target_item = ASRUtils::EXPR(
            ASRUtils::make_ArrayItem_t_util(al, loc,
                duplicator.duplicate_expr(target), indices.p, indices.size(),
                elem_type, ASR::arraystorageType::ColMajor, nullptr));

        ASR::expr_t* value = section;
        if( !target_is_string ) {
            value = ASRUtils::EXPR(ASR::make_BitCast_t(al, loc, section,
                duplicator.duplicate_expr(target_item), nullptr, elem_type,
                nullptr));
        }

        Vec<ASR::stmt_t*> body;
        body.reserve(al, 1);
        ASR::stmt_t* assign = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
            al, loc, target_item, value, nullptr, false, false));
        // The standard leaves the trailing part of the result undefined when
        // the source is shorter than the result. Copy the remaining source
        // bytes into a space-padded element when the last element is partial,
        // and skip elements completely past the end of the buffer.
        int64_t buffer_len = -1;
        ASR::String_t* buffer_str_type = ASR::down_cast<ASR::String_t>(
            ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(buffer)));
        if( buffer_str_type->m_len ) {
            ASRUtils::extract_value(
                ASRUtils::expr_value(buffer_str_type->m_len), buffer_len);
        }
        int64_t n_target_elems = ASRUtils::get_fixed_size_of_array(target_type);
        if( buffer_len < 0 || n_target_elems < 0 ||
            n_target_elems * elem_bytes > buffer_len ) {
            Vec<ASR::stmt_t*> if_body;
            if_body.reserve(al, 1);
            if_body.push_back(al, assign);
            ASR::expr_t* buffer_len_expr = ASRUtils::EXPR(ASR::make_StringLen_t(
                al, loc, duplicator.duplicate_expr(buffer), index_type, nullptr));
            Vec<ASR::stmt_t*> orelse;
            orelse.reserve(al, 1);
            if( elem_bytes > 1 ) {
                std::string pad_name = current_scope->get_unique_name(
                    "__libasr_bitcast_pad_");
                ASR::symbol_t* pad_sym = ASR::down_cast<ASR::symbol_t>(
                    ASRUtils::make_Variable_t_util(
                        al, loc, current_scope, s2c(al, pad_name), nullptr, 0,
                        ASR::intentType::Local, nullptr, nullptr,
                        ASR::storage_typeType::Default, section_type, nullptr,
                        ASR::abiType::Source, ASR::accessType::Public,
                        ASR::presenceType::Required, false));
                current_scope->add_symbol(pad_name, pad_sym);
                ASR::expr_t* pad = ASRUtils::EXPR(ASR::make_Var_t(al, loc, pad_sym));

                ASR::expr_t* blank_pad = b.StringBlank(1);

                ASR::expr_t* rem = b.Add(
                    b.Sub(duplicator.duplicate_expr(buffer_len_expr),
                          duplicator.duplicate_expr(start)),
                    b.i_t(1, index_type));
                ASR::ttype_t* partial_type = b.String(
                    duplicator.duplicate_expr(rem),
                    ASR::string_length_kindType::ExpressionLength,
                    ASR::string_physical_typeType::DescriptorString, 1);
                ASR::expr_t* pad_slice = ASRUtils::EXPR(ASR::make_StringSection_t(
                    al, loc, duplicator.duplicate_expr(pad),
                    b.i_t(1, index_type), duplicator.duplicate_expr(rem),
                    b.i_t(1, index_type), partial_type, nullptr));
                ASR::expr_t* src_slice = ASRUtils::EXPR(ASR::make_StringSection_t(
                    al, loc, duplicator.duplicate_expr(buffer),
                    duplicator.duplicate_expr(start),
                    duplicator.duplicate_expr(buffer_len_expr),
                    b.i_t(1, index_type), partial_type, nullptr));

                ASR::expr_t* pad_val = duplicator.duplicate_expr(pad);
                if( !target_is_string ) {
                    pad_val = ASRUtils::EXPR(ASR::make_BitCast_t(al, loc, pad_val,
                        duplicator.duplicate_expr(target_item), nullptr, elem_type,
                        nullptr));
                }

                Vec<ASR::stmt_t*> partial_body;
                partial_body.reserve(al, 3);
                partial_body.push_back(al, ASRUtils::STMT(
                    ASRUtils::make_Assignment_t_util(al, loc, pad, blank_pad,
                        nullptr, false, false)));
                partial_body.push_back(al, ASRUtils::STMT(
                    ASRUtils::make_Assignment_t_util(al, loc, pad_slice, src_slice,
                        nullptr, false, false)));
                partial_body.push_back(al, ASRUtils::STMT(
                    ASRUtils::make_Assignment_t_util(al, loc,
                        duplicator.duplicate_expr(target_item), pad_val,
                        nullptr, false, false)));

                orelse.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                    b.LtE(duplicator.duplicate_expr(start),
                          duplicator.duplicate_expr(buffer_len_expr)),
                    partial_body.p, partial_body.size(), nullptr, 0)));
            }
            assign = ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                b.LtE(duplicator.duplicate_expr(end), buffer_len_expr),
                if_body.p, if_body.size(), orelse.p, orelse.size()));
        }
        body.push_back(al, assign);

        ASR::do_loop_head_t head;
        head.loc = loc;
        head.m_v = index;
        head.m_start = PassUtils::get_bound(
            duplicator.duplicate_expr(target), 1, "lbound", al, index_kind);
        head.m_end = PassUtils::get_bound(
            duplicator.duplicate_expr(target), 1, "ubound", al, index_kind);
        head.m_increment = nullptr;
        pass_result.push_back(al, ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(
            al, loc, nullptr, head, body.p, body.size(), nullptr, 0)));
        if( allocated_buffer ) {
            Vec<ASR::expr_t*> dealloc_vars;
            dealloc_vars.reserve(al, 1);
            dealloc_vars.push_back(al, allocated_buffer);
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_ImplicitDeallocate_t(
                al, loc, dealloc_vars.p, dealloc_vars.size())));
        }
        return true;
    }


    // Whether evaluating `x` for an element that ANY or ALL need not test is
    // cheap and has no effect: it compares and combines integer, real and
    // logical variables, array elements and constants.
    static bool is_speculatable_test(ASR::expr_t* x) {
        ASR::ttype_t* type = ASRUtils::extract_type(ASRUtils::expr_type(x));
        if (!ASR::is_a<ASR::Integer_t>(*type) && !ASR::is_a<ASR::Real_t>(*type) &&
                !ASR::is_a<ASR::Logical_t>(*type)) {
            return false;
        }
        if (ASRUtils::expr_value(x) != nullptr) {
            return true;
        }
        switch (x->type) {
            case ASR::exprType::Var: {
                return true;
            }
            case ASR::exprType::ArrayItem: {
                ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(x);
                for (size_t i = 0; i < item->n_args; i++) {
                    if (item->m_args[i].m_right == nullptr ||
                            !ASR::is_a<ASR::Var_t>(*item->m_args[i].m_right)) {
                        return false;
                    }
                }
                return true;
            }
            case ASR::exprType::IntegerCompare: {
                ASR::IntegerCompare_t* op = ASR::down_cast<ASR::IntegerCompare_t>(x);
                return is_speculatable_test(op->m_left) && is_speculatable_test(op->m_right);
            }
            case ASR::exprType::RealCompare: {
                ASR::RealCompare_t* op = ASR::down_cast<ASR::RealCompare_t>(x);
                return is_speculatable_test(op->m_left) && is_speculatable_test(op->m_right);
            }
            case ASR::exprType::LogicalBinOp: {
                ASR::LogicalBinOp_t* op = ASR::down_cast<ASR::LogicalBinOp_t>(x);
                return is_speculatable_test(op->m_left) && is_speculatable_test(op->m_right);
            }
            case ASR::exprType::LogicalNot: {
                return is_speculatable_test(ASR::down_cast<ASR::LogicalNot_t>(x)->m_arg);
            }
            default: {
                return false;
            }
        }
    }

    // The parts of the loops that replace `do i = l, u` to process its elements
    // in blocks of 32 and then the rest:
    //     size = u - l + 1
    //     blocks = size/32
    //     do block = 0, blocks - 1
    //         first = l + block*32
    //         do i = first, first + 31
    //         ...
    //     end do
    //     if (blocks*32 < size) then
    //         first = l + blocks*32
    //         do i = first, u
    //     end if
    // The blocks are counted with 64 bits, because the bounds can be close to
    // the limits of the type of `i`.
    struct ElementBlocks {
        static constexpr int64_t block_size = 32;
        ASR::stmt_t *set_size, *set_blocks, *set_first;
        ASR::do_loop_head_t head, element_head;
        ASR::stmt_t* rest;
    };

    ElementBlocks create_element_blocks(ASR::DoLoop_t* loop, const std::string& prefix,
            const Location& loc) {
        ASRUtils::ASRBuilder b(al, loc);
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::ttype_t* index_type = ASRUtils::expr_type(loop->m_head.m_v);
        auto create_variable = [&](const std::string& name, ASR::ttype_t* type) {
            std::string unique_name = current_scope->get_unique_name(prefix + name);
            return PassUtils::create_auxiliary_variable(loc, unique_name, al,
                current_scope, type);
        };
        auto bound = [&](ASR::expr_t* x) {
            x = duplicator.duplicate_expr(x);
            return ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(x)) == 8 ?
                x : b.i2i_t(x, int64);
        };
        ASR::expr_t* size = create_variable("size", int64);
        ASR::expr_t* blocks = create_variable("blocks", int64);
        ASR::expr_t* block = create_variable("block", int64);
        ASR::expr_t* first = create_variable("first", index_type);
        auto set_first = [&](ASR::expr_t* n) {
            ASR::expr_t* value = b.Add(bound(loop->m_head.m_start),
                b.Mul(n, b.i64(ElementBlocks::block_size)));
            return b.Assignment(first, ASRUtils::extract_kind_from_ttype_t(index_type) == 8 ?
                value : b.i2i_t(value, index_type));
        };
        ElementBlocks result;
        result.set_size = b.Assignment(size, b.Add(b.Sub(bound(loop->m_head.m_end),
            bound(loop->m_head.m_start)), b.i64(1)));
        result.set_blocks = b.Assignment(blocks,
            b.Div(size, b.i64(ElementBlocks::block_size)));
        result.set_first = set_first(block);
        result.head = loop->m_head;
        result.head.m_v = block;
        result.head.m_start = b.i64(0);
        result.head.m_end = b.Sub(blocks, b.i64(1));
        result.head.m_increment = nullptr;
        result.element_head = loop->m_head;
        result.element_head.m_start = first;
        result.element_head.m_end = b.Add(first,
            b.i_t(ElementBlocks::block_size - 1, index_type));
        ASR::stmt_t* set_rest = set_first(blocks);
        loop->m_head.m_start = first;
        result.rest = b.If(b.Lt(b.Mul(blocks, b.i64(ElementBlocks::block_size)), size),
            {set_rest, &loop->base}, {});
        return result;
    }

    // LLVM does not vectorize a loop that may exit after any element, such as
    // the loop of ANY and ALL over the first dimension
    //     do i = l, u
    //         if (test(i)) then
    //             acc = stop; exit outer
    //         end if
    //         j = j + 1    ! the indices of the other operands
    //     end do
    // ANY and ALL may evaluate every element of their argument (F2018
    // 10.1.7), so the loop, which `stmts` contains, exits after a block (see
    // ElementBlocks):
    //     do block = 0, blocks - 1
    //         found = .false.
    //         do i = first, first + 31
    //             if (test(i)) found = .true.
    //             j = j + 1
    //         end do
    //         if (found) then
    //             acc = stop; exit outer
    //         end if
    //     end do
    //     if (.not. found) then
    //         do i = first, u    ! fewer than 32 elements; the body as above
    //     end if
    bool test_elements_in_blocks(Vec<ASR::stmt_t*>& stmts, ASR::If_t& short_circuit) {
        const Location& loc = short_circuit.base.base.loc;
        for (size_t i = 0; i < stmts.size(); i++) {
            if (!ASR::is_a<ASR::DoLoop_t>(*stmts[i])) {
                continue;
            }
            ASR::DoLoop_t* loop = ASR::down_cast<ASR::DoLoop_t>(stmts[i]);
            if (loop->n_body == 0) {
                continue;
            }
            if (loop->m_body[0] != &short_circuit.base) {
                Vec<ASR::stmt_t*> body;
                body.from_pointer_n_copy(al, loop->m_body, loop->n_body);
                if (test_elements_in_blocks(body, short_circuit)) {
                    loop->m_body = body.p;
                    loop->n_body = body.size();
                    return true;
                }
                continue;
            }
            int64_t increment = 1;
            if ((loop->m_head.m_increment != nullptr &&
                    !ASRUtils::extract_value(ASRUtils::expr_value(
                        loop->m_head.m_increment), increment)) ||
                    increment != 1 || !is_speculatable_test(short_circuit.m_test)) {
                return false;
            }
            ASRUtils::ASRBuilder b(al, loc);
            ASRUtils::ExprStmtDuplicator duplicator(al);
            ASR::ttype_t* logical_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
            auto constant = [&](bool value) {
                return ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc, value,
                    logical_type));
            };
            std::string found_name = current_scope->get_unique_name("__libasr_reduction_found");
            ASR::expr_t* found = PassUtils::create_auxiliary_variable(loc, found_name,
                al, current_scope, logical_type);
            // The loop that ends when an element is found is the outermost
            // one, or the loop over the blocks if there is no other
            char* outer_name = loop->m_name;

            Vec<ASR::stmt_t*> test_body;
            test_body.reserve(al, loop->n_body);
            test_body.push_back(al, b.If(duplicator.duplicate_expr(short_circuit.m_test),
                {b.Assignment(found, constant(true))}, {}));
            for (size_t j = 1; j < loop->n_body; j++) {
                test_body.push_back(al, duplicator.duplicate_stmt(loop->m_body[j]));
            }
            ElementBlocks blocks = create_element_blocks(loop, "__libasr_reduction_", loc);

            Vec<ASR::stmt_t*> block_body;
            block_body.reserve(al, 4);
            block_body.push_back(al, blocks.set_first);
            block_body.push_back(al, b.Assignment(found, constant(false)));
            block_body.push_back(al, ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc,
                nullptr, blocks.element_head, test_body.p, test_body.size(), nullptr, 0)));
            ASR::stmt_t* stop = duplicator.duplicate_stmt(&short_circuit.base);
            ASR::down_cast<ASR::If_t>(stop)->m_test = found;
            block_body.push_back(al, stop);

            Vec<ASR::stmt_t*> result;
            result.reserve(al, stmts.size() + 4);
            for (size_t j = 0; j < i; j++) {
                result.push_back(al, stmts[j]);
            }
            result.push_back(al, blocks.set_size);
            result.push_back(al, blocks.set_blocks);
            result.push_back(al, b.Assignment(found, constant(false)));
            result.push_back(al, ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc,
                outer_name, blocks.head, block_body.p, block_body.size(), nullptr, 0)));
            result.push_back(al, b.If(b.Not(found), {blocks.rest}, {}));
            for (size_t j = i + 1; j < stmts.size(); j++) {
                result.push_back(al, stmts[j]);
            }
            stmts.from_pointer_n_copy(al, result.p, result.size());
            return true;
        }
        return false;
    }

    static bool assigns_only_complex_elements(const ASR::If_t& x) {
        for (size_t i = 0; i < x.n_body; i++) {
            if (!ASR::is_a<ASR::Assignment_t>(*x.m_body[i]) ||
                    !ASRUtils::is_complex(*ASRUtils::extract_type(ASRUtils::expr_type(
                        ASR::down_cast<ASR::Assignment_t>(x.m_body[i])->m_target)))) {
                return false;
            }
        }
        return x.n_body > 0 && x.n_orelse == 0;
    }

    // The value that `x` adds to an index variable, or nullptr if it does
    // anything else
    static ASR::expr_t* get_index_increment(ASR::stmt_t* x, ASR::expr_t*& index) {
        if (!ASR::is_a<ASR::Assignment_t>(*x)) {
            return nullptr;
        }
        ASR::Assignment_t* assignment = ASR::down_cast<ASR::Assignment_t>(x);
        if (!ASR::is_a<ASR::Var_t>(*assignment->m_target) ||
                !ASR::is_a<ASR::IntegerBinOp_t>(*assignment->m_value)) {
            return nullptr;
        }
        ASR::IntegerBinOp_t* op = ASR::down_cast<ASR::IntegerBinOp_t>(assignment->m_value);
        if (op->m_op != ASR::binopType::Add || !ASR::is_a<ASR::Var_t>(*op->m_left) ||
                ASR::down_cast<ASR::Var_t>(op->m_left)->m_v !=
                    ASR::down_cast<ASR::Var_t>(assignment->m_target)->m_v ||
                ASRUtils::expr_value(op->m_right) == nullptr) {
            return nullptr;
        }
        index = assignment->m_target;
        return op->m_right;
    }

    // LLVM does not vectorize a loop with a masked assignment to complex
    // elements, so the mask of
    //     do i = l, u
    //         if (mask(i)) a(i) = ...
    //         j = j + 1    ! the indices of the other operands
    //     end do
    // is tested in blocks (see ElementBlocks), and those without a true element
    // are skipped:
    //     do block = 0, blocks - 1
    //         found = .false.
    //         do i = first, first + 31
    //             if (mask(i)) found = .true.
    //             j = j + 1
    //         end do
    //         if (found) then
    //             j = j - 32
    //             do i = first, first + 31    ! the body as above
    //         end if
    //     end do
    //     do i = first, u    ! fewer than 32 elements; the body as above
    bool skip_blocks_without_true_mask(Vec<ASR::stmt_t*>& stmts, const ASR::If_t& masked) {
        const Location& loc = masked.base.base.loc;
        for (size_t i = 0; i < stmts.size(); i++) {
            if (!ASR::is_a<ASR::DoLoop_t>(*stmts[i])) {
                continue;
            }
            ASR::DoLoop_t* loop = ASR::down_cast<ASR::DoLoop_t>(stmts[i]);
            if (loop->n_body == 0) {
                continue;
            }
            if (loop->m_body[0] != &masked.base) {
                Vec<ASR::stmt_t*> body;
                body.from_pointer_n_copy(al, loop->m_body, loop->n_body);
                if (skip_blocks_without_true_mask(body, masked)) {
                    loop->m_body = body.p;
                    loop->n_body = body.size();
                    return true;
                }
                continue;
            }
            int64_t increment = 1;
            if ((loop->m_head.m_increment != nullptr &&
                    !ASRUtils::extract_value(ASRUtils::expr_value(
                        loop->m_head.m_increment), increment)) ||
                    increment != 1 || !is_speculatable_test(masked.m_test)) {
                return false;
            }
            ASRUtils::ASRBuilder b(al, loc);
            ASRUtils::ExprStmtDuplicator duplicator(al);
            std::vector<ASR::stmt_t*> found_stmts;
            for (size_t j = 1; j < loop->n_body; j++) {
                ASR::expr_t* index = nullptr;
                ASR::expr_t* step = get_index_increment(loop->m_body[j], index);
                if (step == nullptr) {
                    return false;
                }
                ASR::ttype_t* step_type = ASRUtils::expr_type(step);
                found_stmts.push_back(b.Assignment(index, b.Sub(index,
                    b.Mul(duplicator.duplicate_expr(step),
                        b.i_t(ElementBlocks::block_size, step_type)))));
            }
            ASR::ttype_t* logical_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
            auto constant = [&](bool value) {
                return ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc, value,
                    logical_type));
            };
            std::string found_name = current_scope->get_unique_name("__libasr_mask_found");
            ASR::expr_t* found = PassUtils::create_auxiliary_variable(loc, found_name,
                al, current_scope, logical_type);

            Vec<ASR::stmt_t*> test_body;
            test_body.reserve(al, loop->n_body);
            test_body.push_back(al, b.If(duplicator.duplicate_expr(masked.m_test),
                {b.Assignment(found, constant(true))}, {}));
            Vec<ASR::stmt_t*> masked_body;
            masked_body.reserve(al, loop->n_body);
            masked_body.push_back(al, duplicator.duplicate_stmt(loop->m_body[0]));
            for (size_t j = 1; j < loop->n_body; j++) {
                test_body.push_back(al, duplicator.duplicate_stmt(loop->m_body[j]));
                masked_body.push_back(al, duplicator.duplicate_stmt(loop->m_body[j]));
            }
            ElementBlocks blocks = create_element_blocks(loop, "__libasr_mask_", loc);
            found_stmts.push_back(ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc,
                nullptr, blocks.element_head, masked_body.p, masked_body.size(), nullptr, 0)));

            Vec<ASR::stmt_t*> block_body;
            block_body.reserve(al, 4);
            block_body.push_back(al, blocks.set_first);
            block_body.push_back(al, b.Assignment(found, constant(false)));
            block_body.push_back(al, ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc,
                nullptr, blocks.element_head, test_body.p, test_body.size(), nullptr, 0)));
            block_body.push_back(al, b.If(found, found_stmts, {}));

            Vec<ASR::stmt_t*> result;
            result.reserve(al, stmts.size() + 3);
            for (size_t j = 0; j < i; j++) {
                result.push_back(al, stmts[j]);
            }
            result.push_back(al, blocks.set_size);
            result.push_back(al, blocks.set_blocks);
            result.push_back(al, ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc,
                nullptr, blocks.head, block_body.p, block_body.size(), nullptr, 0)));
            result.push_back(al, blocks.rest);
            for (size_t j = i + 1; j < stmts.size(); j++) {
                result.push_back(al, stmts[j]);
            }
            stmts.from_pointer_n_copy(al, result.p, result.size());
            return true;
        }
        return false;
    }

    // The second loop of MAXVAL and MINVAL of a real `array`, which finds the
    // result when it is still the initial value after the loop of
    // lower_reduction_to_loop (see ArrIntrinsic::refine_real_extremum). The
    // elements of `array` and `mask` may be evaluated again, since the only
    // functions they reference are side-effect free (see
    // ElementwiseReduction::is_elementwise_operation).
    void refine_real_extremum(const Location& loc, ASR::IntrinsicArrayFunction_t* reduction,
            ASR::expr_t* array, ASR::expr_t* mask, ASR::expr_t* acc, ASR::expr_t* element) {
        ASRUtils::elemental_operation_func operation =
            ASRUtils::ElementwiseReduction::get_real_extremum_operation(reduction);
        if (operation == nullptr) {
            return;
        }
        ASRUtils::ASRBuilder b(al, loc);
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::expr_t* found = b.Variable(current_scope,
            current_scope->get_unique_name("__libasr_reduction_found"), logical,
            ASR::intentType::Local);
        ASR::stmt_t* read = b.Assignment(element, duplicator.duplicate_expr(array));
        ASR::stmt_t* select = ASRUtils::ArrIntrinsic::select_real_extremum(b, operation,
            acc, element, found);

        Vec<ASR::expr_t**> vars, fix_type_args;
        vars.reserve(al, 1);
        fix_type_args.reserve(al, 2);
        auto collect = [&](ASR::expr_t*& operand) {
            ArrayVarAddressCollector collector(al, vars, true);
            collector.current_expr = &operand;
            collector.call_replacer();
            fix_type_args.push_back(al, &operand);
        };
        collect(ASR::down_cast<ASR::Assignment_t>(read)->m_value);

        // The loop goes inside the IF
        Vec<ASR::stmt_t*> stmts = pass_result;
        pass_result.reserve(al, 2);
        pass_result.push_back(al, b.Assignment(found, b.logical_false()));
        if (mask) {
            ASR::If_t* masked = ASR::down_cast<ASR::If_t>(
                b.If(duplicator.duplicate_expr(mask), {read, select}, {}));
            collect(masked->m_test);
            generate_loop(*masked, vars, fix_type_args, loc);
        } else {
            generate_loop(*ASR::down_cast<ASR::Assignment_t>(read), vars, fix_type_args,
                loc, nullptr, nullptr, false, select);
        }
        ASR::stmt_t* refine = ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
            b.Eq(acc, ASRUtils::ElementwiseReduction::get_initial_value(al, loc,
                reduction, array)),
            pass_result.p, pass_result.size(), nullptr, 0));
        pass_result = stmts;
        pass_result.push_back(al, refine);
    }

    // `target = sum(e)`, where `e` is an elementwise operation (see
    // ElementwiseReduction), is lowered into one loop nest over the elements
    // of `e`:
    //     acc = 0
    //     do ...
    //         acc = acc + e(i1, ..., in)
    //     end do
    //     target = acc
    // A mask guards the update. The accumulator is a variable of its own,
    // since `e` may reference the target. When the update uses the element
    // twice, as `acc = (acc > e(i) ? acc : e(i))` for MAXVAL does, the
    // element is assigned to a variable first, so that it is evaluated once.
    void lower_reduction_to_loop(const ASR::Assignment_t& x) {
        const Location& loc = x.base.base.loc;
        ASR::IntrinsicArrayFunction_t* reduction =
            ASR::down_cast<ASR::IntrinsicArrayFunction_t>(x.m_value);
        ASR::expr_t *array = nullptr, *vector_b = nullptr, *mask = nullptr;
        ASRUtils::ElementwiseReduction::get_operands(reduction, array, vector_b, mask);

        std::string acc_name = current_scope->get_unique_name("__libasr_reduction_acc");
        ASR::symbol_t* acc_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
            al, loc, current_scope, s2c(al, acc_name), nullptr, 0, ASR::intentType::Local,
            nullptr, nullptr, ASR::storage_typeType::Default,
            ASRUtils::duplicate_type(al, reduction->m_type), nullptr,
            ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false));
        current_scope->add_symbol(acc_name, acc_sym);
        ASR::expr_t* acc = ASRUtils::EXPR(ASR::make_Var_t(al, loc, acc_sym));
        pass_result.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, loc,
            acc, ASRUtils::ElementwiseReduction::get_initial_value(al, loc, reduction, array),
            nullptr, false, false)));

        ASRUtils::ExprStmtDuplicator duplicator(al);
        bool is_all = reduction->m_arr_intrinsic_id ==
            static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::All);
        bool is_any = reduction->m_arr_intrinsic_id ==
            static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Any);

        Vec<ASR::expr_t**> vars;
        vars.reserve(al, 1);
        Vec<ASR::expr_t**> fix_type_args;
        fix_type_args.reserve(al, 2);

        ASR::Assignment_t* element_stmt = nullptr;
        ASR::Assignment_t* update_stmt = nullptr;
        ASR::Assignment_t* read_stmt = nullptr;
        ASR::If_t* mask_stmt = nullptr;
        ASR::If_t* short_circuit_stmt = nullptr;
        char* outer_loop_name = nullptr;

        if (is_all || is_any) {
            std::string loop_name_str = current_scope->get_unique_name("__libasr_reduction_loop");
            outer_loop_name = s2c(al, loop_name_str);
            ASR::expr_t* test_expr = duplicator.duplicate_expr(array);
            if (is_all) {
                test_expr = ASRUtils::EXPR(ASR::make_LogicalNot_t(al, loc,
                    test_expr, ASRUtils::duplicate_type(al, ASRUtils::expr_type(test_expr)),
                    nullptr));
            }
            int kind = ASRUtils::extract_kind_from_ttype_t(reduction->m_type);
            ASR::expr_t* stop_val = ASRUtils::EXPR(ASR::make_LogicalConstant_t(
                al, loc, !is_all, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, kind))));
            Vec<ASR::stmt_t*> body;
            body.reserve(al, 2);
            body.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                al, loc, acc, stop_val, nullptr, false, false)));
            body.push_back(al, ASRUtils::STMT(ASR::make_Exit_t(al, loc, outer_loop_name)));
            short_circuit_stmt = ASR::down_cast2<ASR::If_t>(ASR::make_If_t(al, loc,
                nullptr, test_expr, body.p, body.size(), nullptr, 0));
            ArrayVarAddressCollector test_collector(al, vars, true);
            test_collector.current_expr = &short_circuit_stmt->m_test;
            test_collector.call_replacer();
            fix_type_args.push_back(al, &short_circuit_stmt->m_test);
        } else {
            ASR::expr_t* element = array;
            if (array && ASRUtils::ElementwiseReduction::accumulate_uses_element_twice(reduction)) {
                std::string element_name = current_scope->get_unique_name("__libasr_reduction_element");
                ASR::symbol_t* element_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
                    al, loc, current_scope, s2c(al, element_name), nullptr, 0, ASR::intentType::Local,
                    nullptr, nullptr, ASR::storage_typeType::Default,
                    ASRUtils::duplicate_type(al, reduction->m_type), nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false));
                current_scope->add_symbol(element_name, element_sym);
                element = ASRUtils::EXPR(ASR::make_Var_t(al, loc, element_sym));
                element_stmt = ASR::down_cast2<ASR::Assignment_t>(ASRUtils::make_Assignment_t_util(
                    al, loc, element, duplicator.duplicate_expr(array), nullptr, false, false));
            }

            // The operation may use the element more than once (e.g. MaxVal), so
            // it is built on a placeholder that each use then replaces with a
            // copy of the element. The elements of both vectors of DotProduct
            // have the type of the accumulator.
            ASR::expr_t* placeholder = array ? ASRUtils::EXPR(ASR::make_Var_t(al, loc, acc_sym)) : nullptr;
            ASR::expr_t* placeholder_b = vector_b ? ASRUtils::EXPR(ASR::make_Var_t(al, loc, acc_sym)) : nullptr;
            ASR::expr_t* update = ASRUtils::ElementwiseReduction::accumulate(al, loc,
                reduction, ASRUtils::EXPR(ASR::make_Var_t(al, loc, acc_sym)), placeholder,
                placeholder_b);
            for (auto& [operand_placeholder, operand]: {std::make_pair(placeholder, element),
                    std::make_pair(placeholder_b, vector_b)}) {
                if (operand) {
                    ReplacePlaceholder replace_placeholder(al, operand_placeholder, operand);
                    replace_placeholder.current_expr = &update;
                    replace_placeholder.replace_expr(update);
                }
            }
            update = duplicator.duplicate_expr(update);
            update_stmt = ASR::down_cast2<ASR::Assignment_t>(
                ASRUtils::make_Assignment_t_util(al, loc, acc, update, nullptr, false, false));
            // The statement that reads the elements of the operands
            read_stmt = element_stmt ? element_stmt : update_stmt;

            // array_struct_temporary leaves a section operand in place only
            // when the loop can index it through its base array
            ArrayVarAddressCollector update_collector(al, vars, true);
            update_collector.current_expr = &read_stmt->m_value;
            update_collector.call_replacer();
            fix_type_args.push_back(al, &read_stmt->m_value);
            if (mask) {
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 2);
                if (element_stmt) {
                    body.push_back(al, &element_stmt->base);
                }
                body.push_back(al, &update_stmt->base);
                mask_stmt = ASR::down_cast2<ASR::If_t>(ASR::make_If_t(al, loc, nullptr,
                    duplicator.duplicate_expr(mask), body.p, body.size(), nullptr, 0));
                ArrayVarAddressCollector mask_collector(al, vars, true);
                mask_collector.current_expr = &mask_stmt->m_test;
                mask_collector.call_replacer();
                fix_type_args.push_back(al, &mask_stmt->m_test);
            }
        }
        LCOMPILERS_ASSERT(vars.size() > 0);

        // The operands are checked to conform, as when the operation is
        // assigned to an array temporary
        std::set<ASR::expr_t*> conforming_operands;
        if (bounds_checking) {
            Vec<ASR::expr_t*> components;
            components.reserve(al, 2);
            CollectComponentsFromElementalExpr collect_components(al, components);
            if (short_circuit_stmt) {
                collect_components.visit_expr(*short_circuit_stmt->m_test);
            } else {
                collect_components.visit_expr(*read_stmt->m_value);
                if (mask_stmt) {
                    collect_components.visit_expr(*mask_stmt->m_test);
                }
            }
            for (size_t i = 0; i < vars.size(); i++) {
                if (ASR::is_a<ASR::ArraySection_t>(**vars[i])) {
                    components.push_back(al, *vars[i]);
                }
            }
            if (components.size() > 1 && have_same_rank(components[0], components)) {
                Vec<ASR::expr_t*> checked;
                checked.reserve(al, components.size());
                for (size_t i = 0; i < components.size(); i++) {
                    checked.push_back(al, duplicator.duplicate_expr(components[i]));
                    conforming_operands.insert(components[i]);
                    conforming_operands.insert(
                        ASRUtils::get_past_array_physical_cast(components[i]));
                }
                if (!have_same_compile_time_shape(components[0], components)) {
                    pass_result.push_back(al, PassUtils::make_DebugCheckArrayBounds(al, loc,
                        duplicator.duplicate_expr(components[0]), checked, false));
                }
            }
        }

        if (short_circuit_stmt) {
            generate_loop(*short_circuit_stmt, vars, fix_type_args, loc, nullptr,
                &conforming_operands, true, nullptr, outer_loop_name);
            if (pass_options.fast && !bounds_checking) {
                test_elements_in_blocks(pass_result, *short_circuit_stmt);
            }
        } else if (mask_stmt) {
            generate_loop(*mask_stmt, vars, fix_type_args, loc, nullptr,
                &conforming_operands, true);
        } else if (element_stmt) {
            generate_loop(*element_stmt, vars, fix_type_args, loc, nullptr,
                &conforming_operands, true, &update_stmt->base);
        } else {
            generate_loop(*update_stmt, vars, fix_type_args, loc, nullptr,
                &conforming_operands, true);
        }
        // With fast-math there are no infinities and NaNs to find, and a loop
        // here would keep loop_fusion from fusing the one above with the next
        bool fast_math = pass_options.assume_no_runtime_errors() &&
            !pass_options.no_fast_math;
        if (element_stmt && !fast_math) {
            refine_real_extremum(loc, reduction, array, mask, acc, element_stmt->m_target);
        }
        pass_result.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, loc,
            x.m_target, ASRUtils::EXPR(ASR::make_Var_t(al, loc, acc_sym)),
            nullptr, x.m_realloc_lhs, false)));
    }

    void hoist_scalar_rhs(ASR::expr_t*& val) {
        if (val != nullptr &&
                !ASRUtils::is_array(ASRUtils::expr_type(val)) &&
                !ASR::is_a<ASR::BitCast_t>(*val) &&
                !is_simple_scalar_rhs(val) &&
                is_hoistable_primitive_scalar_type(ASRUtils::expr_type(val)) &&
                (contains_scalar_call(val) ||
                    (!bounds_checking && contains_scalar_load(val)))) {
            std::string scalar_name = current_scope->get_unique_name(
                "__libasr_scalar_rhs_");
            ASR::stmt_t* scalar_assign = nullptr;
            ASR::expr_t* scalar_var =
                PassUtils::create_auxiliary_variable_for_expr(
                    val, scalar_name, al, current_scope, scalar_assign);
            pass_result.push_back(al, scalar_assign);
            val = scalar_var;
        }
    }

    void visit_Assignment(const ASR::Assignment_t& x) {
        if (ASRUtils::ElementwiseReduction::is_assigned_by_loop(x.m_target, x.m_value,
                x.m_overloaded)) {
            lower_reduction_to_loop(x);
            return;
        }
        // A non-elemental defined assignment is entirely carried out by the
        // overloaded subroutine call, which takes both sides as actual
        // arguments. There is no element-wise assignment to expand and no
        // shape conformance to check. (An elemental one is expanded below.)
        // The call takes the place of the assignment, so that the passes
        // below do not lower the value as if it were stored in the target,
        // e.g. the array MINLOC(x) in the scalar `i` of `i = minloc(x)`.
        if (x.m_overloaded != nullptr &&
                ASR::is_a<ASR::SubroutineCall_t>(*x.m_overloaded) &&
                !ASRUtils::is_elemental(ASR::down_cast<ASR::SubroutineCall_t>(
                    x.m_overloaded)->m_name)) {
            pass_result.push_back(al, x.m_overloaded);
            return ;
        }
        if (ASRUtils::is_simd_array(x.m_target)) {
            if( !(ASRUtils::is_allocatable(x.m_value) ||
                  ASRUtils::is_pointer(ASRUtils::expr_type(x.m_value))) ) {
                return ;
            }
        }
        ASR::Assignment_t& xx = const_cast<ASR::Assignment_t&>(x);
        const std::vector<ASR::exprType>& skip_exprs = {
            ASR::exprType::IntrinsicArrayFunction,
            ASR::exprType::ArrayReshape,
        };
        if ( ASR::is_a<ASR::IntrinsicArrayFunction_t>(*xx.m_value) ) {
            // We need to do this because, we may have an assignment
            // in which IntrinsicArrayFunction is evaluated already and
            // value is an ArrayConstant, thus we need to unroll it.
            ASR::IntrinsicArrayFunction_t* iaf = ASR::down_cast<ASR::IntrinsicArrayFunction_t>(xx.m_value);
            if ( iaf->m_value != nullptr ) {
                xx.m_value = iaf->m_value;
            }
        }
        if ( ASR::is_a<ASR::ArrayReshape_t>(*xx.m_value) ) {
            ASR::ArrayReshape_t* ar = ASR::down_cast<ASR::ArrayReshape_t>(xx.m_value);
            if ( ar->m_value != nullptr ) {
                xx.m_value = ar->m_value;
            }
        }
        if (ASR::is_a<ASR::StructInstanceMember_t>(*xx.m_value)) {
            ASR::StructInstanceMember_t* member =
                ASR::down_cast<ASR::StructInstanceMember_t>(xx.m_value);
            if (member->m_value != nullptr &&
                    is_parameter_designator(member->m_v) &&
                    ASRUtils::is_array(ASRUtils::expr_type(member->m_value)) &&
                    ASRUtils::is_value_constant(member->m_value)) {
                xx.m_value = member->m_value;
            }
        }
        if( !ASRUtils::is_array(ASRUtils::expr_type(xx.m_target)) ||
            std::find(skip_exprs.begin(), skip_exprs.end(), xx.m_value->type) != skip_exprs.end() ||
            (ASRUtils::is_simd_array(xx.m_target) && ASRUtils::is_simd_array(xx.m_value)) ) {
            return ;
        }
        // Avoid unrolling large ArrayConstant assignments element by element:
        // hoist them to a named constant (Parameter) so the general loop copies
        // from static data in O(1) statements and code size.
        if (xx.m_overloaded == nullptr &&
                ASR::is_a<ASR::ArrayConstant_t>(*xx.m_value)) {
            ASR::ArrayConstant_t* ac = ASR::down_cast<ASR::ArrayConstant_t>(xx.m_value);
            constexpr int64_t array_const_unroll_limit = 64;
            ASR::ttype_t* elem_type = ASRUtils::type_get_past_array(ac->m_type);
            int kind = ASRUtils::extract_kind_from_ttype_t(elem_type);
            bool is_static_numeric_or_logical =
                ASR::is_a<ASR::Integer_t>(*elem_type) ||
                ASR::is_a<ASR::Logical_t>(*elem_type) ||
                ((ASR::is_a<ASR::Real_t>(*elem_type) ||
                  ASR::is_a<ASR::Complex_t>(*elem_type)) &&
                 (kind == 4 || kind == 8));
            if (is_static_numeric_or_logical &&
                    PassUtils::is_nameable_array_constant(ac, /*allow_multidim=*/true) &&
                    ASRUtils::get_fixed_size_of_array(ac->m_type) > array_const_unroll_limit &&
                    ASRUtils::extract_n_dims_from_ttype(ac->m_type) ==
                        ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(xx.m_target))) {
                xx.m_value = PassUtils::create_named_array_constant(
                    al, ac, current_scope);
            }
        }
        bool is_target_assumed_rank = (ASR::is_a<ASR::ArrayPhysicalCast_t>(*xx.m_target) && 
            ASR::down_cast<ASR::ArrayPhysicalCast_t>(xx.m_target)->m_old == ASR::array_physical_typeType::AssumedRankArray) 
            || ASRUtils::is_assumed_rank_array(ASRUtils::expr_type(xx.m_target));
        bool is_value_assumed_rank = (ASR::is_a<ASR::ArrayPhysicalCast_t>(*xx.m_value) && 
            ASR::down_cast<ASR::ArrayPhysicalCast_t>(xx.m_value)->m_old == ASR::array_physical_typeType::AssumedRankArray)
            || ASRUtils::is_assumed_rank_array(ASRUtils::expr_type(xx.m_value));
        xx.m_value = ASRUtils::get_past_array_broadcast(xx.m_value);
        const Location loc = x.base.base.loc;

        // A BitCast from a scalar to an array reinterprets consecutive bytes of
        // the scalar across elements of the result array and is never an
        // element-wise operation. When the target may be non-contiguous (array
        // sections, strided component slices, or non-allocatable descriptors),
        // materialize the BitCast into a contiguous temporary first so normal
        // array_op lowering handles indexing and strides cleanly.
        if (ASR::is_a<ASR::BitCast_t>(*xx.m_value)) {
            ASR::BitCast_t* bc = ASR::down_cast<ASR::BitCast_t>(xx.m_value);
            if (is_scalar_to_array_bitcast(bc) &&
                !is_contiguous_bitcast_target(xx.m_target)) {
                materialize_scalar_to_array_bitcast(x, bc, loc);
                return;
            }
        }

        // A section target with scalar and triplet subscripts only, such as
        // `a(:, i)`, is assigned element by element through its base array
        // in the general loop below. Any section left in the value by
        // array_struct_temporary is safe to index through its base too.
        bool is_target_section_indexed_through_base = false;
        if( ASR::is_a<ASR::ArraySection_t>(*xx.m_target) &&
            !ASRUtils::is_array_indexed_with_array_indices(
                ASR::down_cast<ASR::ArraySection_t>(xx.m_target)) &&
            !ASR::is_a<ASR::BitCast_t>(*xx.m_value) &&
            !is_array_indexed_with_array_indices_check(xx.m_value) &&
            !call_replace_on_expr(xx.m_value->type) &&
            !ASR::is_a<ASR::ImpliedDoLoop_t>(*xx.m_value) ) {
            is_target_section_indexed_through_base = true;
        }
        // The value of `b(idx) = b(idx) - a*s` is left as an operation by
        // array_struct_temporary only if its operands can be read in place,
        // so its elements are evaluated in the general loop below as well.
        if( xx.m_overloaded == nullptr && !xx.m_move_allocation &&
            ASRUtils::ElementwiseReduction::is_vector_subscripted_designator(xx.m_target) &&
            ASRUtils::ElementwiseReduction::is_elementwise_operation_of(xx.m_value,
                [](ASR::expr_t*) { return true; }, true, true) ) {
            is_target_section_indexed_through_base = true;
        }
        // `w(idx)%u = ...` and `... = w(idx)%u` index through `w(idx(i))%u`
        // in the same way.
        if( ( is_array_indexed_with_array_indices_check(xx.m_value) ) ||
            ( is_array_indexed_with_array_indices_check(xx.m_target) &&
              !is_target_section_indexed_through_base ) ||
            ASRUtils::vector_subscripted_struct_base(&xx.m_target) != nullptr ||
            ASRUtils::vector_subscripted_struct_base(&xx.m_value) != nullptr ) {
            // For an allocatable LHS that needs (re)allocation, emit
            // an explicit ReAlloc using the value's per-dimension sizes
            // (computed from the vector subscripts / section bounds)
            // before generating the element-wise loop, so the loop can
            // index into a buffer of the correct size.
            ASR::expr_t* underlying_target =
                ASRUtils::get_past_array_physical_cast(xx.m_target);
            bool did_realloc = false;
            if (!is_allocated_with_shape_of_value(xx) && (realloc_lhs ||
                 xx.m_realloc_lhs ||
                 should_auto_realloc_component_assignment(underlying_target)) &&
                (ASR::is_a<ASR::Var_t>(*underlying_target) ||
                 ASR::is_a<ASR::StructInstanceMember_t>(*underlying_target)) &&
                ASRUtils::is_allocatable(ASRUtils::expr_type(underlying_target)) &&
                ASRUtils::is_array(ASRUtils::expr_type(xx.m_value)) &&
                is_array_indexed_with_array_indices_check(xx.m_value)) {
                did_realloc = insert_realloc_for_indexed_value(underlying_target, xx.m_value, loc);
            }
            if (bounds_checking && !did_realloc && !xx.m_move_allocation &&
                (ASR::is_a<ASR::Var_t>(*underlying_target) ||
                 ASR::is_a<ASR::StructInstanceMember_t>(*underlying_target) ||
                 (ASR::is_a<ASR::ArraySection_t>(*underlying_target) &&
                  !ASRUtils::is_array_indexed_with_array_indices(
                      ASR::down_cast<ASR::ArraySection_t>(underlying_target)))) &&
                ASRUtils::is_array(ASRUtils::expr_type(underlying_target)) &&
                ASRUtils::is_array(ASRUtils::expr_type(xx.m_value)) &&
                is_array_indexed_with_array_indices_check(xx.m_value)) {
                emit_bounds_check_for_indexed_value(
                    underlying_target, xx.m_value, loc, xx.m_move_allocation);
            }
            if (xx.m_overloaded == nullptr) {
                hoist_scalar_rhs(xx.m_value);
            }
            generate_loop_for_array_indexed_with_array_indices(
                x, &(xx.m_target), &(xx.m_value), loc);
            return ;
        }

        // An elemental defined assignment from an array constructor calls
        // the overloaded subroutine for each element below; storing the
        // constructor element by element would bypass the subroutine.
        if( xx.m_overloaded == nullptr &&
            (call_replace_on_expr(xx.m_value->type) ||
             ASR::is_a<ASR::ImpliedDoLoop_t>(*xx.m_value)) ) {
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*xx.m_value)) {
                ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(xx.m_value);
                Vec<ASR::expr_t*> args;
                args.reserve(al, 1);
                args.push_back(al, xx.m_value);
                xx.m_value = ASRUtils::EXPR(ASR::make_ArrayConstructor_t(
                    al, idl->base.base.loc, args.p, args.size(),
                    idl->m_type, nullptr, ASR::arraystorageType::ColMajor, nullptr));
            }
            // The constructor is stored into the variable element by
            // element, so the variable is checked first to be allocated and
            // to have the shape of the constructor, as for a whole array,
            // unless it is reallocated to the constructor
            ASR::expr_t* checked_constructor = nullptr;
            if (bounds_checking && !xx.m_move_allocation &&
                    ASR::is_a<ASR::ArrayConstructor_t>(*xx.m_value) &&
                    !(ASRUtils::is_allocatable(ASRUtils::expr_type(xx.m_target)) &&
                      (realloc_lhs || xx.m_realloc_lhs ||
                       should_auto_realloc_component_assignment(xx.m_target)))) {
                checked_constructor = get_constructor_with_size(
                    ASR::down_cast<ASR::ArrayConstructor_t>(xx.m_value));
            }
            replacer.result_expr = xx.m_target;
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = const_cast<ASR::expr_t**>(&xx.m_value);
            this->call_replacer();
            current_expr = current_expr_copy;
            replacer.result_expr = nullptr;
            if (checked_constructor) {
                ASRUtils::ExprStmtDuplicator expr_duplicator(al);
                Vec<ASR::stmt_t*> stmts;
                stmts.reserve(al, pass_result.size() + 1);
                Vec<ASR::expr_t*> components;
                components.reserve(al, 1);
                components.push_back(al, checked_constructor);
                stmts.push_back(al, PassUtils::make_DebugCheckArrayBounds(
                    al, x.base.base.loc, expr_duplicator.duplicate_expr(xx.m_target),
                    components, false));
                if (pass_result.size() == 0 && !remove_original_stmt) {
                    stmts.push_back(al, const_cast<ASR::stmt_t*>(&x.base));
                }
                for (size_t i = 0; i < pass_result.size(); i++) {
                    stmts.push_back(al, pass_result[i]);
                }
                pass_result.from_pointer_n_copy(al, stmts.p, stmts.size());
            }
            return ;
        }

        // Pre-evaluate any BitCast (transfer) nodes with array results, or
        // with array sources producing scalar results, that are nested inside
        // the value expression (or are a scalar-result BitCast broadcast to
        // an array target). BitCast is a whole-array operation and must not
        // be expanded element-wise; hoisting array-to-scalar BitCast out of
        // the loop also avoids target/source aliasing (e.g. v = v + transfer(v, 1.0)).
        // Skip when the value IS an array-result BitCast directly — that case
        // is handled specially below.
        if (!ASR::is_a<ASR::BitCast_t>(*xx.m_value) ||
            !ASRUtils::is_array(ASRUtils::expr_type(xx.m_value))) {
            BitCastArrayVisitor bc_visitor(al);
            bc_visitor.set_scope(current_scope);
            bc_visitor.init_bc_stmts();
            bc_visitor.current_expr = const_cast<ASR::expr_t**>(&(xx.m_value));
            bc_visitor.call_replacer();
            // Lower each `tmp = BitCast(...)` assignment through visit_stmt
            // so it goes through the full array_op lowering (element-wise
            // loop expansion for char BitCast, memcpy for mismatched sizes, etc.)
            lower_bitcast_stmts(bc_visitor.get_bc_stmts());
        }

        // Only the type of the mold is used. The loops below run over the
        // source, so a mold of a higher rank must not take part in them.
        if (ASR::is_a<ASR::BitCast_t>(*xx.m_value) &&
                ASRUtils::is_array(ASRUtils::expr_type(xx.m_value))) {
            ASR::BitCast_t* bc = ASR::down_cast<ASR::BitCast_t>(xx.m_value);
            if (ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(bc->m_mold)) > 1) {
                bc->m_mold = get_element_as_mold(bc->m_mold, loc);
            }
        }

        Vec<ASR::expr_t**> vars;
        vars.reserve(al, 1);
        ArrayVarAddressCollector var_collector_target(al, vars);
        var_collector_target.current_expr = const_cast<ASR::expr_t**>(&(xx.m_target));
        if (is_target_section_indexed_through_base) {
            vars.push_back(al, const_cast<ASR::expr_t**>(&(xx.m_target)));
        } else if (!is_target_assumed_rank) {
            var_collector_target.call_replacer();
        } else {
            vars.push_back(al, const_cast<ASR::expr_t**>(&(xx.m_target)));
        }
        ArrayVarAddressCollector var_collector_value(al, vars, true);
        var_collector_value.current_expr = const_cast<ASR::expr_t**>(&(xx.m_value));
        if (!is_value_assumed_rank) {
            var_collector_value.call_replacer();
        } else {
            vars.push_back(al, const_cast<ASR::expr_t**>(&(xx.m_value)));
        }

        // Collect array variables from overloaded SubroutineCall arguments
        // so they are replaced with indexed ArrayItem nodes in generate_loop
        if (xx.m_overloaded != nullptr &&
                ASR::is_a<ASR::SubroutineCall_t>(*xx.m_overloaded)) {
            ASR::SubroutineCall_t* sc = ASR::down_cast<ASR::SubroutineCall_t>(
                xx.m_overloaded);
            if (ASRUtils::is_elemental(sc->m_name)) {
                for (size_t i = 0; i < sc->n_args; i++) {
                    if (sc->m_args[i].m_value != nullptr &&
                            ASRUtils::is_array(ASRUtils::expr_type(
                                sc->m_args[i].m_value))) {
                        vars.push_back(al, &(sc->m_args[i].m_value));
                    }
                }
            }
        }

        if (ASRUtils::is_array(ASRUtils::expr_type(xx.m_value)) &&
                !is_allocated_with_shape_of_value(xx)) {
            bool per_assign_realloc = xx.m_realloc_lhs ||
                should_auto_realloc_component_assignment(xx.m_target);
            insert_realloc_for_target(xx.m_target, xx.m_value, vars, per_assign_realloc);
        }

        if (vars.size() == 1 && !is_looping_necessary_for_bitcast(xx.m_value) && 
            ASRUtils::is_array(ASRUtils::expr_type(ASRUtils::get_past_array_broadcast(xx.m_value)))
        ) {
            if (pass_result.size() > 0) {
                pass_result.push_back(al, const_cast<ASR::stmt_t*>(&(x.base)));
            }
            return ;
        }

        // Operands whose shape is known to conform with the target before
        // the loop runs, either by the shape check below or at compile time
        std::set<ASR::expr_t*> conforming_operands;
        if (bounds_checking && 
            ASRUtils::is_array(ASRUtils::expr_type(x.m_target)) &&
            ASRUtils::is_array(ASRUtils::expr_type(x.m_value)) &&
            ASRUtils::get_expr_size_expr(x.m_target) != nullptr) {
            Vec<ASR::expr_t*> components;
            components.reserve(al, 1);
            std::vector<MaybeAbsentComponent> maybe_absent_components;
            CollectComponentsFromElementalExpr collect_components(al, components,
                &maybe_absent_components);
            collect_components.visit_expr(*x.m_value);
            for (size_t i = 0; i < vars.size(); i++) {
                // A section with a vector subscript, as in `s(idx)(2:3)`, has
                // no descriptor that the check could read
                if (*vars[i] != x.m_target && ASR::is_a<ASR::ArraySection_t>(**vars[i]) &&
                        !ASRUtils::is_array_indexed_with_array_indices(
                            ASR::down_cast<ASR::ArraySection_t>(*vars[i]))) {
                    components.push_back(al, *vars[i]);
                }
            }
            bool conforms_at_compile_time = false;
            if (have_same_rank(x.m_target, components)) {
                conforming_operands.insert(x.m_target);
                for (size_t i = 0; i < components.size(); i++) {
                    conforming_operands.insert(components[i]);
                    conforming_operands.insert(
                        ASRUtils::get_past_array_physical_cast(components[i]));
                }
                conforms_at_compile_time = have_same_compile_time_shape(
                    x.m_target, components);
            }

            ASRUtils::ExprStmtDuplicator expr_duplicator(al);
            ASR::expr_t* d_target = expr_duplicator.duplicate_expr(x.m_target);
            Vec<ASR::expr_t*> vars;
            vars.reserve(al, components.size());
            for (size_t i = 0; i < components.size(); i++) {
                ASR::expr_t* component = components[i];
                // A component of a named constant is checked through its
                // constant value, which is how this pass reads it
                if (ASR::is_a<ASR::StructInstanceMember_t>(*component)) {
                    ASR::StructInstanceMember_t* member =
                        ASR::down_cast<ASR::StructInstanceMember_t>(component);
                    if (member->m_value != nullptr &&
                            is_parameter_designator(member->m_v) &&
                            ASRUtils::is_array(ASRUtils::expr_type(member->m_value)) &&
                            ASRUtils::is_value_constant(member->m_value)) {
                        component = member->m_value;
                    }
                }
                vars.push_back(al, expr_duplicator.duplicate_expr(component));
            }

            if (debug_inserted.find(&x) == debug_inserted.end()) {
                if (!conforms_at_compile_time && vars.size() > 0) {
                    pass_result.push_back(al, PassUtils::make_DebugCheckArrayBounds(al,
                        x.base.base.loc, d_target, vars, x.m_move_allocation));
                }
                // An array passed to an optional dummy has a shape only if
                // it is present, and then it must conform too
                for (const MaybeAbsentComponent& optional: maybe_absent_components) {
                    if (ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(optional.array)) !=
                            ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(x.m_target))) {
                        continue;
                    }
                    // Its elements are read only if it is present, and are
                    // in bounds once the check below has passed
                    conforming_operands.insert(optional.array);
                    conforming_operands.insert(
                        ASRUtils::get_past_array_physical_cast(optional.array));
                    Vec<ASR::expr_t*> optional_vars;
                    optional_vars.reserve(al, 1);
                    optional_vars.push_back(al, expr_duplicator.duplicate_expr(optional.array));
                    Vec<ASR::stmt_t*> check_body;
                    check_body.reserve(al, 1);
                    check_body.push_back(al, PassUtils::make_DebugCheckArrayBounds(al,
                        x.base.base.loc, expr_duplicator.duplicate_expr(x.m_target),
                        optional_vars, x.m_move_allocation));
                    pass_result.push_back(al, ASRUtils::STMT(ASR::make_If_t(al,
                        x.base.base.loc, nullptr,
                        expr_duplicator.duplicate_expr(optional.is_present),
                        check_body.p, check_body.size(), nullptr, 0)));
                }
                if (!x.m_move_allocation) {
                    debug_inserted.insert(&x);
                }
            }
        } else if (bounds_checking && !x.m_move_allocation &&
            debug_inserted.find(&x) == debug_inserted.end() &&
            ASRUtils::is_array(ASRUtils::expr_type(x.m_target)) &&
            !ASRUtils::is_array(ASRUtils::expr_type(x.m_value))) {
            // Scalar assignment to an unallocated allocatable array is invalid;
            // check allocation before generating the loop whose bounds read
            // from the target descriptor.
            ASR::expr_t* underlying_target =
                ASRUtils::get_past_array_physical_cast(x.m_target);
            if ((ASR::is_a<ASR::Var_t>(*underlying_target) ||
                 ASR::is_a<ASR::StructInstanceMember_t>(*underlying_target)) &&
                ASRUtils::is_allocatable(ASRUtils::expr_type(underlying_target)) &&
                ASRUtils::is_array(ASRUtils::expr_type(underlying_target)) &&
                ASRUtils::extract_physical_type(ASRUtils::expr_type(underlying_target)) ==
                    ASR::array_physical_typeType::DescriptorArray) {
                ASRUtils::ExprStmtDuplicator expr_duplicator(al);
                ASR::expr_t* d_target = expr_duplicator.duplicate_expr(underlying_target);
                Vec<ASR::expr_t*> check_components;
                check_components.reserve(al, 1);
                check_components.push_back(al, expr_duplicator.duplicate_expr(underlying_target));
                pass_result.push_back(al, ASRUtils::STMT(ASR::make_DebugCheckArrayBounds_t(
                    al, loc, d_target, check_components.p, check_components.size(),
                    nullptr, 0, x.m_move_allocation, true)));
                debug_inserted.insert(&x);
            }
        }

        ASR::expr_t* temp_str_to_dealloc =
            insert_realloc_for_scalar_char_target(xx, loc);

        // Don't generate a loop for a move assignment
        // The assignment should be handled in the backend
        if (x.m_move_allocation) {
            if (ASRUtils::is_allocatable(ASRUtils::expr_type(x.m_target)) && vars.size() != 1) {
                // ReAlloc was inserted for an allocatable target in previous part,
                // but the move assignment overwrites target.data
                // with value.data — leaking the buffer ReAlloc just allocated.
                // Free it first to avoid this memory leak. 
                // Note: This fix is temporary. This fix should be in backend, where 
                // while assigning to any allocatable variable target, backend should 
                // deallocate target first to free any heap allocation (malloc) used
                // to store in the target variable
                Vec<ASR::expr_t*> dealloc_vars;
                dealloc_vars.reserve(al, 1); 
                dealloc_vars.push_back(al, const_cast<ASR::expr_t*>(x.m_target));
                pass_result.push_back(al, ASRUtils::STMT(ASR::make_ImplicitDeallocate_t(al, loc,
                    dealloc_vars.p, dealloc_vars.size())));
            } 
            ASR::stmt_t* stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, loc, x.m_target, x.m_value, x.m_overloaded, x.m_realloc_lhs, x.m_move_allocation, x.m_new_target, x.m_new_allocation));
            pass_result.push_back(al, stmt);
            debug_inserted.insert(ASR::down_cast<ASR::Assignment_t>(stmt));
            return;
        }

        if (ASR::is_a<ASR::BitCast_t>(*xx.m_value)) {
            ASR::BitCast_t* bc = ASR::down_cast<ASR::BitCast_t>(xx.m_value);
            ASR::ttype_t* src_type = ASRUtils::expr_type(bc->m_source);

            if (is_scalar_to_array_bitcast(bc)) {
                pass_result.push_back(al,
                    const_cast<ASR::stmt_t*>(&(x.base)));
                return;
            }

            if (lower_character_bitcast(x, bc, loc)) {
                return;
            }

            if (vars.size() == 1 && ASRUtils::is_string_only(src_type)) {
                if (pass_result.size() > 0) {
                    pass_result.push_back(al, const_cast<ASR::stmt_t*>(&(x.base)));
                }
                return;
            }

            if (bc->m_size != nullptr &&
                ASRUtils::is_array(src_type) &&
                !ASRUtils::is_string_only(src_type)) {
                ASR::stmt_t* stmt = ASRUtils::STMT(
                    ASRUtils::make_Assignment_t_util(al, loc,
                        x.m_target, x.m_value, x.m_overloaded,
                        x.m_realloc_lhs, x.m_move_allocation, x.m_new_target, x.m_new_allocation));
                pass_result.push_back(al, stmt);
                return;
            }

            // Don't generate an element-wise loop for transfer() (BitCast) when
            // source and result have different element byte sizes (whether
            // source is an array or a scalar). The element counts differ so
            // element-wise loop indices would be wrong. Nor for a derived-type
            // result into a contiguous target: assigning it element by element
            // deep-copies components such as string descriptors, whose
            // transferred bytes need not be valid pointers. Leave the
            // whole-array BitCast for the LLVM backend to lower as a memcpy.
            // A derived-type source with components that own storage (string
            // descriptors, allocatable, array pointer or polymorphic
            // components) keeps the element-wise copy: a memcpy would make
            // the result share that storage, which is then freed twice.
            if (ASRUtils::is_array(bc->m_type) &&
                !ASRUtils::is_string_only(src_type)) {
                int64_t src_size =
                    ASRUtils::get_expr_element_byte_size(bc->m_source);
                int64_t res_size =
                    ASRUtils::get_expr_element_byte_size(bc->m_mold);
                // -1 is an unknown size
                if (src_size != res_size || src_size < 0 || (ASR::is_a<ASR::StructType_t>(
                        *ASRUtils::extract_type(bc->m_type)) &&
                        !is_struct_with_owning_component(bc->m_source) &&
                        is_contiguous_bitcast_target(x.m_target))) {
                    pass_result.push_back(al,
                        const_cast<ASR::stmt_t*>(&(x.base)));
                    return;
                }
            }
        }

        // Hoist scalar RHS expressions containing calls (e.g. `a = this_image()`),
        // or without bounds checking also loads (e.g. `a = c(j)`), into a scalar
        // temporary before the element-wise loop so they are evaluated once
        // rather than once per array element.
        if (xx.m_overloaded == nullptr && vars.size() == 1) {
            hoist_scalar_rhs(xx.m_value);
        }

        // Under --fast without bounds checking, flatten whole-array scalar fills
        // on multi-dimensional DescriptorArray targets into a single 1D loop over
        // a flat pointer view. This eliminates nested loop overhead and lets LLVM's
        // LoopIdiomRecognize turn zero-fills into a single llvm.memset call.
        // For statically contiguous targets (e.g. allocatables), emit the flat
        // loop unconditionally; for possibly non-contiguous DescriptorArray targets
        // (e.g. pointer or non-CONTIGUOUS assumed-shape arrays), guard the flat
        // loop with a runtime ArrayIsContiguous check and fall back to the strided
        // nested loop otherwise.
        if (pass_options.fast && !bounds_checking &&
                xx.m_overloaded == nullptr &&
                !is_target_assumed_rank &&
                !is_target_section_indexed_through_base &&
                vars.size() == 1 &&
                !ASRUtils::is_array(ASRUtils::expr_type(xx.m_value)) &&
                !ASR::is_a<ASR::BitCast_t>(*xx.m_value)) {
            bool on_device = false;
            for (SymbolTable* scope = current_scope; scope; scope = scope->parent) {
                if (scope->asr_owner && ASR::is_a<ASR::symbol_t>(*scope->asr_owner) &&
                        ASRUtils::runs_on_device(
                            ASR::down_cast<ASR::symbol_t>(scope->asr_owner))) {
                    on_device = true;
                    break;
                }
            }
            ASR::ttype_t* target_type = ASRUtils::expr_type(xx.m_target);
            size_t target_rank = ASRUtils::extract_n_dims_from_ttype(target_type);
            ASR::ttype_t* element = ASRUtils::extract_type(target_type);
            ASR::array_physical_typeType phys =
                ASRUtils::extract_physical_type(target_type);
            bool has_array_struct_base = false;
            ASR::expr_t* base = xx.m_target;
            while (ASR::is_a<ASR::StructInstanceMember_t>(*base)) {
                base = ASR::down_cast<ASR::StructInstanceMember_t>(base)->m_v;
                if (ASRUtils::is_array(ASRUtils::expr_type(base))) {
                    has_array_struct_base = true;
                    break;
                }
            }
            bool statically_contiguous =
                ASRUtils::is_contiguous_array_designator(xx.m_target);
            bool runtime_contiguous_candidate = !statically_contiguous &&
                (ASR::is_a<ASR::Var_t>(*xx.m_target) ||
                 ASR::is_a<ASR::StructInstanceMember_t>(*xx.m_target));
            if (!on_device &&
                    !has_array_struct_base &&
                    target_rank >= 2 &&
                    ASR::is_a<ASR::Var_t>(*base) &&
                    phys == ASR::array_physical_typeType::DescriptorArray &&
                    (statically_contiguous || runtime_contiguous_candidate) &&
                    (ASR::is_a<ASR::Integer_t>(*element) ||
                     ASR::is_a<ASR::UnsignedInteger_t>(*element) ||
                     ASR::is_a<ASR::Real_t>(*element) ||
                     ASR::is_a<ASR::Complex_t>(*element) ||
                     ASR::is_a<ASR::Logical_t>(*element))) {
                ASRUtils::ASRBuilder b(al, loc);
                ASRUtils::ExprStmtDuplicator duplicator(al);
                ASR::expr_t* target_for_size = statically_contiguous
                    ? xx.m_target : duplicator.duplicate_expr(xx.m_target);
                ASR::expr_t* target_for_flat = statically_contiguous
                    ? xx.m_target : duplicator.duplicate_expr(xx.m_target);
                ASR::expr_t* value_for_flat = statically_contiguous
                    ? xx.m_value : duplicator.duplicate_expr(xx.m_value);
                ASR::ttype_t* i64_type = ASRUtils::TYPE(
                    ASR::make_Integer_t(al, loc, 8));
                ASR::expr_t* total_size = ASRUtils::EXPR(ASR::make_ArraySize_t(
                    al, loc, target_for_size, nullptr, i64_type, nullptr));
                std::string size_name = current_scope->get_unique_name(
                    "__libasr_flat_size_");
                ASR::stmt_t* size_assign = nullptr;
                ASR::expr_t* total_size_var =
                    PassUtils::create_auxiliary_variable_for_expr(
                        total_size, size_name, al, current_scope, size_assign);

                Vec<ASR::dimension_t> flat_dims;
                flat_dims.reserve(al, 1);
                ASR::dimension_t flat_dim;
                flat_dim.loc = loc;
                flat_dim.m_start = b.i64(0);
                flat_dim.m_length = nullptr;
                flat_dims.push_back(al, flat_dim);

                ASR::array_physical_typeType flat_phys =
                    ASR::array_physical_typeType::UnboundedPointerArray;
                ASR::ttype_t* flat_type = ASRUtils::duplicate_type(al,
                    ASRUtils::type_get_past_allocatable_pointer(target_type),
                    &flat_dims, flat_phys, true);
                ASR::expr_t* flat_target = ASRUtils::EXPR(
                    ASRUtils::make_ArrayPhysicalCast_t_util(
                        al, loc, target_for_flat, phys, flat_phys,
                        flat_type, nullptr));

                std::string idx_name = current_scope->get_unique_name(
                    "__libasr_flat_idx_");
                ASR::expr_t* flat_idx = PassUtils::create_auxiliary_variable(
                    loc, idx_name, al, current_scope, i64_type);

                Vec<ASR::array_index_t> flat_args;
                flat_args.reserve(al, 1);
                ASR::array_index_t flat_arg;
                flat_arg.loc = loc;
                flat_arg.m_left = nullptr;
                flat_arg.m_right = flat_idx;
                flat_arg.m_step = nullptr;
                flat_args.push_back(al, flat_arg);

                ASR::expr_t* flat_item = ASRUtils::EXPR(
                    ASR::make_ArrayItem_t(
                        al, loc, flat_target, flat_args.p, flat_args.size(),
                        ASRUtils::duplicate_type(al, element),
                        ASR::arraystorageType::ColMajor, nullptr, true));
                ASR::stmt_t* elem_assign = ASRUtils::STMT(
                    ASRUtils::make_Assignment_t_util(
                        al, loc, flat_item, value_for_flat, nullptr, false, false));

                Vec<ASR::stmt_t*> loop_body;
                loop_body.reserve(al, 1);
                loop_body.push_back(al, elem_assign);

                ASR::do_loop_head_t head;
                head.loc = loc;
                head.m_v = flat_idx;
                head.m_start = b.i64(0);
                head.m_end = b.Sub(total_size_var, b.i64(1));
                head.m_increment = b.i64(1);

                ASR::stmt_t* flat_loop = ASRUtils::STMT(
                    ASRUtils::make_DoLoop_t_util(
                        al, loc, nullptr, head, loop_body.p, loop_body.size(),
                        nullptr, 0));

                if (statically_contiguous) {
                    pass_result.push_back(al, size_assign);
                    pass_result.push_back(al, flat_loop);
                    return;
                }

                // Runtime contiguity check: flat 1D loop when contiguous,
                // normal strided nested loop otherwise.
                ASR::ttype_t* logical_type = ASRUtils::TYPE(
                    ASR::make_Logical_t(al, loc, 4));
                ASR::expr_t* is_contig = ASRUtils::EXPR(
                    ASR::make_ArrayIsContiguous_t(
                        al, loc, duplicator.duplicate_expr(xx.m_target),
                        logical_type, nullptr));

                Vec<ASR::stmt_t*> then_body;
                then_body.reserve(al, 2);
                then_body.push_back(al, size_assign);
                then_body.push_back(al, flat_loop);

                size_t saved_size = pass_result.size();
                Vec<ASR::expr_t**> fix_type_args;
                fix_type_args.reserve(al, 2);
                fix_type_args.push_back(al, const_cast<ASR::expr_t**>(&(xx.m_target)));
                fix_type_args.push_back(al, const_cast<ASR::expr_t**>(&(xx.m_value)));
                generate_loop(x, vars, fix_type_args, loc, nullptr, &conforming_operands);

                Vec<ASR::stmt_t*> else_body;
                else_body.reserve(al, pass_result.size() - saved_size);
                for (size_t i = saved_size; i < pass_result.size(); i++) {
                    else_body.push_back(al, pass_result[i]);
                }
                pass_result.n = saved_size;

                pass_result.push_back(al, ASRUtils::STMT(
                    ASR::make_If_t(al, loc, nullptr, is_contig,
                        then_body.p, then_body.size(),
                        else_body.p, else_body.size())));
                return;
            }
        }

        if (xx.m_overloaded == nullptr && vars.size() > 1) {
            HoistScalarBroadcastReplacer hoist_bc(al, current_scope, pass_result,
                !bounds_checking);
            hoist_bc.current_expr = const_cast<ASR::expr_t**>(&(xx.m_value));
            hoist_bc.replace_expr(xx.m_value);
        }

        Vec<ASR::expr_t**> fix_type_args;
        fix_type_args.reserve(al, 2);
        fix_type_args.push_back(al, const_cast<ASR::expr_t**>(&(xx.m_target)));
        fix_type_args.push_back(al, const_cast<ASR::expr_t**>(&(xx.m_value)));
        // The result of TRANSFER has rank one, whatever the rank of the source.
        bool is_bitcast = ASR::is_a<ASR::BitCast_t>(*xx.m_value) &&
            ASRUtils::is_array(ASRUtils::expr_type(xx.m_value));
        generate_loop(x, vars, fix_type_args, loc, nullptr, &conforming_operands,
            false, nullptr, nullptr, is_bitcast);
        if (temp_str_to_dealloc != nullptr) {
            ASRUtils::ExprStmtDuplicator d(al);
            Vec<ASR::expr_t*> dealloc_vars;
            dealloc_vars.reserve(al, 1);
            dealloc_vars.push_back(al, d.duplicate_expr(temp_str_to_dealloc));
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_ImplicitDeallocate_t(
                al, loc, dealloc_vars.p, dealloc_vars.size())));
        }
    }

    void visit_IntrinsicImpureSubroutine(const ASR::IntrinsicImpureSubroutine_t &x) {

        if( (int64_t)ASRUtils::IntrinsicImpureSubroutines::Mvbits != x.m_sub_intrinsic_id ){
            return; // If want to check more functions, Use an array + loop
        } 

        Vec<ASR::expr_t**> vars;
        vars.reserve(al, 1);
        for (size_t i = 0; i < x.n_args; i++) {
            if (x.m_args[i] && ASRUtils::is_array(ASRUtils::expr_type(x.m_args[i]))) {
                vars.push_back(al, &(x.m_args[i]));
            }
        }

        if (vars.size() == 0) {
            return;
        }

        Vec<ASR::expr_t**> fix_type_args;
        fix_type_args.reserve(al, 1);

        generate_loop(x, vars, fix_type_args, x.base.base.loc);
    }

    // Checks before the loop of an array operation that every
    // present array of `maybe_absent` has the shape of `array`. Its elements
    // are then in bounds, and those of an absent one are not read.
    void add_optional_argument_checks(ASR::expr_t* array,
            const std::vector<MaybeAbsentComponent>& maybe_absent,
            std::set<ASR::expr_t*>& conforming_operands, const Location& loc) {
        auto is_designator = [](ASR::expr_t* expr) {
            expr = ASRUtils::get_past_array_physical_cast(expr);
            return ASR::is_a<ASR::Var_t>(*expr) ||
                ASR::is_a<ASR::StructInstanceMember_t>(*expr);
        };
        for( auto &[optional, is_present]: maybe_absent ) {
            if( ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(optional)) !=
                    ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(array)) ) {
                continue;
            }
            for( ASR::expr_t* operand: {array, optional} ) {
                conforming_operands.insert(operand);
                conforming_operands.insert(ASRUtils::get_past_array_physical_cast(operand));
            }
            if( !is_designator(array) || !is_designator(optional) ) {
                continue;
            }
            ASRUtils::ExprStmtDuplicator duplicator(al);
            Vec<ASR::expr_t*> operands;
            operands.reserve(al, 2);
            operands.push_back(al, duplicator.duplicate_expr(array));
            operands.push_back(al, duplicator.duplicate_expr(optional));
            Vec<ASR::stmt_t*> check;
            check.reserve(al, 1);
            check.push_back(al, PassUtils::make_DebugCheckArrayBounds(al, loc,
                duplicator.duplicate_expr(array), operands, false));
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                duplicator.duplicate_expr(is_present), check.p, check.size(),
                nullptr, 0)));
        }
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
        if( !ASRUtils::is_elemental(x.m_name) ) {
            return ;
        }
        const Location loc = x.base.base.loc;

        Vec<ASR::expr_t**> vars;
        vars.reserve(al, 1);
        // The arguments of optional dummies
        std::vector<ASR::expr_t**> optional_vars;
        std::vector<MaybeAbsentComponent> maybe_absent;
        for( size_t i = 0; i < x.n_args; i++ ) {
            if( x.m_args[i].m_value != nullptr &&
                ASRUtils::is_array(ASRUtils::expr_type(x.m_args[i].m_value)) ) {
                if( ASR::expr_t* is_present = get_presence_flag(x, i) ) {
                    optional_vars.push_back(&(x.m_args[i].m_value));
                    maybe_absent.push_back({x.m_args[i].m_value, is_present});
                } else {
                    vars.push_back(al, &(x.m_args[i].m_value));
                }
            }
        }

        // If x.m_dt is an array, and the subroutine is elemental, we need to replace the m_dt with an array item
        // and call the elemental function on each element of the x.m_dt array not on the whole array
        if (x.m_dt && ASRUtils::is_array(ASRUtils::expr_type(x.m_dt))) {
            ASR::SubroutineCall_t& xx = const_cast<ASR::SubroutineCall_t&>(x);
            vars.push_back(al, &(xx.m_dt));
        }

        // An absent array has no shape, so the loop takes its extents from
        // an argument of a nonoptional dummy, which must be there then
        // (F2018 15.5.2.12)
        std::set<ASR::expr_t*> conforming_operands;
        if( vars.size() > 0 && bounds_checking ) {
            add_optional_argument_checks(*vars[0], maybe_absent, conforming_operands, loc);
        }
        for( ASR::expr_t** optional: optional_vars ) {
            vars.push_back(al, optional);
        }

        if( vars.size() == 0 ) {
            return ;
        }

        Vec<ASR::expr_t**> fix_type_args;
        fix_type_args.reserve(al, 1);

        generate_loop(x, vars, fix_type_args, loc, nullptr, &conforming_operands);
    }

    void lower_bitcast_stmts(Vec<ASR::stmt_t*>& bc_stmts) {
        for (size_t i = 0; i < bc_stmts.size(); i++) {
            Vec<ASR::stmt_t*> saved_pass_result;
            saved_pass_result.from_pointer_n_copy(al,
                pass_result.p, pass_result.size());
            pass_result.n = 0;
            pass_result.reserve(al, 1);
            visit_stmt(*bc_stmts[i]);
            if (pass_result.size() > 0) {
                for (size_t j = 0; j < pass_result.size(); j++) {
                    saved_pass_result.push_back(al, pass_result[j]);
                }
            } else {
                saved_pass_result.push_back(al, bc_stmts[i]);
            }
            pass_result.from_pointer_n_copy(al,
                saved_pass_result.p, saved_pass_result.size());
        }
    }

    void visit_If(const ASR::If_t& x) {
        if( !ASRUtils::is_array(ASRUtils::expr_type(x.m_test)) ) {
            ASR::CallReplacerOnExpressionsVisitor<ArrayOpVisitor>::visit_If(x);
            return ;
        }

        const Location loc = x.base.base.loc;

        BitCastArrayVisitor bc_visitor(al);
        bc_visitor.set_scope(current_scope);
        bc_visitor.init_bc_stmts();
        bc_visitor.visit_If(x);
        lower_bitcast_stmts(bc_visitor.get_bc_stmts());

        Vec<ASR::expr_t**> vars;
        vars.reserve(al, 1);
        ArrayVarAddressCollector array_var_adress_collector_target(al, vars);
        array_var_adress_collector_target.visit_If(x);

        if( vars.size() == 0 ) {
            return ;
        }

        std::vector<ASR::expr_t*> scalar_targets;
        collect_array_if_scalar_targets(x.m_body, x.n_body, scalar_targets);
        collect_array_if_scalar_targets(x.m_orelse, x.n_orelse, scalar_targets);

        Vec<ASR::expr_t**> fix_type_args;
        fix_type_args.reserve(al, 1);

        std::set<ASR::expr_t*> conforming_operands;
        if (bounds_checking) {
            Vec<ASR::expr_t*> components;
            components.reserve(al, 1);
            std::vector<MaybeAbsentComponent> maybe_absent;
            CollectComponentsFromElementalExpr collect_components(al, components,
                &maybe_absent);
            collect_components.visit_If(x);
            add_optional_argument_checks(*vars[0], maybe_absent, conforming_operands, loc);
        }

        generate_loop(x, vars, fix_type_args, loc, &scalar_targets, &conforming_operands);

        ASRUtils::RemoveArrayProcessingNodeVisitor remove_array_processing_node_visitor(al);
        remove_array_processing_node_visitor.visit_If(x);

        FixTypeVisitor fix_type_visitor(al);
        fix_type_visitor.current_scope = current_scope;
        fix_type_visitor.visit_If(x);

        if (pass_options.fast && !bounds_checking && assigns_only_complex_elements(x)) {
            skip_blocks_without_true_mask(pass_result, x);
        }
    }

};

void pass_replace_array_op(Allocator &al, ASR::TranslationUnit_t &unit,
                           const LCompilers::PassOptions& pass_options) {
    ArrayOpVisitor v(al, pass_options);
    v.call_replacer_on_value = false;
    v.visit_TranslationUnit(unit);
    PassUtils::UpdateDependenciesVisitor u(al);
    u.visit_TranslationUnit(unit);
}


/*
An intrinsic assignment to an unallocated allocatable variable allocates it
(F2018 10.2.1.3 p3). This pass makes that allocation explicit for an
allocatable scalar of derived type or a polymorphic one. For a
nonpolymorphic variable

    type(t), allocatable :: a
    a = b

becomes

    if (.not. allocated(a)) allocate(a)
    a = b

An unallocated allocatable variable is not finalized by the assignment
(F2018 7.5.6.3 p1), so when `t` is finalizable the assignment goes into both
branches, and the one to the variable allocated here has `new_allocation`:

    if (allocated(a)) then
        a = b                       ! finalizes a
    else
        allocate(a)
        a = b    [new_allocation]   ! does not finalize a
    end if

A polymorphic variable takes the dynamic type of the value, which is its
declared type when it is not polymorphic (F2018 10.2.1.3 p3). The variable
is deallocated, which finalizes it when it is allocated, and allocated with
that type:

    class(t), allocatable :: a
    a = b                           ! b is type(t2)

becomes

    deallocate(a)                   ! ImplicitDeallocate
    allocate(t2 :: a)
    a = b    [new_allocation]

A polymorphic value gives the variable its dynamic type, see
allocate_polymorphic_target_from_polymorphic_value.

The value is evaluated after the allocation, as it was by the backend.

It is a pass of its own, which runs once, after subroutine_from_function,
which can turn the assignment of a function result into a call, and after
the second run of array_op.
*/
class AllocateOnAssignmentVisitor :
    public PassUtils::PassVisitor<AllocateOnAssignmentVisitor> {
public:

    AllocateOnAssignmentVisitor(Allocator &al) : PassVisitor(al, nullptr) {}

    // Whether `x` is an intrinsic assignment to an allocatable scalar.
    static bool is_assignment_to_allocatable_scalar(const ASR::Assignment_t &x) {
        if (x.m_overloaded != nullptr || x.m_move_allocation ||
                x.m_new_target || x.m_new_allocation) {
            return false;
        }
        ASR::ttype_t* target_type = ASRUtils::expr_type(x.m_target);
        return ASRUtils::is_allocatable(target_type) &&
            !ASRUtils::is_array(target_type) &&
            !ASRUtils::is_array(ASRUtils::expr_type(x.m_value));
    }

    // Whether the target of `x` is a nonpolymorphic allocatable scalar of
    // derived type that the intrinsic assignment allocates when it is
    // unallocated.
    static bool allocates_nonpolymorphic_target(const ASR::Assignment_t &x) {
        ASR::ttype_t* target_el_type = ASRUtils::extract_type(
            ASRUtils::expr_type(x.m_target));
        ASR::ttype_t* value_el_type = ASRUtils::extract_type(
            ASRUtils::expr_type(x.m_value));
        return ASR::is_a<ASR::StructType_t>(*target_el_type) &&
            !ASRUtils::is_class_type(target_el_type) &&
            ASR::is_a<ASR::StructType_t>(*value_el_type) &&
            !ASRUtils::is_unlimited_polymorphic_type(x.m_value);
    }

    // Whether the target of `x` is a polymorphic allocatable scalar that
    // the intrinsic assignment of a value that is not polymorphic allocates
    // with the declared type of the value.
    static bool allocates_polymorphic_target(const ASR::Assignment_t &x) {
        ASR::ttype_t* target_el_type = ASRUtils::extract_type(
            ASRUtils::expr_type(x.m_target));
        ASR::ttype_t* value_el_type = ASRUtils::extract_type(
            ASRUtils::expr_type(x.m_value));
        if (!ASRUtils::is_class_type(target_el_type) ||
                ASRUtils::is_class_type(value_el_type)) {
            return false;
        }
        if (ASR::is_a<ASR::StructType_t>(*value_el_type)) {
            return ASRUtils::get_struct_sym_from_struct_expr(x.m_value)
                != nullptr;
        }
        return ASRUtils::is_unlimited_polymorphic_type(x.m_target);
    }

    // Whether the target of `x` is a polymorphic allocatable scalar that
    // the intrinsic assignment of a polymorphic value gives the dynamic
    // type of the value.
    static bool allocates_polymorphic_target_from_polymorphic_value(
            const ASR::Assignment_t &x) {
        return ASRUtils::is_class_type(ASRUtils::extract_type(
                ASRUtils::expr_type(x.m_target))) &&
            ASRUtils::is_class_type(ASRUtils::extract_type(
                ASRUtils::expr_type(x.m_value)));
    }

    // Whether `a` and `b` designate the same object, as the variable and the
    // value of `a = a` do.
    static bool same_designator(ASR::expr_t* a, ASR::expr_t* b) {
        if (a->type != b->type) {
            return false;
        }
        if (ASR::is_a<ASR::Var_t>(*a)) {
            return PassUtils::same_expression(a, b);
        }
        if (ASR::is_a<ASR::StructInstanceMember_t>(*a)) {
            ASR::StructInstanceMember_t* x =
                ASR::down_cast<ASR::StructInstanceMember_t>(a);
            ASR::StructInstanceMember_t* y =
                ASR::down_cast<ASR::StructInstanceMember_t>(b);
            return ASRUtils::symbol_get_past_external(x->m_m) ==
                    ASRUtils::symbol_get_past_external(y->m_m) &&
                same_designator(x->m_v, y->m_v);
        }
        return false;
    }

    ASR::expr_t* make_allocated(ASR::expr_t* target, const Location &loc) {
        ASRUtils::ExprStmtDuplicator d(al);
        Vec<ASR::expr_t*> allocated_args;
        allocated_args.reserve(al, 1);
        allocated_args.push_back(al, d.duplicate_expr(target));
        return ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(al, loc,
            static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
            allocated_args.p, allocated_args.size(), 0,
            ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
    }

    ASR::stmt_t* make_allocate(ASR::expr_t* target, ASR::ttype_t* type,
            ASR::symbol_t* sym_subclass, const Location &loc,
            ASR::expr_t* mold = nullptr) {
        ASRUtils::ExprStmtDuplicator d(al);
        Vec<ASR::alloc_arg_t> alloc_args;
        alloc_args.reserve(al, 1);
        ASR::alloc_arg_t alloc_arg;
        alloc_arg.loc = loc;
        alloc_arg.m_a = d.duplicate_expr(target);
        alloc_arg.m_dims = nullptr;
        alloc_arg.n_dims = 0;
        alloc_arg.m_len_expr = nullptr;
        alloc_arg.m_type = type;
        alloc_arg.m_sym_subclass = sym_subclass;
        alloc_arg.m_codims = nullptr;
        alloc_arg.n_codims = 0;
        alloc_args.push_back(al, alloc_arg);
        return ASRUtils::STMT(ASR::make_Allocate_t(al, loc,
            alloc_args.p, alloc_args.size(), nullptr, nullptr,
            mold ? d.duplicate_expr(mold) : nullptr));
    }

    void visit_Assignment(const ASR::Assignment_t &x) {
        if (!is_assignment_to_allocatable_scalar(x)) {
            return;
        }
        if (allocates_nonpolymorphic_target(x)) {
            allocate_nonpolymorphic_target(x);
        } else if (allocates_polymorphic_target(x)) {
            allocate_polymorphic_target(x);
        } else if (allocates_polymorphic_target_from_polymorphic_value(x)) {
            allocate_polymorphic_target_from_polymorphic_value(x);
        }
    }

    void allocate_nonpolymorphic_target(const ASR::Assignment_t &x) {
        const Location &loc = x.base.base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        ASRUtils::ExprStmtDuplicator d(al);
        ASR::expr_t* target = x.m_target;
        ASR::stmt_t* allocate = make_allocate(target, nullptr, nullptr, loc);
        ASR::expr_t* is_allocated = make_allocated(target, loc);

        ASR::stmt_t* assignment = const_cast<ASR::stmt_t*>(&x.base);
        pass_result.reserve(al, 2);
        if (!ASRUtils::struct_needs_finalization(
                ASRUtils::get_struct_sym_from_struct_expr(target))) {
            pass_result.push_back(al, b.If(b.Not(is_allocated), {allocate},
                {}));
            pass_result.push_back(al, assignment);
            return;
        }
        ASR::stmt_t* new_allocation_assignment = d.duplicate_stmt(assignment);
        ASR::down_cast<ASR::Assignment_t>(new_allocation_assignment)
            ->m_new_allocation = true;
        pass_result.push_back(al, b.If(is_allocated, {assignment},
            {allocate, new_allocation_assignment}));
    }

    void allocate_polymorphic_target(const ASR::Assignment_t &x) {
        const Location &loc = x.base.base.loc;
        ASRUtils::ExprStmtDuplicator d(al);
        ASR::ttype_t* value_el_type = ASRUtils::extract_type(
            ASRUtils::expr_type(x.m_value));
        ASR::ttype_t* type = nullptr;
        ASR::symbol_t* sym_subclass = nullptr;
        if (ASR::is_a<ASR::StructType_t>(*value_el_type)) {
            sym_subclass = ASRUtils::get_struct_sym_from_struct_expr(
                x.m_value);
            type = ASRUtils::make_StructType_t_util(al, loc, sym_subclass,
                true);
        } else {
            type = ASRUtils::duplicate_type(al, value_el_type);
        }
        Vec<ASR::expr_t*> vars;
        vars.reserve(al, 1);
        vars.push_back(al, d.duplicate_expr(x.m_target));
        pass_result.reserve(al, 3);
        pass_result.push_back(al, ASRUtils::STMT(ASR::make_ImplicitDeallocate_t(
            al, loc, vars.p, vars.size())));
        pass_result.push_back(al, make_allocate(x.m_target, type, sym_subclass,
            loc));
        ASR::Assignment_t& xx = const_cast<ASR::Assignment_t&>(x);
        xx.m_new_allocation = true;
        pass_result.push_back(al, &xx.base);
    }

    // An allocated variable is deallocated, which finalizes it, unless it
    // has the dynamic type of the value (F2018 10.2.1.3 p3); it is then
    // finalized by the assignment, as for `a = a`. An unallocated variable
    // is allocated with the dynamic type of the value, as by an ALLOCATE
    // with MOLD=, whose declared type marks it as such:
    //
    //     if (allocated(a)) then
    //         if (.not. same_type_as(a, b)) deallocate(a)
    //     end if
    //     if (allocated(a)) then
    //         a = b
    //     else
    //         allocate(a, mold=b)
    //         a = b    [new_allocation]
    //     end if
    //
    // The character length of a class(*) variable is part of its dynamic
    // type, but not of same_type_as, so such a variable is kept only when
    // the value is the variable itself.
    void allocate_polymorphic_target_from_polymorphic_value(
            const ASR::Assignment_t &x) {
        const Location &loc = x.base.base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        ASRUtils::ExprStmtDuplicator d(al);
        ASR::expr_t* target = x.m_target;
        ASR::expr_t* value = x.m_value;
        pass_result.reserve(al, 2);

        Vec<ASR::expr_t*> vars;
        vars.reserve(al, 1);
        vars.push_back(al, d.duplicate_expr(target));
        ASR::stmt_t* deallocate = ASRUtils::STMT(
            ASR::make_ImplicitDeallocate_t(al, loc, vars.p, vars.size()));
        bool is_self_assignment = same_designator(target, value);
        if (!ASRUtils::is_unlimited_polymorphic_type(target)) {
            Vec<ASR::expr_t*> same_type_as_args;
            same_type_as_args.reserve(al, 2);
            same_type_as_args.push_back(al, d.duplicate_expr(target));
            same_type_as_args.push_back(al, d.duplicate_expr(value));
            ASR::expr_t* same_type = ASRUtils::EXPR(
                ASR::make_IntrinsicElementalFunction_t(al, loc,
                    static_cast<int64_t>(
                        ASRUtils::IntrinsicElementalFunctions::SameTypeAs),
                    same_type_as_args.p, same_type_as_args.size(),
                    ASRUtils::SameTypeAs::exact_dynamic_type,
                    ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)),
                    nullptr));
            pass_result.push_back(al, b.If(make_allocated(target, loc),
                {b.If(b.Not(same_type), {deallocate}, {})}, {}));
        } else if (!is_self_assignment) {
            pass_result.push_back(al, deallocate);
        }

        ASR::stmt_t* allocate = make_allocate(target,
            ASRUtils::duplicate_type(al, ASRUtils::extract_type(
                ASRUtils::expr_type(value))), nullptr, loc, value);
        ASR::stmt_t* assignment = const_cast<ASR::stmt_t*>(&x.base);
        ASR::stmt_t* new_allocation_assignment = d.duplicate_stmt(assignment);
        ASR::down_cast<ASR::Assignment_t>(new_allocation_assignment)
            ->m_new_allocation = true;
        pass_result.push_back(al, b.If(make_allocated(target, loc),
            {assignment}, {allocate, new_allocation_assignment}));
    }
};

void pass_allocate_on_assignment(Allocator &al, ASR::TranslationUnit_t &unit,
        const LCompilers::PassOptions &/*pass_options*/) {
    AllocateOnAssignmentVisitor v(al);
    v.visit_TranslationUnit(unit);
}

} // namespace LCompilers
